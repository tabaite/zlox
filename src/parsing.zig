const scanning = @import("scanning.zig");
const std = @import("std");
const bytecode = @import("bytecode.zig");
const ast = @import("ast.zig");
const context = @import("context.zig");
const ztracy = @import("ztracy");

// UNLESS DIRECTLY STATED OTHERWISE
// PR 1: The positional contract each rule follows is:
// - If completed "successfully", the cursor lies on the token immediately after the rule.
// - If interrupted by a token, the cursor lies on the offending token.
//
// PR 2: Braces and parenthesis are consumed eagerly by the current rule.
// Example:
// Consider the program:
// fun foo(x) {
//     if (x) {
//         bar();
// }
//
// The function foo() rule will complain about not having an ending brace, because the one at the end will be taken
// by the if() rule. This is to match behaviour in other programming languages like C.
//
// A rule is "interrupted" if it encounters certain tokens which are associated with the end of big rules.
// - A right parenthesis for the end of function arguments
// - A semicolon for the end of a line
// - A right brace for the end of blocks
// - The end of file for the end of a program
//
// The observation that lead to this was:
// Parsing rules typically expect the cursor to be on the token directly after any other rule they call.
// Example:
//
// x + 2 ;
// ------- statement
// ----- expression
// the statement expects the expression to hand control back to it with the cursor on the statement (so it can check it)
//
// But what if the semicolon comes early?
//
// x + ;
// With a naive parser, the expression rule would try to process the semicolon as an expression and then fail. With an approach
// where one error immediately cuts off parsing, this would be fine: it would probably return an error like "expected expression, found semicolon".
// With an approach where we attempt to continue parsing through errors, this would be disasterous, as the statement rule might look to the
// beginning of another statement for its semicolon, causing a cascade of extrememly unhelpful errors.

const NULL_HANDLE = ast.NULL_HANDLE;
const MAX_ARGS = ast.MAX_ARGS;

const assert = std.debug.assert;

const Token = scanning.Token;
const TokenContext = scanning.TokenContext;
const AST = ast.AST;
const Allocator = std.mem.Allocator;
const AnyWriter = std.io.AnyWriter;
const Context = context.Context;

const StmtRange = ast.Range;
const ExprHandle = ast.ExprHandle;

pub const VERYBADPRINTFUNCTIONNAME = "printtttt!!";

pub const BinaryExprType = enum {
    equality,
    notEquality,
    bOr,
    bAnd,
    greater,
    greaterEqual,
    less,
    lessEqual,
    add,
    subtract,
    multiply,
    divide,
    modulo,

    pub fn asVerb(self: BinaryExprType) []const u8 {
        return switch (self) {
            .equality => "equality",
            .notEquality => "in-equality",
            .bOr => "binary-or",
            .bAnd => "binary-and",
            .greater => "greater-than",
            .greaterEqual => "greater-than-or-equal",
            .less => "less-than",
            .lessEqual => "less-equal",
            .add => "addition",
            .subtract => "subtraction",
            .multiply => "multiplication",
            .divide => "division",
            .modulo => "modulo",
        };
    }
};

pub const UnaryExprType = enum {
    negate,
    negateBool,

    pub fn asVerb(self: UnaryExprType) []const u8 {
        return switch (self) {
            .negate => "negation",
            .negateBool => "binary-not",
        };
    }
};

const TokenToBinaryExpr = struct {
    key: scanning.TokenType,
    value: BinaryExprType,
};

const BlockReturnInfo = struct {
    // Not used yet (apart from implicit returns)
    // But will be useful for control flow in the future.
    // We don't need to concern ourselves with the type. The return
    // rule will submit the return type to the bytecode generator,
    // and generate a CompilationError if it is wrong. I really need
    // to stop shoving compilation errors into the parser.
    returnsOnAllPaths: bool,
};

const ParseInterruptSignal = error{
    /// Any semicolon encountered within the parse MUST be interpreted as an immediate end to
    /// the statement.
    /// This signal can also be used for the end of a file.
    ReachedParen,
    ReachedSemicolon,
    ReachedBrace,
    ReachedEOF,
};

/// Interrupt levels define the scope of interrupts.
/// Each level is a superset of the previous, so
/// a Parenthesis interrupt level can also invoke a
/// Semicolon interrupt, and so on, so forth.
const InterruptLevel = enum(u32) {
    /// For either arguments in a function call
    /// or in a expression group. Note that we
    /// "eagerly" parse parenthesis (that is, we match the first end to the latest start)
    ///
    /// Example of eager closing:
    /// ( ( ) <- would close the second pair, not the first
    ///
    /// Example of potential interrupt locations:
    ///   _____ - expression that will be given the "Parenthesis" interrupt level
    /// ( 15 * ) <- expected expression, found right paren
    /// ( 15 * ; <- expected expression, found semicolon
    /// ( 15 * } <- expected expression, found right brace
    /// ( 15 * EOF <- expected expression, found EOF
    parenthesis = 3,

    /// For most statements.
    ///
    /// Example of potential interrupt locations:
    /// ____________ - expression that will be given the "Semicolon" interrupt level
    /// var result = ; <- expected expression, found semicolon
    /// var result = } <- expected expression, found right brace
    /// var result = EOF <- expected expression, found EOF
    semicolon = 2,

    /// For anything within a block that doesn't count as a statement.
    brace = 1,

    /// For anything that can only be interrupted by the end of the file.
    ///
    /// Example of potential interrupt locations:
    /// _____________ - expression that will be given the "EOF" interrupt level
    /// fun foo ( EOF <- expected right paren, found EOF
    eof = 0,

    pub fn asInt(self: InterruptLevelSet) u32 {
        return @backingInt(self);
    }
};

/// We don't need the space savings of a packed struct.
/// Interrupt levels define the scope of interrupts.
/// Each level is a superset of the previous, so
/// a Parenthesis interrupt level can also invoke a
/// Semicolon interrupt, and so on, so forth.
const InterruptLevelSet = struct {
    paren: bool,
    semi: bool,
    brace: bool,
    eof: bool,

    fn getHash(a: []const u8) u64 {
        var accum = std.hash.XxHash64.init(6767);
        accum.update(a);
        return accum.final();
    }

    pub fn asVector(this: InterruptLevelSet, VT: type) VT {
        return VT{
            @bitCast(this.paren),
            @bitCast(this.semi),
            @bitCast(this.brace),
            @bitCast(this.eof),
        };
    }

    pub fn setEq(a: InterruptLevelSet, b: InterruptLevelSet) bool {
        return (a.paren == b.paren) or (a.semi == b.semi) or (a.brace == b.brace) or (a.eof == b.eof);
    }

    pub fn init(comptime data: anytype) InterruptLevelSet {
        const s: InterruptLevelSet = comptime set: {
            const DataType = @TypeOf(data);
            const dtInfo = @typeInfo(DataType);

            if (dtInfo != .@"struct") {
                @compileError("Expected data in InterruptLevelSet to be a tuple (struct)");
            }
            const info = dtInfo.@"struct";

            var parenIn = false;
            var semiIn = false;
            var braceIn = false;
            var eofIn = false;

            for (info.field_types, info.field_attrs) |ty, attrs| {
                if (ty != @EnumLiteral()) {
                    const tName = @typeName(ty);
                    @compileError("expected enum literal type for interrupt levels (sugar stuff), found " ++ tName);
                }

                const v: *const @EnumLiteral() = @ptrCast(attrs.default_value_ptr orelse @compileError("no default_value_ptr??? wut"));

                const tag = @tagName(v.*);

                const parenH = getHash("parenthesis");
                const semiH = getHash("semicolon");
                const braceH = getHash("brace");
                const eofH = getHash("eof");
                switch (getHash(tag)) {
                    parenH => parenIn = true,
                    semiH => semiIn = true,
                    braceH => braceIn = true,
                    eofH => eofIn = true,
                    else => @compileError("Expected 'parenthesis', 'semicolon', 'brace', or 'eof' for tuple val, found "),
                }
            }

            break :set .{ .paren = parenIn, .semi = semiIn, .brace = braceIn, .eof = eofIn };
        };
        return s;
    }

    pub fn setUnion(a: InterruptLevelSet, b: InterruptLevelSet) InterruptLevelSet {
        return .{
            .paren = a.paren or b.paren,
            .semi = a.semi or b.semi,
            .brace = a.brace or b.brace,
            .eof = a.eof or b.eof,
        };
    }

    pub fn setIntersection(a: InterruptLevelSet, b: InterruptLevelSet) InterruptLevelSet {
        return .{
            .paren = a.paren and b.paren,
            .semi = a.semi and b.semi,
            .brace = a.brace and b.brace,
            .eof = a.eof and b.eof,
        };
    }

    pub fn contains(this: InterruptLevelSet, interrupt: ParseInterruptSignal) bool {
        const P = ParseInterruptSignal;
        return switch (interrupt) {
            P.ReachedParen => this.paren,
            P.ReachedSemi => this.semi,
            P.ReachedBrace => this.brace,
            P.ReachedEOF => this.eof,
        };
    }
};

test "comptime interrupt set construction" {
    const expectEqual = std.testing.expectEqualDeep;

    try expectEqual(InterruptLevelSet.init(.{ .eof, .parenthesis, .semicolon }), InterruptLevelSet{ .brace = false, .paren = true, .eof = true, .semi = true });
    try expectEqual(InterruptLevelSet.init(.{ .parenthesis, .brace }), InterruptLevelSet{ .brace = true, .paren = true, .eof = false, .semi = false });
    try expectEqual(InterruptLevelSet.init(.{}), InterruptLevelSet{ .brace = false, .paren = false, .eof = false, .semi = false });
    try expectEqual(InterruptLevelSet.init(.{ .parenthesis, .brace, .eof, .semicolon }), InterruptLevelSet{ .brace = true, .paren = true, .eof = true, .semi = true });
}

fn isInterruptAtExact(sig: ParseInterruptSignal, target: InterruptLevel) bool {
    const PIS = ParseInterruptSignal;
    const sigLevel: InterruptLevel = switch (sig) {
        PIS.ReachedParen => .parenthesis,
        PIS.ReachedSemicolon => .semicolon,
        PIS.ReachedBrace => .brace,
        PIS.ReachedEOF => .eof,
    };
    return target == sigLevel;
}

// HELPERS
inline fn matchTokenToExprOrNull(target: scanning.TokenType, comptime matches: []const TokenToBinaryExpr) ?BinaryExprType {
    const tracyZone = ztracy.ZoneN(@src(), "match token to binary expression");
    defer tracyZone.End();

    inline for (matches) |t| {
        if (t.key == target) {
            return t.value;
        }
    }
    return null;
}

// TODO: fix this to align with maximal munch (SEMI LEVEL WITH SEMI QUEUED IS AN INTERRUPT WHEN IT SHOULDN'T BE)
inline fn peekOrInterrupt(ctx: Context, interruptSet: InterruptLevelSet) ParseInterruptSignal!TokenContext {
    const tracyZone = ztracy.ZoneN(@src(), "peek token stream or interrupt");
    defer tracyZone.End();

    const tokenContext = ctx.tokenIterator.peek(ctx.log);
    const token = tokenContext.token;

    const shouldInterrupt, const interrupt = switch (token.tokenType) {
        .rightParen => .{ interruptSet.paren, ParseInterruptSignal.ReachedParen },
        .semicolon => .{ interruptSet.semi, ParseInterruptSignal.ReachedSemicolon },
        .rightBrace => .{ interruptSet.brace, ParseInterruptSignal.ReachedBrace },
        .eof => .{ interruptSet.eof, ParseInterruptSignal.ReachedEOF },
        else => .{ false, ParseInterruptSignal.ReachedEOF },
    };

    return if (shouldInterrupt) interrupt else tokenContext;
}

inline fn advance(ctx: Context) void {
    _ = ctx.tokenIterator.next(ctx.log);
}

const TokenFilterError = error{
    DoesNotMatch,
};

/// Tries to "filter" a token through a match. If no match log the error silently and return the token as usual.
/// This is a helper function to replace the if (t.tokenType != ...) in most cases. Sometimes when different paths are
/// taken based on a token this is not used.
inline fn filterCurrentToken(tt: scanning.TokenType, ctx: Context, interruptSet: InterruptLevelSet) ParseInterruptSignal!Token {
    const tracyZone = ztracy.ZoneN(@src(), "try match current token");
    defer tracyZone.End();

    const iter = ctx.tokenIterator;
    const log = ctx.log;
    // minimum interrupt level is eof
    const tokenContext = peekOrInterrupt(ctx, interruptSet) catch |e| {
        // shhhhhhh
        log.push(.{ .expectedToken = .{ .expected = tt } }, iter.peek(log));
        return e;
    };
    if (tokenContext.token.tokenType != tt) {
        log.push(.{ .expectedToken = .{ .expected = tt } }, tokenContext);
    }
    return tokenContext.token;
}

// The way this AST parser works is somewhat simple.
// Each rule, described by the table above is a function.
// The function mutates the state of the parser, moving the position forward
// to the token immediately after the expression it returns.
pub fn parseAndCompileAll(ctx: Context, astgen: *AST) void {
    const parseZone = ztracy.ZoneN(@src(), "parse + compile");
    defer parseZone.End();

    const eof = InterruptLevelSet.init(.{.eof});

    while (peekOrInterrupt(ctx, eof)) |_| {
        declarationRule(ctx, astgen, eof) catch break;
    } else |_| {}
}

/// Token skipping contract: This function by itself does not modify the stream,
/// but it dynamically chooses a function to run based on the next token that WILL.
/// It should follow the contract of leaving
fn declarationRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const first = try peekOrInterrupt(ctx, .init(.{.eof}));

    // isn't this a bad idea? the answer is i think it is better to have this hacky approach centralized in
    // the declaration rule (kinda like in the lang spec) than have it unpredictably handled in the function declaration rule
    switch (first.token.tokenType) {
        .kwVar => try variableDeclarationRule(ctx, astgen, interruptSet),
        .kwFun => try functionDeclarationRule(ctx, astgen),
        .kwClass => try classDeclarationRule(ctx, astgen, interruptSet),
        // this means that
        // a) there are calls and such allowed at the top of files
        // b) you can literally define a new class INSIDE a function and whatnot
        else => try statementRule(ctx, astgen, interruptSet),
    }
}

/// actually we need the argument for "class" IDENTIFIER ("<" IDENTIFER) "{"
/// (the parts where we cannot consume a "}" as our own)
fn classDeclarationRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    const innerIrptSet = InterruptLevelSet.init(.{ .eof, .brace });

    _ = try filterCurrentToken(.kwClass, ctx, interruptSet);
    advance(ctx);

    _ = try filterCurrentToken(.identifier, ctx, interruptSet);
    advance(ctx);

    // ( "<" IDENTIFIER )? "{"
    checkInheritance: {
        const inheritanceTrigger = try peekOrInterrupt(ctx, interruptSet);

        switch (inheritanceTrigger.token.tokenType) {
            .rightBrace => break :checkInheritance,
            .less => {
                advance(ctx);

                const parentClassIden = try peekOrInterrupt(ctx, interruptSet);
                if (parentClassIden.token.tokenType != .identifier) {
                    break :checkInheritance;
                }

                // TODO: expand this stuff

                // ... use it and stuff
                advance(ctx);
            },
            else => break :checkInheritance,
        }
    }

    _ = try filterCurrentToken(.leftBrace, ctx, interruptSet);
    advance(ctx);

    // PAST THIS POINT LEFT BRACE INTERRUPTS ARE EAGERLY CONSUMED AS OUR OWN

    while (peekOrInterrupt(ctx, innerIrptSet)) |tok| {
        switch (tok.token.tokenType) {
            .rightBrace => break,
            .identifier => try functionRule(ctx, astgen),
            else => {
                ctx.pushError(.expectedStatement);
                advance(ctx);
            },
        }
        if (tok.token.tokenType == .rightBrace) {
            break;
        }
    } else |_| {}
    _ = try filterCurrentToken(.rightBrace, ctx, .init(.{.eof}));
    advance(ctx);
}

/// This doesn't accept an interruptSet parameter because it
/// would be really weird for this to have an interrupt level greater than eof
/// (as any early ending brace should eagerly be consumed as its own).
/// as for the others,
/// a) there's no rule where a function declaration is inside parenthesis
/// b) function declarations aren't in any statement rules either so semicolons never apply
fn functionDeclarationRule(ctx: Context, astgen: *AST) !void {
    // as explained in doc comment, braces are consumed by the calling rule, so it doesn't interrupt this
    const eofIrptSet = InterruptLevelSet.init(.{.eof});

    const tracyZone = ztracy.ZoneN(@src(), "parse function declaration");
    defer tracyZone.End();

    // fun foo ...
    // ^^^-^^^- should b first two
    _ = try filterCurrentToken(.kwFun, ctx, eofIrptSet);
    advance(ctx);

    try functionRule(ctx, astgen);
}

/// This doesn't accept an interruptSet parameter because it
/// would be really weird for this to have an interrupt level greater than eof
/// (as any early ending brace should eagerly be consumed as its own).
/// as for the others,
/// a) there's no rule where a function declaration is inside parenthesis
/// b) function declarations aren't in any statement rules either so semicolons never apply
fn functionRule(ctx: Context, astgen: *AST) !void {
    // as explained in doc comment, braces are consumed by the calling rule, so it doesn't interrupt this
    const eofIrptSet = InterruptLevelSet.init(.{.eof});

    const tracyZone = ztracy.ZoneN(@src(), "parse function declaration");
    defer tracyZone.End();

    const iter = ctx.tokenIterator;

    //... foo ...
    // ---^^^- should b first
    const funName = try filterCurrentToken(.identifier, ctx, eofIrptSet);
    advance(ctx);

    _ = try filterCurrentToken(.leftParen, ctx, eofIrptSet);
    advance(ctx);

    var args: [MAX_ARGS][]u8 = undefined;
    var argCount: usize = 0;

    // if EOF, main ( EOF,
    // skip parsing arguments
    // should be fine to implement this hack
    const argStart = try peekOrInterrupt(ctx, eofIrptSet);
    // fun foo ( ...
    // --------^
    if (argStart.token.tokenType != .rightParen) processArgs: while (peekOrInterrupt(ctx, eofIrptSet)) |_| {
        const argName = try filterCurrentToken(.identifier, ctx, eofIrptSet);
        // fun foo ( name ...
        // ----------^^^^

        advance(ctx);
        const typeDesignatorOrInterrupt = peekOrInterrupt(ctx, eofIrptSet);
        if (typeDesignatorOrInterrupt) |typeDesignatorCtx| switch (typeDesignatorCtx.token.tokenType) {
            .comma, .rightParen => {
                // fun foo ( name, x ...
                // --------------^
                // OR
                // fun foo ( name ) ...
                // ---------------^
                // both of these cases are handled by the following switch

                args[argCount] = iter.exchangeTokenForSource(argName);
            },

            .colon => {
                // fun foo ( name : number ...
                // ---------------^ (spaces for dramatic effect)
                advance(ctx);
                const argTypeOrInterrupt = peekOrInterrupt(ctx, eofIrptSet);
                if (argTypeOrInterrupt) |argType| {
                    // fun foo ( name : <argType> ...
                    // ------------------^^^^^^^ yeah
                    switch (argType.token.tokenType) {
                        .tyNum, .tyBool, .tyString, .identifier => {
                            ctx.pushWarning(.typesDeprecated);
                            advance(ctx);
                        },
                        .tyVoid => {
                            ctx.pushWarning(.typesDeprecated);
                            ctx.pushError(.argumentTypeCannotBeVoid);
                            advance(ctx);
                        },
                        .comma => {
                            // -----------------v DO NOT ADVANCE
                            // fun foo ( name : , ...
                            ctx.pushError(.expectedTypeToken);
                        },
                        else => {
                            ctx.pushError(.expectedTypeToken);
                            advance(ctx);
                        },
                    }

                    args[argCount] = iter.exchangeTokenForSource(argName);
                } else |err| {
                    // fun foo ( name : EOF ...
                    // -----------------^^^ (huh?)
                    ctx.pushError(.expectedTypeToken);
                    return err;
                }
            },

            else => {
                // fun foo ( name . ...
                // ---------------^ (huh?)
                // this shouldn't be a super common error, but the main case we consider is
                // fun foo ( name. name2, name3 ), where we mistype this character for a comma
                ctx.pushError(.expectedTypeAnnotation);
            },
        } else |_| {
            // fun foo ( name EOF
        }

        const continuationOrInterrupt = peekOrInterrupt(ctx, eofIrptSet);
        if (continuationOrInterrupt) |continuation| {
            switch (continuation.token.tokenType) {
                .rightParen => {
                    // fun foo ( name )
                    // ---------------^
                    if (argCount == MAX_ARGS - 1) {
                        ctx.pushError(.argLimitExceeded);
                        break;
                    } else {
                        argCount += 1;
                    }
                    break :processArgs;
                },
                .comma => {
                    // fun foo ( name, other )
                    // --------------^
                    advance(ctx);
                    if (argCount == MAX_ARGS - 1) {
                        ctx.pushError(.argLimitExceeded);
                    } else {
                        argCount += 1;
                    }
                },
                // fun foo ( name .
                // ---------------^ ??
                else => {
                    // in accordance with the previous comment we are treating it like a comma
                    advance(ctx);
                    if (argCount == MAX_ARGS - 1) {
                        ctx.pushError(.argLimitExceeded);
                    } else {
                        argCount += 1;
                    }
                },
            }
        } else |_| {}
    } else |_| {};

    // fun foo ( name, ..., nameN )
    // ---------------------------^ we need this end here
    _ = try filterCurrentToken(.rightParen, ctx, eofIrptSet);
    advance(ctx);

    // fun foo ( name ) returnType ...
    // -----------------^^^^^^^^^^
    const returnTypeTokenOrNull = peekOrInterrupt(ctx, eofIrptSet) catch |e| {
        ctx.pushError(.expectedTypeToken);
        return e;
    };
    switch (returnTypeTokenOrNull.token.tokenType) {
        .tyBool, .tyNum, .tyString, .tyVoid => {
            ctx.pushWarning(.typesDeprecated);
            advance(ctx);
        },
        // Start of function body.
        // -----------v
        // fun foo () { ... }
        .leftBrace => {},
        else => {
            advance(ctx);
            ctx.pushError(.{ .expectedToken = .{ .expected = .leftBrace } });
        },
    }

    const argNames = args[0..argCount];
    // Function body
    const stmts = try blockRule(ctx, astgen);

    astgen.newFunction(ctx.tokenIterator.exchangeTokenForSource(funName), argNames, stmts);
}

/// Variable declarations are now allowed in the top level, so this takes an interrupt level arg
/// since it can be both brace interrupted (block) and eof interrupted (top-level).
/// This needs to process its own semicolon.
fn variableDeclarationRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const tracyZone = ztracy.ZoneN(@src(), "try parse variable declaration");
    defer tracyZone.End();

    const iter = ctx.tokenIterator;
    const decl = try peekOrInterrupt(ctx, interruptSet);

    // this is fed by the declaration rule so this should NEVER run
    if (decl.token.tokenType != .kwVar) {
        unreachable;
    }
    advance(ctx);

    // var foo ...
    // ^^^-^^^
    const nameToken = try peekOrInterrupt(ctx, interruptSet);
    if (nameToken.token.tokenType != .identifier) {
        ctx.pushError(.{ .expectedToken = .{ .expected = .identifier } });
    }

    advance(ctx);
    const typeHintOrEqualsCtx = peekOrInterrupt(ctx, interruptSet) catch |e| {
        // var foo EOF - we never got a semicolon :(
        ctx.pushError(.expectedTypeAnnotation);
        return e;
    };
    const typeHintOrEquals = typeHintOrEqualsCtx.token;
    switch (typeHintOrEquals.tokenType) {
        .colon => {
            advance(ctx);

            // var foo : typeToken
            // ----------^^^^^^^^^
            const typeToken = peekOrInterrupt(ctx, interruptSet) catch |e| {
                // var foo : EOF
                ctx.pushError(.expectedTypeToken);
                ctx.pushError(.{ .expectedToken = .{ .expected = .semicolon } });
                return e;
            };
            _ = switch (typeToken.token.tokenType) {
                .tyBool => .bool,
                .tyNum => .number,
                .tyString => .string,
                .tyVoid => .nil,
                else => e: {
                    ctx.pushError(.expectedTypeToken);
                    break :e .nil;
                },
            };
            // hopefully optimized into the previous switch
            _ = switch (typeToken.token.tokenType) {
                .tyBool, .tyNum, .tyString, .tyVoid => {
                    ctx.pushWarning(.typesDeprecated);
                },
                else => {},
            };

            advance(ctx);

            // var foo : typeToken
            // ----------^^^^^^^^^
            const nextCtx = try peekOrInterrupt(ctx, interruptSet);
            const next = nextCtx.token;
            const initialValue: ExprHandle = val: {
                switch (next.tokenType) {
                    // var foo : typeToken = ...
                    // --------------------^
                    .equal => {
                        advance(ctx);
                        break :val try expressionRule(ctx, astgen, interruptSet);
                    },
                    // var foo : typeToken ;
                    // --------------------^ in the event this is not a semicolon it will be caught
                    else => {
                        break :val astgen.newExpression(.{ .literal = .nil });
                    },
                }
            };

            _ = astgen.newStatement(.{
                .declaration = .{
                    .name = iter.exchangeTokenForSource(nameToken.token),
                    .val = initialValue,
                },
            });
        },
        .equal => {
            // var foo = ...
            // --------^ rudimentary type inference
            advance(ctx);
            _ = astgen.newStatement(.{
                .declaration = .{
                    .name = iter.exchangeTokenForSource(nameToken.token),
                    .val = try expressionRule(ctx, astgen, interruptSet),
                },
            });
        },
        .semicolon => {
            // var foo; - this is allowed
            // -------^
            _ = astgen.newStatement(.{
                .declaration = .{
                    .name = iter.exchangeTokenForSource(nameToken.token),
                    .val = astgen.newExpression(.{ .literal = .nil }),
                },
            });
            advance(ctx);
        },
        else => {
            // var foo . - we need a semicolon here
            // --------^ we won't advance here, instead leave it
            // the next statement scan will go down to primary and mark it as
            // unrecognized then advance itself
            ctx.pushError(.{ .expectedToken = .{ .expected = .semicolon } });
        },
    }

    // var foo (...) ; <-- if this isn't a semicolon, we're still at the end of the line
    _ = try filterCurrentToken(.semicolon, ctx, interruptSet);
    advance(ctx);
}

/// This function only takes EOF and/or brace interrupts, and it eagerly consumes any brace
/// as its own. Therefore, this actually doesn't need a interruptSet argument.
fn blockRule(ctx: Context, astgen: *AST) !StmtRange {
    const irptSet = InterruptLevelSet.init(.{.eof});
    const innerIrptSet = InterruptLevelSet.init(.{ .eof, .brace });
    const tracyZone = ztracy.ZoneN(@src(), "parse code block");
    defer tracyZone.End();

    // this should always be leftBrace since it's fed via the statement rule
    _ = try filterCurrentToken(.leftBrace, ctx, irptSet);
    advance(ctx);

    // block body
    const stmtStart: u32 = @truncate(astgen.statementList.items.len);

    stmts: while (peekOrInterrupt(ctx, innerIrptSet)) |_| {
        declarationRule(ctx, astgen, innerIrptSet) catch |e| {
            if (isInterruptAtExact(e, .eof)) {
                return e;
            } else {
                // must be a brace interrupt because we specified brace level or above
                // this means our body is done
                break :stmts;
            }
        };
    } else |_| {}

    // when we are interrupted by either EOF or right brace
    const stmtEnd: u32 = @truncate(astgen.statementList.items.len);
    _ = filterCurrentToken(.rightBrace, ctx, irptSet) catch {};
    const retInfo = StmtRange{ .start = stmtStart, .end = stmtEnd };

    _ = try filterCurrentToken(.rightBrace, ctx, irptSet);
    advance(ctx);
    return retInfo;
}

/// EOF or Brace.
/// "for" "(" ( varDecl | exprStmt | ";" ) expression? ";" expression? ")" statement
fn forRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const tracyZone = ztracy.ZoneN(@src(), "parse for statement");
    defer tracyZone.End();

    const outerSemiInterrupt = interruptSet.setUnion(.init(.{.semicolon}));
    const innerParenInterrupt = interruptSet.setUnion(.init(.{.parenthesis}));

    // should not error but whatever
    _ = try filterCurrentToken(.kwFor, ctx, interruptSet);
    advance(ctx);

    setup: {
        _ = try filterCurrentToken(.leftParen, ctx, outerSemiInterrupt);
        advance(ctx);

        const firstStmt = try peekOrInterrupt(ctx, interruptSet);
        _ = switch (firstStmt.token.tokenType) {
            .semicolon => advance(ctx),
            .kwVar => variableDeclarationRule(ctx, astgen, innerParenInterrupt),
            else => expressionStatementRule(ctx, astgen, innerParenInterrupt),
        } catch |e| {
            if (isInterruptAtExact(e, .parenthesis)) {
                advance(ctx);
                break :setup;
            } else {
                return e;
            }
        };

        const secondStmt = try peekOrInterrupt(ctx, interruptSet);
        _ = switch (secondStmt.token.tokenType) {
            .semicolon => advance(ctx),
            else => expressionStatementRule(ctx, astgen, innerParenInterrupt),
        } catch |e| {
            if (isInterruptAtExact(e, .parenthesis)) {
                advance(ctx);
                break :setup;
            } else {
                return e;
            }
        };

        const thirdStmt = try peekOrInterrupt(ctx, interruptSet);
        _ = switch (thirdStmt.token.tokenType) {
            .rightParen => NULL_HANDLE,
            else => expressionRule(ctx, astgen, innerParenInterrupt),
        } catch |e| err: {
            if (isInterruptAtExact(e, .parenthesis)) {
                break :err NULL_HANDLE;
            } else {
                return e;
            }
        };

        _ = try filterCurrentToken(.rightParen, ctx, interruptSet);
    }
    advance(ctx);
    // body!!
    try statementRule(ctx, astgen, interruptSet);
}

/// the only case where a brace should interrupt this is "while }", but this must be accounted for nonetheless.
fn whileRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const innerSemiInterrupt = interruptSet.setUnion(.init(.{.semicolon}));

    // TODO: fix interrupt levels
    const tracyZone = ztracy.ZoneN(@src(), "parse if statement");
    defer tracyZone.End();

    // should never error due to this being fed by statement rule
    _ = try filterCurrentToken(.kwWhile, ctx, interruptSet);
    advance(ctx);

    // while (
    // ------^ because if statements have a statement body (i.e. if (foo) return bar; is valid),
    //      a semicolon here means we're cooked
    _ = filterCurrentToken(.leftParen, ctx, innerSemiInterrupt) catch |e| {
        // we expected a conditional and got a break
        ctx.pushError(.expectedExpression);
        return e;
    };
    advance(ctx);

    // while ( ...
    // --------^^^ pos
    // use the result later

    // while ( expr ;
    // -------------^ because if statements have a statement body (i.e. if (foo) return bar; is valid),
    //                a semicolon here means we're cooked
    // while ( expr )
    //              ^ position will be left here assuming things go ok
    _ = try expressionRule(ctx, astgen, innerSemiInterrupt);

    // while ( expr )
    // -------------^
    // we are forced to accept semicolon breaks for the same reason
    _ = try filterCurrentToken(.rightParen, ctx, innerSemiInterrupt);
    advance(ctx);

    // while ( expr ) body
    // ---------------^^^^
    // this uses the brace interrupt level as statements can accept semicolons
    try statementRule(ctx, astgen, interruptSet.setUnion(.init(.{.brace})));
}

/// the only case where a brace should interrupt this is "if }", but this must be accounted for nonetheless.
fn ifRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const innerSemiInterrupt = interruptSet.setUnion(.init(.{.semicolon}));

    const tracyZone = ztracy.ZoneN(@src(), "parse if statement");
    defer tracyZone.End();

    // should never error due to this being fed by statement rule
    _ = try filterCurrentToken(.kwIf, ctx, interruptSet);
    advance(ctx);

    // if (
    // ---^ because if statements have a statement body (i.e. if (foo) return bar; is valid),
    //      a semicolon here means we're cooked
    _ = filterCurrentToken(.leftParen, ctx, innerSemiInterrupt) catch |e| {
        // we expected a conditional and got a break
        ctx.pushError(.expectedExpression);
        return e;
    };
    advance(ctx);

    // if ( ...
    // -----^^^ pos
    // use the result later

    // if ( expr ;
    // ----------^ because if statements have a statement body (i.e. if (foo) return bar; is valid),
    //            a semicolon here means we're cooked
    // if ( expr )
    //           ^ position will be left here assuming things go ok
    _ = try expressionRule(ctx, astgen, innerSemiInterrupt);

    // if ( expr )
    // ----------^
    // we are forced to accept semicolon breaks for the same reason
    _ = try filterCurrentToken(.rightParen, ctx, innerSemiInterrupt);
    advance(ctx);

    // if ( expr ) body
    // ------------^^^^
    // this uses the brace interrupt level as statements can accept semicolons
    try statementRule(ctx, astgen, interruptSet);

    // if ( expr ) body else?
    // -----------------^^^
    // this is the bridge to an optional part, so we shouldn't be returning interrupts (it should be treated as the next line)
    const possibleElse = peekOrInterrupt(ctx, innerSemiInterrupt) catch return;
    if (possibleElse.token.tokenType != .kwElse) {
        // an example of when this might happen:
        // if ( expr ) foo(); bar();
        // -------------------^^^ where the cursor would be
        return;
    }

    // if ( expr ) ... else ...
    // ---------------------^^^
    advance(ctx);
    // this uses the brace interrupt level as statements can accept semicolons
    try statementRule(ctx, astgen, interruptSet);
}

/// This needs either brace interrupt level or EOF level.
fn statementRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));

    const tracyZone = ztracy.ZoneN(@src(), "parse statement");
    defer tracyZone.End();
    const firstToken = try peekOrInterrupt(ctx, interruptSet);

    // again, i think this is the best way to express how the statement rule branches into 3 different other rules
    switch (firstToken.token.tokenType) {
        .leftBrace => _ = try blockRule(ctx, astgen),
        .kwReturn => _ = try returnRule(ctx, astgen, interruptSet),
        .kwFor => _ = try forRule(ctx, astgen, interruptSet),
        .kwWhile => _ = try whileRule(ctx, astgen, interruptSet),
        .kwIf => _ = try ifRule(ctx, astgen, interruptSet),
        .semicolon => {
            ctx.pushError(.expectedStatement);
            advance(ctx);
            return;
        },
        else => _ = try expressionStatementRule(ctx, astgen, interruptSet),
    }
}

/// interruptSet should be either brace or EOF or brace/eof/paren or eof/paren (for statements).
fn expressionStatementRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })) or interruptSet.setEq(.init(.{ .eof, .parenthesis })) or interruptSet.setEq(.init(.{ .eof, .brace, .parenthesis })));

    _ = try expressionRule(ctx, astgen, interruptSet);

    const sc = try filterCurrentToken(.semicolon, ctx, interruptSet);
    // if a semicolon ends the line, eg (1 + 2);, then advance as is the positional contract
    // else, eg (1 + 2)a, assume a missing semicolon and that this token is the start of the next line
    if (sc.tokenType == .semicolon) {
        advance(ctx);
    }
}

/// The grammar expects this to process its own semicolon.
/// Similar to expr statements, this can either be interrupted by braces or eof, so this accepts that parameter.
fn returnRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !void {
    assert(interruptSet.setEq(.init(.{.eof})) or interruptSet.setEq(.init(.{ .eof, .brace })));
    const tracyZone = ztracy.ZoneN(@src(), "try parse return");
    defer tracyZone.End();

    const ret = try peekOrInterrupt(ctx, interruptSet);
    if (ret.token.tokenType != .kwReturn) {
        // should never happen because this is fed by the statement rule
        unreachable;
    }

    // return (...)
    // -------^^^^^ pos after this advance call
    advance(ctx);

    // There are 4 typical cases that arise from this.
    // 1. return (expr) ; - Note that we don't care whether expr is valid for parsing purposes.
    // 2. return ;
    // 3. return (expr) EOF - The following two cases are syntax errors.
    // 4. return EOF

    const innerInterruptSet = interruptSet.setUnion(.init(.{.semicolon}));
    if (peekOrInterrupt(ctx, innerInterruptSet)) |_| {
        const val = expressionRule(ctx, astgen, innerInterruptSet) catch |e| {
            if (isInterruptAtExact(e, .semicolon)) {
                // basically the same case 1, this rule doesn't care if the expression is malformed or not
                advance(ctx);
                return;
            }
            // case 3
            _ = filterCurrentToken(.semicolon, ctx, interruptSet) catch {};
            return e;
        };

        _ = astgen.newStatement(.{ .funReturn = val });
        // return (expr) ; <- case 1
        _ = try filterCurrentToken(.semicolon, ctx, interruptSet);
        advance(ctx);
    } else |e| {
        if (isInterruptAtExact(e, .semicolon)) {
            // case 2
            advance(ctx);
            return;
        }
        // case 4
        _ = filterCurrentToken(.semicolon, ctx, interruptSet) catch {};
        return e;
    }
}

fn expressionRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!ExprHandle {
    const tracyZone = ztracy.ZoneN(@src(), "try parse expression");
    defer tracyZone.End();

    _ = peekOrInterrupt(ctx, interruptSet) catch {
        ctx.pushError(.expectedExpression);
        return NULL_HANDLE;
    };
    return try assignmentRule(ctx, astgen, interruptSet);
}

// PRIORITY TODO: implement the adjusted grammar
fn assignmentRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const tracyZone = ztracy.ZoneN(@src(), "try parse assignment or fallthrough");
    defer tracyZone.End();

    // this is hacky but whatever!!
    const prevPosition = ctx.tokenIterator.*;

    // foo = ...
    // ^^^----
    const name = try peekOrInterrupt(ctx, interruptSet);
    if (name.token.tokenType != .identifier) {
        // assignment = (... | logic_or)
        return try orRule(ctx, astgen, interruptSet);
    }

    advance(ctx);

    // foo = ...
    // ----^
    const eq = try peekOrInterrupt(ctx, interruptSet);
    if (eq.token.tokenType != .equal) {
        // foo ...
        // ----^^^ we need to return things to how they were before we fallthrough to the next rule
        ctx.tokenIterator.* = prevPosition;
        return try orRule(ctx, astgen, interruptSet);
    }

    advance(ctx);

    // foo = ...
    // ------^^^
    const val = try expressionRule(ctx, astgen, interruptSet);
    _ = astgen.newStatement(.{
        .assignment = .{
            .name = ctx.tokenIterator.exchangeTokenForSource(name.token),
            .val = val,
        },
    });

    // Per the langauge spec in chapter 8.4.2, an assignment expression returns the newly assigned value.
    return val;
}

// might be the most atrocious function body i've ever written
/// RULE POSITIONAL CONTRACT:
/// If interrupted:
/// Head remains on the token causing the interrupt.
/// (1 + 2;
/// ------^ interrupt, head position
/// If successful:
/// Head is on the token after the primary.
/// 1 ...
/// ---^ head position
inline fn binaryRule(ctx: Context, astgen: *AST, comptime ruleName: [:0]const u8, comptime matches: []const TokenToBinaryExpr, previousRule: fn (Context, *AST, InterruptLevelSet) ParseInterruptSignal!ExprHandle, interruptSet: InterruptLevelSet) ParseInterruptSignal!ExprHandle {
    const tracyZone = ztracy.ZoneN(@src(), "try parse binary " ++ ruleName);
    defer tracyZone.End();

    var expression = try previousRule(ctx, astgen, interruptSet);
    while (peekOrInterrupt(ctx, interruptSet)) |tok| {
        // 5 * 5 +
        //
        _ = matchTokenToExprOrNull(tok.token.tokenType, matches) orelse break;

        advance(ctx);

        const right = try previousRule(ctx, astgen, interruptSet);

        expression = astgen.newExpression(.{ .binary = .{ .lhs = expression, .rhs = right } });
    } else |_| {}
    return expression;
}
fn orRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{.{ .key = .kwOr, .value = .bOr }};
    return binaryRule(ctx, astgen, "or", matches, andRule, interruptSet);
}
fn andRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{.{ .key = .kwAnd, .value = .bAnd }};
    return binaryRule(ctx, astgen, "and", matches, equalityRule, interruptSet);
}
fn equalityRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{ .{ .key = .bangEqual, .value = .notEquality }, .{ .key = .equalEqual, .value = .equality } };
    return binaryRule(ctx, astgen, "equality", matches, comparisonRule, interruptSet);
}
fn comparisonRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{ .{ .key = .greater, .value = .greater }, .{ .key = .greaterEqual, .value = .greaterEqual }, .{ .key = .less, .value = .less }, .{ .key = .lessEqual, .value = .lessEqual } };
    return binaryRule(ctx, astgen, "comparison", matches, termRule, interruptSet);
}
fn termRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{ .{ .key = .plus, .value = .add }, .{ .key = .minus, .value = .subtract } };
    return binaryRule(ctx, astgen, "term", matches, factorRule, interruptSet);
}
fn factorRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) !ExprHandle {
    const matches = &[_]TokenToBinaryExpr{ .{ .key = .star, .value = .multiply }, .{ .key = .slash, .value = .divide }, .{ .key = .percent, .value = .modulo } };
    return binaryRule(ctx, astgen, "factor", matches, unaryRule, interruptSet);
}
fn unaryRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!ExprHandle {
    const tracyZone = ztracy.ZoneN(@src(), "try parse unary");
    defer tracyZone.End();

    const opToken = peekOrInterrupt(ctx, interruptSet) catch return functionCallOrVariableRule(ctx, astgen, interruptSet);

    _ = switch (opToken.token.tokenType) {
        .bang => .negateBool,
        .minus => .negate,
        else => return functionCallOrVariableRule(ctx, astgen, interruptSet),
    };

    advance(ctx);

    const right = try unaryRule(ctx, astgen, interruptSet);

    return astgen.newExpression(.{ .unary = .{ .rhs = right } });
}

// Calls and variable usages both start with an identifier, so they're combined into one rule.
/// RULE POSITIONAL CONTRACT:
/// If interrupted:
/// Head remains on the token causing the interrupt.
/// (1 + 2;
/// ------^ interrupt, head position
/// If successful:
/// Head is on the token after the primary.
/// 1 ...
/// ---^ head position
///
/// note: as per the grammar specification, method chaining is possible :)
/// but this is also "legal": foo()()()()
fn functionCallOrVariableRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!ExprHandle {
    const iter = ctx.tokenIterator;

    const tracyZone = ztracy.ZoneN(@src(), "try parse call/dot notation (fallthrough to primary)");
    defer tracyZone.End();

    const nameCtx = peekOrInterrupt(ctx, interruptSet) catch return primaryRule(ctx, astgen, interruptSet);

    // TODO: use later!
    _ = try primaryRule(ctx, astgen, interruptSet);

    while (peekOrInterrupt(ctx, interruptSet)) |start| {
        if (start.token.tokenType == .leftParen) {
            // Function call:
            // IDENTIFIER "(" ( expression "," )* expression? ")"
            //
            // Handled malformed inputs:
            // Statement end before closing parenthesis
            // foo(; - expected right paren,found semicolon
            //
            // Missing comma
            // foo(a b)
            // ------^ expected comma, found expression
            //
            // TODO:
            // Interrupted argument
            // foo(1 + )
            // --------^ interrupt
            advance(ctx);
            var args: [MAX_ARGS]ExprHandle = undefined;
            var argNums: usize = 0;

            // crazy nesting lol
            arguments: {
                const firstArg = peekOrInterrupt(ctx, interruptSet) catch break :arguments;
                if (firstArg.token.tokenType == .rightParen) {
                    break :arguments;
                }

                while (peekOrInterrupt(ctx, interruptSet)) |t| {
                    if (t.token.tokenType == .rightParen) {
                        // this path is only taken if we advance
                        // from a comma specifying another argument,
                        // and we encounter the right paren instead
                        ctx.log.push(.expectedExpression, t);
                        break;
                    }

                    const argExpr = try expressionRule(ctx, astgen, interruptSet);
                    if (argNums < MAX_ARGS) {
                        args[argNums] = argExpr;
                    } else {
                        ctx.pushError(.argLimitExceeded);
                    }
                    argNums += 1;

                    const continuation = peekOrInterrupt(ctx, interruptSet) catch |e| {
                        if (isInterruptAtExact(e, .parenthesis)) {
                            // call (1 + )
                            // ----------^ interrupt
                            advance(ctx);
                            return NULL_HANDLE;
                        }
                        _ = filterCurrentToken(.rightParen, ctx, interruptSet) catch return NULL_HANDLE;
                        return astgen.newFunctionCall(iter.exchangeTokenForSource(nameCtx.token), args[0..argNums]);
                    };
                    switch (continuation.token.tokenType) {
                        .comma => {
                            advance(ctx);
                        },
                        .rightParen => break,
                        // If it's unrecognized, then we treat it as if it were
                        // the start of the next argument (we assume they forgot the comma).
                        else => {
                            // hacky but it works
                            _ = filterCurrentToken(.comma, ctx, interruptSet) catch {};
                        },
                    }
                } else |_| {}
            }

            // Ending right parenthesis. If an interrupt occured (semicolon or EOF), do not advance
            // as the statement will want to use the current token.
            const end = peekOrInterrupt(ctx, interruptSet);
            if (end) |t| {
                advance(ctx);
                // TODO: fix!!!
                if (t.token.tokenType == .rightParen) {
                    _ = astgen.newFunctionCall(iter.exchangeTokenForSource(nameCtx.token), args[0..argNums]);
                } else {
                    _ = filterCurrentToken(.rightParen, ctx, interruptSet) catch {};
                    _ = NULL_HANDLE;
                }
            } else |_| {
                // TODO: FIX AS WELL!!!!
                _ = filterCurrentToken(.rightParen, ctx, interruptSet) catch {};
                _ = NULL_HANDLE;
            }
        } else if (start.token.tokenType == .dot) {
            advance(ctx);

            const fieldName = peekOrInterrupt(ctx, interruptSet) catch break;
            if (fieldName.token.tokenType != .identifier) {
                // IDEN "." ...
                // ------^
                ctx.pushError(.{ .expectedToken = .{ .expected = .identifier } });
                break;
            }
            advance(ctx);
        } else {
            // remember that other stuff comes after this!
            break;
        }
    } else |_| {}
    return astgen.newExpression(.{ .variable = iter.exchangeTokenForSource(nameCtx.token) });
}

/// RULE POSITIONAL CONTRACT:
/// If interrupted:
/// Head remains on the token causing the interrupt.
/// (1 + 2;
/// ------^ interrupt, head position
/// If successful:
/// Head is on the token after the primary.
/// 1 ...
/// ---^ head position
fn primaryRule(ctx: Context, astgen: *AST, interruptSet: InterruptLevelSet) ParseInterruptSignal!ExprHandle {
    const tracyZone = ztracy.ZoneN(@src(), "try parse primary");
    defer tracyZone.End();

    const iter = ctx.tokenIterator;
    const tok = peekOrInterrupt(ctx, interruptSet) catch |e| {
        ctx.pushError(.expectedExpression);
        return e;
    };

    const result = switch (tok.token.tokenType) {
        .leftParen => grouping: {
            const innerInterruptSet = InterruptLevelSet.setUnion(interruptSet, .init(.{.parenthesis}));

            advance(ctx);
            const expr = expressionRule(ctx, astgen, innerInterruptSet) catch |e| {
                if (isInterruptAtExact(e, .parenthesis)) {
                    // ( 1 + )
                    // ------^ interrupt here
                    advance(ctx);
                    return NULL_HANDLE;
                }
                return e;
            };

            // current will be the token following expr
            // the only other interrupt level above semicolon is right paren, which we don't want to interfere with our stuff
            const endParen = peekOrInterrupt(ctx, interruptSet) catch |e| {
                ctx.pushError(.{ .expectedToken = .{ .expected = .rightParen } });
                return e;
            };
            if (endParen.token.tokenType != .rightParen) {
                ctx.pushError(.{ .expectedToken = .{ .expected = .rightParen } });
                return NULL_HANDLE;
            }
            break :grouping expr;
        },
        .number => astgen.newExpression(.{ .literal = .{ .number = std.fmt.parseFloat(f128, iter.exchangeTokenForSource(tok.token)) catch 0 } }),
        .string => astgen.newExpression(.{ .literal = .{ .string = iter.exchangeTokenForSource(tok.token) } }),
        .kwNil => astgen.newExpression(.{ .literal = .nil }),
        .kwTrue => astgen.newExpression(.{ .literal = .true }),
        .kwFalse => astgen.newExpression(.{ .literal = .false }),
        // TODO: process this!!!!!!
        .identifier => NULL_HANDLE,
        else => {
            // Since this is the last rule checked, a rejection means there's no expression.
            // If we're calling the expression rules, we definitely need one.
            ctx.pushError(.expectedExpression);
            advance(ctx);
            return NULL_HANDLE;
        },
    };
    advance(ctx);
    return result;
}
