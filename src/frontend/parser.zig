const std = @import("std");

const Lexer = @import("lexer.zig").Lexer;
const tok = @import("token.zig");
const ast = @import("ast.zig");
const Statement = ast.Statement;
const Expression = ast.Expression;
const TokenType = tok.TokenType;
const Token = tok.Token;

const File = @import("../module.zig").File;
const UUID = @import("../utils/index.zig").UUID;

const Precedence = enum(u4) {
    lowest,
    assign,
    range,
    @"or",
    @"and",
    equals,
    less_greater,
    sum,
    product,
    prefix,
    call,
    index,

    fn val(self: Precedence) u4 {
        return @backingInt(self);
    }
};

fn findPrecedence(token_type: TokenType) Precedence {
    return switch (token_type) {
        .dot_dot => .range,
        .@"or" => .@"or",
        .@"and" => .@"and",
        .equal, .plus_equal, .minus_equal, .slash_equal, .star_equal, .percent_equal => .assign,
        .equal_equal, .bang_equal => .equals,
        .less, .greater, .less_equal, .greater_equal => .less_greater,
        .plus, .minus => .sum,
        .slash, .star, .percent => .product,
        .left_paren => .call,
        .left_bracket => .index,
        .dot => .index,
        else => .lowest,
    };
}

pub const Parser = struct {
    current_token: Token,
    peek_token: Token,
    allocator: std.mem.Allocator,
    lexer: *Lexer,
    file: *File,
    file_index: usize = 0,
    group_depth: usize = 0,
    had_error: bool = false,
    pending_comments: std.ArrayList(Statement) = .empty,

    pub const Error = error{
        ParserError,
        OutOfMemory,
        Overflow,
        InvalidCharacter,
    };

    inline fn allocate(self: Parser, value: anytype) !*@TypeOf(value) {
        const T = @TypeOf(value);
        std.debug.assert(@typeInfo(T) != .pointer);
        const ptr = try self.allocator.create(T);
        ptr.* = value;
        return ptr;
    }

    /// Writer-friendly representation of a token for error messages. For
    /// identifiers/numbers/strings we prefer the actual source text; for
    /// punctuation/keywords we use the symbolic display form.
    fn tokenLexeme(self: *Parser, token: Token) []const u8 {
        return switch (token.token_type) {
            .identifier, .number, .string, .string_fragment => if (self.file.source) |src|
                src[token.start..token.end]
            else
                Token.toDisplay(token.token_type),
            .eof => "end of file",
            else => Token.toDisplay(token.token_type),
        };
    }

    inline fn fail(self: *Parser, comptime msg: []const u8, token: Token, args: anytype) Error {
        self.had_error = true;
        try self.file.module.errors.add(self.file.path, msg, token, .err, args);
        return Error.ParserError;
    }

    inline fn failSpan(
        self: *Parser,
        comptime msg: []const u8,
        start_token: Token,
        end_token: ?Token,
        args: anytype,
    ) Error {
        self.had_error = true;
        try self.file.module.errors.addSpan(self.file.path, msg, start_token, end_token, .err, args);
        return Error.ParserError;
    }

    inline fn failSpanWithHelp(
        self: *Parser,
        comptime msg: []const u8,
        start_token: Token,
        end_token: ?Token,
        args: anytype,
        suggestion: ?[]const u8,
        note: ?[]const u8,
    ) Error {
        self.had_error = true;
        try self.file.module.errors.addSpanWithHelp(self.file.path, msg, start_token, end_token, .err, args, suggestion, note);
        return Error.ParserError;
    }

    pub fn synchronize(self: *Parser) void {
        while (!self.currentIs(.eof)) {
            switch (self.current_token.token_type) {
                .include,
                .class,
                .@"enum",
                .enumseq,
                .@"var",
                .@"const",
                .bough,
                .divert,
                .colon,
                .tilde,
                .fork,
                .@"extern",
                .@"fn",
                .@"for",
                .fin,
                .@"if",
                .@"switch",
                .@"while",
                .@"return",
                .left_brace,
                .comment,
                => return,
                else => self.next(),
            }
        }
    }

    fn print(self: *Parser, msg: []const u8) void {
        const peek_source = if (self.peekIs(.eof)) "[eof]" else self.file.source[self.peek_token.start..self.peek_token.end];
        std.log.warn("=={s}== -- {}:{s} -- {}:{s}", .{ msg, self.current_token.token_type, self.file.source[self.current_token.start..self.current_token.end], self.peek_token.token_type, peek_source });
    }

    pub fn next(self: *Parser) void {
        self.current_token = self.peek_token;
        switch (self.current_token.token_type) {
            .left_paren, .left_bracket => self.group_depth += 1,
            .right_paren, .right_bracket => self.group_depth -|= 1,
            else => {},
        }
        self.peek_token = self.lexer.next(self.file_index);
        while (self.peek_token.token_type == .comment) {
            if (self.file.source) |source| {
                self.pending_comments.append(self.allocator, .{
                    .token = self.peek_token,
                    .type = .{ .comment = source[self.peek_token.start..self.peek_token.end] },
                }) catch {};
            }
            self.peek_token = self.lexer.next(self.file_index);
        }
    }

    fn consumeIdentifier(self: *Parser) ![]const u8 {
        try self.expectCurrent(.identifier);
        const name = try self.getStringValue();
        self.next();
        return name;
    }

    fn getStringValue(self: *Parser) ![]const u8 {
        return try self.allocator.dupe(u8, self.file.source.?[self.current_token.start..self.current_token.end]);
    }

    pub fn statement(self: *Parser) Error!Statement {
        self.group_depth = @intFromBool(self.currentIs(.left_paren));
        return switch (self.current_token.token_type) {
            .include => try self.includeStatement(),
            .class => try self.classDeclaration(),
            .@"enum", .enumseq => try self.enumDeclaration(),
            .@"var", .@"const" => try self.varDeclaration(),
            .bough => try self.boughStatement(),
            .divert => try self.divertStatement(),
            .colon => try self.dialogueStatement(),
            .tilde => try self.choiceStatement(),
            .fork => try self.forkStatement(),
            .@"extern", .@"fn" => try self.functionDeclaration(),
            .@"for" => try self.forStatement(),
            .fin => .{ .token = self.current_token, .type = .fin },
            .@"if" => try self.ifStatement(),
            .@"switch" => try self.switchStatement(),
            .@"while" => try self.whileStatement(),
            .@"return" => try self.returnStatement(),
            .@"break" => try self.breakStatement(),
            .@"continue" => try self.continueStatement(),
            .comment => .{
                .token = self.current_token,
                .type = .{ .comment = try self.getStringValue() },
            },
            .left_brace => .{
                .token = self.current_token,
                .type = .{
                    .block = try self.block(),
                },
            },
            else => .{
                .token = self.current_token,
                .type = .{
                    .expression = try self.expression(.lowest),
                },
            },
        };
    }

    fn includeStatement(self: *Parser) Error!Statement {
        const start = self.current_token;
        self.next();

        if (!self.currentIs(.string)) {
            return self.failSpan(
                "'include' must be followed by a file path string",
                start,
                self.current_token,
                .{},
            );
        }

        const path_token = self.current_token;
        const path = try self.getStringValue();

        if (self.file.path.len == 0) return self.failSpan("Cannot include. Current file path not set", start, path_token, .{});

        // Resolve path to module-root-relative form.
        // The file should already exist in module.includes from the resolution phase.
        const resolved = self.file.module.resolveIncludePath(self.file, path) catch {
            return self.failSpan("Could not resolve include path '{s}'", start, path_token, .{path});
        };

        if (self.file.module.includes.get(resolved)) |_| {
            return .{
                .token = start,
                .type = .{
                    .include = .{
                        .path = path,
                        .path_token = path_token,
                    },
                },
            };
        }

        return self.failSpan("Include file '{s}' not found", start, path_token, .{resolved});
    }

    fn classDeclaration(self: *Parser) Error!Statement {
        const start = self.current_token;
        self.next();
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        try self.expectCurrent(.left_brace);
        self.next();

        var names = std.ArrayList([]const u8).empty;
        var name_tokens = std.ArrayList(Token).empty;
        var fields = std.ArrayList(Expression).empty;
        var methods = std.ArrayList(Statement).empty;
        var comments = std.ArrayList(Statement).empty;
        errdefer {
            names.deinit(self.allocator);
            name_tokens.deinit(self.allocator);
            fields.deinit(self.allocator);
            methods.deinit(self.allocator);
            comments.deinit(self.allocator);
        }

        while (!self.currentIs(.right_brace)) {
            try self.drainCommentsBeforeCurrent(&comments);
            if (self.currentIs(.@"fn")) {
                var method = try self.functionDeclaration();
                method.type.function.is_method = true;
                try methods.append(self.allocator, method);
                self.next();
            } else {
                const field_name_token = self.current_token;
                try names.append(self.allocator, try self.consumeIdentifier());
                try name_tokens.append(self.allocator, field_name_token);
                try self.expectCurrent(.equal);
                self.next();
                const field = try self.expression(.lowest);
                try fields.append(self.allocator, field);
                self.next();
            }

            if (self.currentIs(.comma)) self.next();
            if (self.currentIs(.eof)) return self.fail("Unterminated class body", start, .{});
        }

        try self.expectCurrent(.right_brace);
        try self.drainCommentsBeforeCurrent(&comments);
        if (names.items.len != fields.items.len) return self.fail("Missing field assignment value", self.current_token, .{});
        return .{
            .token = start,
            .type = .{
                .class = .{
                    .name = name,
                    .name_token = name_token,
                    .field_names = try names.toOwnedSlice(self.allocator),
                    .field_name_tokens = try name_tokens.toOwnedSlice(self.allocator),
                    .fields = try fields.toOwnedSlice(self.allocator),
                    .methods = try methods.toOwnedSlice(self.allocator),
                    .comments = try comments.toOwnedSlice(self.allocator),
                },
            },
        };
    }

    fn enumDeclaration(self: *Parser) Error!Statement {
        const start = self.current_token;
        const is_seq = start.token_type == .enumseq;
        self.next();
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        try self.expectCurrent(.left_brace);
        self.next();
        var values = std.ArrayList([]const u8).empty;
        errdefer values.deinit(self.allocator);
        var value_tokens = std.ArrayList(Token).empty;
        errdefer value_tokens.deinit(self.allocator);
        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);
        while (!self.currentIs(.right_brace)) {
            try self.drainCommentsBeforeCurrent(&comments);
            try value_tokens.append(self.allocator, self.current_token);
            try values.append(self.allocator, try self.consumeIdentifier());
            if (self.currentIs(.comma)) self.next();
        }
        try self.drainCommentsBeforeCurrent(&comments);
        return .{
            .token = start,
            .type = .{
                .@"enum" = .{
                    .is_seq = is_seq,
                    .name = name,
                    .name_token = name_token,
                    .values = try values.toOwnedSlice(self.allocator),
                    .value_tokens = try value_tokens.toOwnedSlice(self.allocator),
                    .comments = try comments.toOwnedSlice(self.allocator),
                },
            },
        };
    }

    fn varDeclaration(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        const is_mutable = self.currentIs(.@"var");
        self.next();
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        try self.expectCurrent(.equal);
        self.next();
        const expr = try self.expression(.lowest);
        return .{
            .token = start_token,
            .type = .{
                .variable = .{
                    .name = name,
                    .name_token = name_token,
                    .initializer = expr,
                    .is_mutable = is_mutable,
                },
            },
        };
    }

    fn functionDeclaration(self: *Parser) Error!Statement {
        const start = self.current_token;
        var is_extern = false;
        if (self.currentIs(.@"extern")) {
            is_extern = true;
            self.next();
        }
        self.next(); // skip fn
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        var list = std.ArrayList([]const u8).empty;
        errdefer list.deinit(self.allocator);

        try self.expectCurrent(.pipe);
        self.next();
        if (self.currentIs(.identifier)) {
            try list.append(self.allocator, try self.consumeIdentifier());
        }
        while (self.currentIs(.comma)) {
            self.next();
            if (self.currentIs(.pipe)) break;
            try list.append(self.allocator, try self.consumeIdentifier());
        }
        try self.expectCurrent(.pipe);
        self.next();
        return .{
            .token = start,
            .type = .{
                .function = .{
                    .name = name,
                    .name_token = name_token,
                    .parameters = try list.toOwnedSlice(self.allocator),
                    .body = try self.block(),
                    .is_extern = is_extern,
                },
            },
        };
    }

    fn boughStatement(self: *Parser) Error!Statement {
        const start = self.current_token;
        self.next();
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        var id_token: ?Token = null;
        const id: UUID.ID = if (self.currentIs(.at)) blk: {
            id_token = self.current_token;
            const result = UUID.fromString(self.file.source.?[self.current_token.start + 1 .. self.current_token.end]);
            self.next();
            break :blk result;
        } else UUID.new();
        const body = try self.block();
        return .{
            .token = start,
            .type = .{
                .bough = .{
                    .id = id,
                    .id_token = id_token,
                    .name = name,
                    .name_token = name_token,
                    .body = body,
                },
            },
        };
    }

    fn returnStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        self.next();
        if (self.currentIs(.void)) {
            return .{
                .token = start_token,
                .type = .return_void,
            };
        }
        const expr = try self.expression(.lowest);
        return .{
            .token = start_token,
            .type = .{
                .return_expression = expr,
            },
        };
    }

    fn identifierExpression(self: *Parser) Error!Expression {
        return .{
            .token = self.current_token,
            .type = .{
                .identifier = try self.getStringValue(),
            },
        };
    }

    fn expressionStatement(self: *Parser) Error!Statement {
        return .{
            .token = self.current_token,
            .type = .{
                .expression = try self.expression(.lowest),
            },
        };
    }

    fn expression(self: *Parser, prec: Precedence) Error!Expression {
        const start = self.current_token;
        var left: Expression = switch (self.current_token.token_type) {
            .identifier => try self.identifierExpression(),
            .number => blk: {
                const string_number = self.file.source.?[self.current_token.start..self.current_token.end];
                const value = try std.fmt.parseFloat(f32, string_number);
                break :blk .{
                    .token = start,
                    .type = .{
                        .number = value,
                    },
                };
            },
            .string => try self.stringExpression(),
            .string_start => try self.interpolatedStringExpression(),
            .bang, .minus => blk: {
                self.next();
                break :blk .{
                    .token = start,
                    .type = .{
                        .unary = .{
                            .operator = ast.UnaryOp.fromToken(start),
                            .value = try self.allocate(try self.expression(.prefix)),
                        },
                    },
                };
            },
            .true, .false => .{
                .token = start,
                .type = .{
                    .boolean = self.currentIs(.true),
                },
            },
            .@"if" => try self.ifExpression(),
            .left_paren => blk: {
                self.next();
                var exp = try self.expression(.lowest);
                try self.expectPeek(.right_paren);
                exp.is_parenthesized = true;
                break :blk exp;
            },
            .list => try self.listExpression(),
            .map => try self.mapExpression(),
            .set => try self.setExpression(),
            .new => try self.instanceExpression(),
            .nil => .{ .token = self.current_token, .type = .nil },
            else => return self.fail("Unexpected token in expression: '{s}'", self.current_token, .{self.tokenLexeme(self.current_token)}),
        };

        while (prec.val() < findPrecedence(self.peek_token.token_type).val()) {
            if (self.peekStartsExpression(&left)) return left;
            left = switch (self.peek_token.token_type) {
                .left_paren => try self.callExpression(left),
                .left_bracket, .dot => try self.indexExpression(left),
                .dot_dot => try self.range(left),
                .equal,
                .plus_equal,
                .minus_equal,
                .slash_equal,
                .star_equal,
                .percent_equal,
                => blk: {
                    if (left.type != .identifier and left.type != .indexer)
                        return self.fail("Cannot assign to '{s}'", left.token, .{self.tokenLexeme(left.token)});
                    self.next();
                    const start_token = self.current_token;
                    const op = ast.BinaryOp.fromToken(self.current_token);
                    self.next();
                    const allocated = try self.allocate(left);
                    break :blk .{
                        .token = start_token,
                        .type = .{
                            .binary = .{
                                .operator = op,
                                .left = allocated,
                                .right = try self.allocate(try self.expression(.lowest)),
                            },
                        },
                    };
                },
                .plus,
                .minus,
                .slash,
                .star,
                .percent,
                .equal_equal,
                .bang_equal,
                .less,
                .greater,
                .less_equal,
                .greater_equal,
                .@"and",
                .@"or",
                => blk: {
                    self.next();
                    const start_token = self.current_token;
                    const op = ast.BinaryOp.fromToken(self.current_token);
                    const inner_prec = findPrecedence(self.current_token.token_type);
                    self.next();
                    const allocated = try self.allocate(left);
                    break :blk .{
                        .token = start_token,
                        .type = .{
                            .binary = .{
                                .operator = op,
                                .left = allocated,
                                .right = try self.allocate(try self.expression(inner_prec)),
                            },
                        },
                    };
                },
                else => return left,
            };
        }
        return left;
    }

    // `(` and `-` can either continue an expression or begin the next one.
    fn peekStartsExpression(self: *Parser, left: *const Expression) bool {
        const is_new_line = self.group_depth == 0 and self.peek_token.line != self.current_token.line;
        return switch (self.peek_token.token_type) {
            .left_paren => is_new_line or !left.isCallable(),
            .minus => is_new_line and switch (self.file.source.?[self.peek_token.end]) {
                ' ', '\t', '\r', '\n' => false,
                else => true,
            },
            else => false,
        };
    }

    /// If no braces are used, parses a single statement into a list.
    fn block(self: *Parser) Error![]const Statement {
        var list = std.ArrayList(Statement).empty;
        const has_brace = self.currentIs(.left_brace);
        if (!has_brace) {
            try self.drainCommentsBeforeCurrent(&list);
            try list.append(self.allocator, try self.statement());
            return try list.toOwnedSlice(self.allocator);
        }
        self.next();
        while (!self.currentIsOneOf([2]TokenType{ .right_brace, .eof })) {
            try self.drainCommentsBeforeCurrent(&list);
            try list.append(self.allocator, try self.statement());
            self.next();
        }
        try self.drainCommentsBeforeCurrent(&list);
        if (has_brace and self.currentIs(.eof)) {
            return self.fail("Missing closing brace", self.current_token, .{});
        }
        return try list.toOwnedSlice(self.allocator);
    }

    // Peeking also collects comments past the current token. Those belong to
    // whatever encloses this block, so they stay pending.
    fn drainCommentsBeforeCurrent(self: *Parser, list: *std.ArrayList(Statement)) !void {
        try self.drainCommentsAfter(list, 0);
    }

    fn drainCommentsAfter(self: *Parser, list: *std.ArrayList(Statement), after: usize) !void {
        const pending = self.pending_comments.items;
        var start: usize = 0;
        while (start < pending.len and pending[start].token.start < after) start += 1;
        var end = start;
        while (end < pending.len and pending[end].token.start < self.current_token.start) end += 1;
        try list.appendSlice(self.allocator, pending[start..end]);
        self.pending_comments.replaceRangeAssumeCapacity(start, end - start, &.{});
    }

    fn instanceExpression(self: *Parser) Error!Expression {
        const start = self.current_token;
        self.next();
        const name_token = self.current_token;
        const name = try self.consumeIdentifier();
        try self.expectCurrent(.left_brace);
        const brace = self.current_token;
        self.next();
        const is_multiline = self.current_token.line != brace.line;

        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);
        var field_names = std.ArrayList([]const u8).empty;
        var field_name_tokens = std.ArrayList(Token).empty;
        var fields = std.ArrayList(Expression).empty;
        errdefer field_names.deinit(self.allocator);
        errdefer field_name_tokens.deinit(self.allocator);
        errdefer fields.deinit(self.allocator);
        while (!self.currentIs(.right_brace)) {
            try self.drainCommentsAfter(&comments, brace.start);
            const field_name_token = self.current_token;
            try field_names.append(self.allocator, try self.consumeIdentifier());
            try field_name_tokens.append(self.allocator, field_name_token);
            try self.expectCurrent(.equal);
            self.next();
            const field = try self.expression(.lowest);
            // if (field.type == .function) field.type.function.is_method = true;
            try fields.append(self.allocator, field);
            self.next();
            if (self.currentIs(.comma)) self.next();
        }
        try self.expectCurrent(.right_brace);
        try self.drainCommentsAfter(&comments, brace.start);
        if (field_names.items.len != fields.items.len) return self.fail("Missing field assignment value", self.current_token, .{});

        return .{
            .token = start,
            .is_multiline = is_multiline,
            .comments = try comments.toOwnedSlice(self.allocator),
            .type = .{
                .instance = .{
                    .name = name,
                    .name_token = name_token,
                    .field_names = try field_names.toOwnedSlice(self.allocator),
                    .field_name_tokens = try field_name_tokens.toOwnedSlice(self.allocator),
                    .fields = try fields.toOwnedSlice(self.allocator),
                },
            },
        };
    }

    fn parseStringExpression(self: *Parser) Error!Expression {
        return if (self.currentIs(.string_start))
            self.interpolatedStringExpression()
        else
            self.stringExpression();
    }

    fn stringExpression(self: *Parser) Error!Expression {
        const t = self.current_token;
        const text = self.file.source.?[t.start..t.end];
        const raw = try self.allocator.dupe(u8, text);
        errdefer self.allocator.free(raw);
        const value = try self.allocator.dupe(u8, text);
        return .{
            .token = t,
            .type = .{
                .string = .{
                    .raw = raw,
                    .value = value,
                    .expressions = &.{},
                },
            },
        };
    }

    fn interpolatedStringExpression(self: *Parser) Error!Expression {
        const start_token = self.current_token;
        var value = std.ArrayList(u8).empty;
        var exprs = std.ArrayList(Expression).empty;
        errdefer value.deinit(self.allocator);
        errdefer exprs.deinit(self.allocator);
        var expr_index: usize = 0;

        // Append text from string_start segment
        const start_text = self.file.source.?[start_token.start..start_token.end];
        try value.appendSlice(self.allocator, start_text);

        while (true) {
            // Build placeholder {0}, {1}, etc. in value
            try value.print(self.allocator, "{{{d}}}", .{expr_index});
            expr_index += 1;

            // Advance to first token of the interpolated expression
            self.next();

            // Parse expression using the normal parser
            try exprs.append(self.allocator, try self.expression(.lowest));

            // After expression, advance to string_fragment or string_end
            self.next();

            const segment_text = self.file.source.?[self.current_token.start..self.current_token.end];

            if (self.currentIs(.string_fragment)) {
                try value.appendSlice(self.allocator, segment_text);
                // continue loop for next interpolated expression
            } else if (self.currentIs(.string_end)) {
                try value.appendSlice(self.allocator, segment_text);
                break;
            } else {
                return self.fail("expected string continuation or end", self.current_token, .{});
            }
        }

        // raw is the original source text between quotes — slice directly
        const raw = try self.allocator.dupe(u8, self.file.source.?[start_token.start..self.current_token.end]);
        errdefer self.allocator.free(raw);

        const value_slice = try value.toOwnedSlice(self.allocator);
        errdefer self.allocator.free(value_slice);
        const exprs_slice = try exprs.toOwnedSlice(self.allocator);

        return .{
            .token = start_token,
            .type = .{
                .string = .{
                    .raw = raw,
                    .value = value_slice,
                    .expressions = exprs_slice,
                },
            },
        };
    }

    fn listExpression(self: *Parser) Error!Expression {
        const start_token = self.current_token;
        try self.expectPeek(.left_brace);
        const brace = self.current_token;
        var list = std.ArrayList(Expression).empty;
        errdefer list.deinit(self.allocator);
        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);
        self.next();
        const is_multiline = self.current_token.line != brace.line;
        while (!self.currentIs(.right_brace)) {
            if (self.currentIs(.eof))
                return self.fail("Unterminated list literal", start_token, .{});
            try self.drainCommentsAfter(&comments, brace.start);
            try list.append(self.allocator, try self.expression(.lowest));
            self.next();
            if (self.currentIs(.comma)) self.next() else try self.expectCurrent(.right_brace);
        }
        try self.drainCommentsAfter(&comments, brace.start);
        return .{
            .token = start_token,
            .is_multiline = is_multiline,
            .comments = try comments.toOwnedSlice(self.allocator),
            .type = .{ .list = try list.toOwnedSlice(self.allocator) },
        };
    }

    fn mapPairSetKey(self: *Parser) Error!Expression {
        const start_token = self.current_token;

        const key = try self.expression(.lowest);
        if (!self.peekIs(.colon)) return key;
        self.next();
        self.next();
        const value = try self.expression(.lowest);
        return .{
            .token = start_token,
            .type = .{
                .map_pair = .{
                    .key = try self.allocate(key),
                    .value = try self.allocate(value),
                },
            },
        };
    }

    fn mapExpression(self: *Parser) Error!Expression {
        const start_token = self.current_token;
        try self.expectPeek(.left_brace);
        const brace = self.current_token;
        var list = std.ArrayList(Expression).empty;
        errdefer list.deinit(self.allocator);
        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);
        self.next();
        const is_multiline = self.current_token.line != brace.line;
        while (!self.currentIs(.right_brace)) {
            if (self.currentIs(.eof))
                return self.fail("Unterminated map literal", start_token, .{});
            try self.drainCommentsAfter(&comments, brace.start);
            const item = try self.mapPairSetKey();
            if (item.type != .map_pair)
                return self.fail("Map entries must use 'key: value' syntax", item.token, .{});
            try list.append(self.allocator, item);
            self.next();
            if (self.currentIs(.comma)) self.next();
        }
        try self.drainCommentsAfter(&comments, brace.start);
        return .{
            .token = start_token,
            .is_multiline = is_multiline,
            .comments = try comments.toOwnedSlice(self.allocator),
            .type = .{ .map = try list.toOwnedSlice(self.allocator) },
        };
    }

    fn setExpression(self: *Parser) Error!Expression {
        const start_token = self.current_token;
        try self.expectPeek(.left_brace);
        const brace = self.current_token;
        var list = std.ArrayList(Expression).empty;
        errdefer list.deinit(self.allocator);
        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);
        self.next();
        const is_multiline = self.current_token.line != brace.line;
        while (!self.currentIs(.right_brace)) {
            if (self.currentIs(.eof))
                return self.fail("Unterminated set literal", start_token, .{});
            try self.drainCommentsAfter(&comments, brace.start);
            const item = try self.mapPairSetKey();
            if (item.type == .map_pair)
                return self.fail("Set items cannot use 'key: value' syntax", item.token, .{});
            try list.append(self.allocator, item);
            self.next();
            if (self.currentIs(.comma)) self.next();
        }
        try self.drainCommentsAfter(&comments, brace.start);
        return .{
            .token = start_token,
            .is_multiline = is_multiline,
            .comments = try comments.toOwnedSlice(self.allocator),
            .type = .{ .set = try list.toOwnedSlice(self.allocator) },
        };
    }

    fn ifExpression(self: *Parser) Error!Expression {
        const start = self.current_token;
        self.next(); // skip if
        const condition = try self.allocate(try self.expression(.lowest));
        self.next();

        const true_value = try self.allocate(try self.expression(.lowest));
        try self.expectPeek(.@"else");
        self.next();
        const false_value = try self.allocate(try self.expression(.lowest));
        return .{
            .token = start,
            .type = .{
                .@"if" = .{
                    .condition = condition,
                    .then_value = true_value,
                    .else_value = false_value,
                },
            },
        };
    }

    fn ifStatement(self: *Parser) Error!Statement {
        const start = self.current_token;
        self.next(); // skip if
        const condition = try self.allocate(try self.expression(.lowest));
        self.next();

        var true_body = try self.block();
        if (!self.peekIs(.@"else")) return .{
            .token = self.current_token,
            .type = .{
                .@"if" = .{
                    .condition = condition,
                    .then_branch = true_body,
                    .else_branch = null,
                },
            },
        };
        const pending = self.pending_comments.items;
        if (pending.len > 0 and pending[0].token.line == self.current_token.line) {
            true_body = try std.mem.concat(self.allocator, Statement, &.{ true_body, pending[0..1] });
            _ = self.pending_comments.orderedRemove(0);
        }
        self.next();
        self.next();
        // A comment ahead of `else if` stays pending for that branch's body;
        // block() would put it beside the `if` and break the chain.
        const false_body = if (self.currentIs(.@"if"))
            try self.allocator.dupe(Statement, &.{try self.statement()})
        else
            try self.block();
        return .{
            .token = start,
            .type = .{
                .@"if" = .{
                    .condition = condition,
                    .then_branch = true_body,
                    .else_branch = false_body,
                },
            },
        };
    }

    fn divertStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        var list = std.ArrayList([]const u8).empty;
        errdefer list.deinit(self.allocator);
        var token_list = std.ArrayList(Token).empty;
        errdefer token_list.deinit(self.allocator);
        var is_backup: bool = false;
        if (self.peekIs(.caret)) {
            is_backup = true;
            self.next();
        }

        try self.expectPeek(.identifier);

        try token_list.append(self.allocator, self.current_token);
        try list.append(self.allocator, try self.getStringValue());

        while (self.peekIs(.dot)) {
            self.next();
            self.next();
            try token_list.append(self.allocator, self.current_token);
            try list.append(self.allocator, try self.getStringValue());
        }

        const end_token = self.current_token;

        return .{
            .token = start_token,
            .type = .{
                .divert = .{
                    .path = try list.toOwnedSlice(self.allocator),
                    .path_tokens = try token_list.toOwnedSlice(self.allocator),
                    .end_token = end_token,
                    .is_backup = is_backup,
                },
            },
        };
    }

    fn forkStatement(self: *Parser) Error!Statement {
        const start = self.current_token;
        var end_token = start;
        self.next();

        var name: ?[]const u8 = null;
        var is_backup: bool = false;
        var is_cycle: bool = false;
        if (self.currentIs(.caret)) {
            end_token = self.current_token;
            is_backup = true;
            self.next();
            if (self.currentIs(.less)) return self.fail("'fork^<' is not a valid form. Use 'fork^' or 'fork<' but not both.", self.current_token, .{});
        } else if (self.currentIs(.less)) {
            end_token = self.current_token;
            is_cycle = true;
            self.next();
            if (self.currentIs(.caret)) return self.fail("'fork<^' is not a valid form. Use 'fork^' or 'fork<' but not both.", self.current_token, .{});
        }
        if (self.currentIs(.identifier)) {
            end_token = self.current_token;
            name = try self.consumeIdentifier();
        }
        var id_token: ?Token = null;
        const id: UUID.ID = if (self.currentIs(.at)) blk: {
            id_token = self.current_token;
            end_token = self.current_token;
            const result = UUID.fromString(self.file.source.?[self.current_token.start + 1 .. self.current_token.end]);
            self.next();
            break :blk result;
        } else UUID.new();

        return .{
            .token = start,
            .type = .{
                .fork = .{
                    .id = id,
                    .id_token = id_token,
                    .name = name,
                    .end_token = end_token,
                    .body = try self.block(),
                    .is_backup = is_backup,
                    .is_cycle = is_cycle,
                },
            },
        };
    }

    fn choiceStatement(self: *Parser) Error!Statement {
        const start = self.current_token;
        const is_unique = self.peekIs(.star);
        if (is_unique) self.next();

        var name: ?[]const u8 = null;
        if (self.peekIs(.identifier)) {
            self.next();
            name = try self.getStringValue();
        }
        self.next();
        const text = try self.parseStringExpression();
        const tags = try self.getTagsList();

        var id_token: ?Token = null;
        const id: UUID.ID = if (self.peekIs(.at)) blk: {
            self.next();
            id_token = self.current_token;
            break :blk UUID.fromString(self.file.source.?[self.current_token.start + 1 .. self.current_token.end]);
        } else UUID.new();
        const has_body = switch (self.peek_token.token_type) {
            .tilde, .right_brace, .@"else", .comma, .eof => false,
            else => true,
        };
        if (has_body) {
            self.next();
        } else {
            // Recorded without failing, so the choices after it still parse.
            self.had_error = true;
            try self.file.module.errors.addSpan(
                self.file.path,
                "Choice is missing a body. Use '{{}}' for an empty one",
                start,
                self.current_token,
                .err,
                .{},
            );
        }
        return .{
            .token = start,
            .type = .{
                .choice = .{
                    .id = id,
                    .id_token = id_token,
                    .name = name,
                    .content = text,
                    .is_unique = is_unique,
                    .body = if (has_body) try self.block() else &.{},
                    .tags = tags,
                },
            },
        };
    }

    fn getTagsList(self: *Parser) Error![]const ast.Tag {
        var tags = std.ArrayList(ast.Tag).empty;
        while (self.peekIs(.hash)) {
            self.next();
            const tag_token = self.current_token;
            const tag = try self.getStringValue();
            try tags.append(self.allocator, .{ .name = tag, .token = tag_token });
        }
        return tags.toOwnedSlice(self.allocator);
    }

    fn dialogueStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        self.next();
        var speaker: ?[]const u8 = null;
        if (self.currentIs(.string)) return self.failSpan("Strings are not permitted as Speakers", start_token, self.current_token, .{});
        if (!self.currentIs(.colon)) {
            speaker = try self.consumeIdentifier();
        }
        try self.expectCurrent(.colon);
        self.next();
        const text = try self.parseStringExpression();
        const tags = try self.getTagsList();

        var id_token: ?Token = null;
        const id: UUID.ID = if (self.peekIs(.at)) blk: {
            self.next();
            id_token = self.current_token;
            break :blk UUID.fromString(self.file.source.?[self.current_token.start + 1 .. self.current_token.end]);
        } else UUID.new();

        return .{
            .token = start_token,
            .type = .{
                .dialogue = .{
                    .id = id,
                    .id_token = id_token,
                    .speaker = speaker,
                    .content = try self.allocate(text),
                    .tags = tags,
                },
            },
        };
    }

    fn arguments(self: *Parser) Error![]Expression {
        var list = std.ArrayList(Expression).empty;
        errdefer list.deinit(self.allocator);

        // no arguments
        if (self.peekIs(.right_paren)) {
            self.next();
            return list.toOwnedSlice(self.allocator);
        }

        self.next();
        try list.append(self.allocator, try self.expression(.lowest));

        while (self.peekIs(.comma)) {
            self.next();
            if (self.peekIs(.right_paren)) break;
            self.next();
            try list.append(self.allocator, try self.expression(.lowest));
        }
        try self.expectPeek(.right_paren);
        return list.toOwnedSlice(self.allocator);
    }

    fn callExpression(self: *Parser, func: Expression) Error!Expression {
        const start_token = self.current_token;
        self.next();
        return .{
            .token = start_token,
            .type = .{
                .call = .{
                    .target = try self.allocate(func),
                    .arguments = try self.arguments(),
                },
            },
        };
    }

    fn indexExpression(self: *Parser, target: Expression) Error!Expression {
        self.next();
        const start_token = self.current_token;
        self.next();
        const index = if (start_token.token_type == .dot) blk: {
            if (!self.currentIs(.identifier))
                return self.failSpan("Expected identifier after index '.', found '{s}'", start_token, self.current_token, .{self.tokenLexeme(self.current_token)});
            break :blk try self.identifierExpression();
        } else if (start_token.token_type == .left_bracket) blk: {
            break :blk try self.expression(.lowest);
        } else std.debug.panic(
            "Internal compiler error: indexerTail expected dot or left_bracket, got {s} at line {d} — please report this",
            .{ @tagName(start_token.token_type), start_token.line },
        );

        if (start_token.token_type == .left_bracket) {
            try self.expectPeek(.right_bracket);
        }

        return .{
            .token = start_token,
            .type = .{
                .indexer = .{
                    .target = try self.allocate(target),
                    .index = try self.allocate(index),
                },
            },
        };
    }

    fn whileStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        self.next();
        const condition = try self.expression(.lowest);
        try self.expectPeek(.left_brace);
        return .{
            .token = start_token,
            .type = .{
                .@"while" = .{
                    .condition = condition,
                    .body = try self.block(),
                },
            },
        };
    }

    fn forStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        self.next();
        const iterator = try self.expression(.lowest);
        switch (iterator.type) {
            .range, .identifier, .indexer, .call, .list, .set, .map, .@"if" => {},
            else => return self.fail("Expected list, set, map, or range in for loop, found '{s}'", iterator.token, .{Token.toDisplay(iterator.token.token_type)}),
        }

        try self.expectPeek(.pipe);
        self.next();
        const capture_token = self.current_token;
        const capture = try self.consumeIdentifier();
        try self.expectPeek(.left_brace);
        const body = try self.block();
        return .{
            .token = start_token,
            .type = .{
                .@"for" = .{
                    .index = ast.Expression.for_index,
                    .capture = capture,
                    .capture_token = capture_token,
                    .iterator = iterator,
                    .body = body,
                },
            },
        };
    }

    fn range(self: *Parser, left: Expression) Error!Expression {
        self.next();
        self.next();
        return .{
            .token = self.current_token,
            .type = .{
                .range = .{
                    .left = try self.allocate(left),
                    .right = try self.allocate(try self.expression(.lowest)),
                },
            },
        };
    }

    fn switchStatement(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        self.next();
        const capture = try self.expression(.lowest);

        try self.expectPeek(.left_brace);
        var prongs = std.ArrayList(Statement).empty;
        errdefer prongs.deinit(self.allocator);
        var comments = std.ArrayList(Statement).empty;
        errdefer comments.deinit(self.allocator);

        self.next();
        try self.drainCommentsBeforeCurrent(&comments);
        try prongs.append(self.allocator, try self.switchProng());

        while (self.peekIs(.comma)) {
            self.next();
            if (self.peekIs(.right_brace)) break;
            self.next();
            try self.drainCommentsBeforeCurrent(&comments);
            try prongs.append(self.allocator, try self.switchProng());
        }

        try self.expectPeek(.right_brace);
        try self.drainCommentsBeforeCurrent(&comments);

        return .{
            .token = start_token,
            .type = .{
                .@"switch" = .{
                    .capture = capture,
                    .prongs = try prongs.toOwnedSlice(self.allocator),
                    .comments = try comments.toOwnedSlice(self.allocator),
                },
            },
        };
    }

    fn switchProng(self: *Parser) Error!Statement {
        const start_token = self.current_token;
        var values = std.ArrayList(Expression).empty;
        errdefer values.deinit(self.allocator);
        const is_else = start_token.token_type == .@"else";
        if (!is_else) {
            try values.append(self.allocator, try self.expression(.lowest));
            while (self.peekIs(.comma)) {
                self.next();
                self.next();
                try values.append(self.allocator, try self.expression(.lowest));
            }
        }

        try self.expectPeek(.colon);
        self.next();
        return .{
            .token = start_token,
            .type = .{
                .switch_prong = .{
                    .values = if (is_else) null else try values.toOwnedSlice(self.allocator),
                    .body = try self.block(),
                },
            },
        };
    }

    fn breakStatement(self: *Parser) Error!Statement {
        return .{
            .token = self.current_token,
            .type = .@"break",
        };
    }

    fn continueStatement(self: *Parser) Error!Statement {
        return .{
            .token = self.current_token,
            .type = .@"continue",
        };
    }

    fn expectCurrent(self: *Parser, comptime token_type: TokenType) !void {
        if (self.currentIs(token_type)) return;
        return self.fail(
            "Expected current token to be '" ++ Token.toString(token_type) ++ "', found '{s}'",
            self.current_token,
            .{Token.toDisplay(self.current_token.token_type)},
        );
    }

    fn expectPeek(self: *Parser, comptime token_type: TokenType) !void {
        if (self.peekIs(token_type)) {
            self.next();
            return;
        }

        return self.fail(
            "Expected next token to be '" ++ Token.toString(token_type) ++ "', found '{s}'",
            self.peek_token,
            .{Token.toDisplay(self.peek_token.token_type)},
        );
    }

    fn peekIs(self: Parser, token_type: TokenType) bool {
        return self.peek_token.token_type == token_type;
    }

    fn peekIsOneOf(self: *Parser, token_types: anytype) bool {
        inline for (token_types) |token_type| {
            if (self.peekIs(token_type)) return true;
        }
        return false;
    }

    pub fn currentIs(self: Parser, token_type: TokenType) bool {
        return self.current_token.token_type == token_type;
    }

    fn currentIsOneOf(self: Parser, token_types: anytype) bool {
        inline for (token_types) |token_type| {
            if (self.currentIs(token_type)) return true;
        }
        return false;
    }
};
