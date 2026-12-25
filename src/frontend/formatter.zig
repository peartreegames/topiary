const std = @import("std");
const ast = @import("ast.zig");
const Tree = ast.Tree;
const Statement = ast.Statement;
const Expression = ast.Expression;
const BinaryOp = ast.BinaryOp;
const UnaryOp = ast.UnaryOp;
const tok = @import("token.zig");
const Token = tok.Token;
const TokenType = tok.TokenType;
const UUID = @import("../utils/index.zig").UUID;

pub const Formatter = struct {
    buf: std.ArrayList(u8),
    source: []const u8,
    indent: usize,
    indent_width: usize,
    allocator: std.mem.Allocator,
    suppress_indent: bool,
    stamp: bool,

    pub fn format(source: []const u8, tree: Tree, allocator: std.mem.Allocator, indent_width: usize, stamp: bool) ![]const u8 {
        var self = Formatter{
            .buf = .empty,
            .source = source,
            .indent = 0,
            .indent_width = indent_width,
            .allocator = allocator,
            .suppress_indent = false,
            .stamp = stamp,
        };

        for (tree.root, 0..) |*stmt, i| {
            if (i > 0) {
                const prev = &tree.root[i - 1];
                try self.writeSeparator(prev, stmt);
                if (self.needsBlankLine(prev, stmt)) try self.write("\n");
            }
            try self.writeStatement(stmt);
        }
        if (tree.root.len > 0) try self.write("\n");

        return self.buf.toOwnedSlice(self.allocator);
    }

    fn writeIdToken(self: *Formatter, id_token: ?Token, id: UUID.ID) !void {
        if (id_token) |idt| {
            if (idt.start < self.source.len and !UUID.isEmpty(id)) {
                const end = @min(idt.end, self.source.len);
                try self.write(" ");
                try self.write(self.source[idt.start..end]);
                return;
            }
        }
        if (self.stamp) {
            const new_id = UUID.new();
            try self.write(" @");
            try self.write(&new_id);
        }
    }

    fn isTopLevelDecl(stmt: *const Statement) bool {
        return switch (stmt.type) {
            .bough, .function, .class, .@"enum" => true,
            else => false,
        };
    }

    fn needsBlankLine(self: *Formatter, prev: *const Statement, stmt: *const Statement) bool {
        if (self.suppress_indent) return false;
        if (prev.type == .comment and isTopLevelDecl(stmt)) {
            const gap = self.source[prev.token.end..stmt.token.start];
            return std.mem.countScalar(u8, gap, '\n') > 1 or self.charBeforeOnLine(prev.token.start) != null;
        }
        return isTopLevelDecl(stmt) or isTopLevelDecl(prev);
    }

    fn writeSeparator(self: *Formatter, prev: *const Statement, stmt: *const Statement) Error!void {
        if (stmt.type == .comment and prev.type != .comment) {
            // Matching the last written char rules out comments the parser
            // moved out of a multi-line expression.
            if (self.charBeforeOnLine(stmt.token.start)) |char| {
                if (char == self.buf.getLast()) {
                    try self.write(" ");
                    self.suppress_indent = true;
                    return;
                }
            }
        }
        try self.write("\n");
    }

    fn writeTrailingComment(self: *Formatter, comments: []const Statement, before: usize, is_first_member: bool) Error![]const Statement {
        if (is_first_member or comments.len == 0) return comments;
        const start = comments[0].token.start;
        if (start >= before or self.charBeforeOnLine(start) == null) return comments;
        try self.write(" ");
        self.suppress_indent = true;
        try self.writeStatement(&comments[0]);
        return comments[1..];
    }

    fn writeCommentsBefore(self: *Formatter, comments: []const Statement, before: usize) Error![]const Statement {
        for (comments, 0..) |*comment, i| {
            if (comment.token.start >= before) return comments[i..];
            try self.write("\n");
            try self.writeStatement(comment);
        }
        return &.{};
    }

    fn writeMembersEnd(self: *Formatter, comments: []const Statement, is_empty: bool) Error!void {
        const end = self.source.len;
        _ = try self.writeCommentsBefore(try self.writeTrailingComment(comments, end, is_empty), end);
        self.indent -= 1;
        try self.write("\n");
        try self.writeIndent();
        try self.write("}");
    }

    fn charBeforeOnLine(self: *Formatter, start: usize) ?u8 {
        const line_start = if (std.mem.lastIndexOfScalar(u8, self.source[0..start], '\n')) |i| i + 1 else 0;
        const before = std.mem.trimEnd(u8, self.source[line_start..start], " \t");
        return if (before.len > 0) before[before.len - 1] else null;
    }

    const Error = std.mem.Allocator.Error;

    fn writeStatement(self: *Formatter, stmt: *const Statement) Error!void {
        switch (stmt.type) {
            .include => |inc| {
                try self.writeIndent();
                try self.write("include \"");
                try self.write(inc.path);
                try self.write("\"");
            },
            .variable => |v| {
                try self.writeIndent();
                try self.write(if (v.is_mutable) "var " else "const ");
                try self.write(v.name);
                try self.write(" = ");
                try self.writeExpression(&v.initializer);
            },
            .function => |f| {
                try self.writeIndent();
                if (f.is_extern) try self.write("extern ");
                try self.write("fn ");
                try self.write(f.name);
                try self.write(" |");
                for (f.parameters, 0..) |p, i| {
                    if (i > 0) try self.write(", ");
                    try self.write(p);
                }
                try self.write("|");
                try self.writeBody(f.body);
            },
            .class => |c| {
                try self.writeIndent();
                try self.write("class ");
                try self.write(c.name);
                try self.write(" {");
                self.indent += 1;
                var comments = c.comments;
                var field: usize = 0;
                var method: usize = 0;
                var after_method = false;
                while (field < c.fields.len or method < c.methods.len) {
                    const is_first = field + method == 0;
                    const is_method = field == c.fields.len or
                        (method < c.methods.len and c.methods[method].token.start < c.field_name_tokens[field].start);
                    const start = if (is_method) c.methods[method].token.start else c.field_name_tokens[field].start;
                    comments = try self.writeTrailingComment(comments, start, is_first);
                    if (!is_first and (is_method or after_method)) try self.write("\n");
                    comments = try self.writeCommentsBefore(comments, start);
                    try self.write("\n");
                    if (is_method) {
                        try self.writeStatement(&c.methods[method]);
                        method += 1;
                    } else {
                        try self.writeIndent();
                        try self.write(c.field_names[field]);
                        try self.write(" = ");
                        try self.writeExpression(&c.fields[field]);
                        try self.write(",");
                        field += 1;
                    }
                    after_method = is_method;
                }
                try self.writeMembersEnd(comments, field + method == 0);
            },
            .@"enum" => |e| {
                try self.writeIndent();
                try self.write(if (e.is_seq) "enumseq " else "enum ");
                try self.write(e.name);
                try self.write(" {");
                self.indent += 1;
                var comments = e.comments;
                for (e.values, e.value_tokens, 0..) |v, token, i| {
                    comments = try self.writeTrailingComment(comments, token.start, i == 0);
                    comments = try self.writeCommentsBefore(comments, token.start);
                    try self.write("\n");
                    try self.writeIndent();
                    try self.write(v);
                    if (i < e.values.len - 1) try self.write(",");
                }
                try self.writeMembersEnd(comments, e.values.len == 0);
            },
            .bough => |b| {
                try self.writeIndent();
                try self.write("=== ");
                try self.write(b.name);
                try self.writeIdToken(b.id_token, b.id);
                try self.write(" {\n");
                self.indent += 1;
                try self.writeStatements(b.body);
                self.indent -= 1;
                try self.writeIndent();
                try self.write("}");
            },
            .fork => |f| {
                try self.writeIndent();
                try self.write("fork");
                if (f.is_backup) try self.write("^");
                if (f.is_cycle) try self.write("<");
                if (f.name) |name| {
                    try self.write(" ");
                    try self.write(name);
                }
                try self.writeIdToken(f.id_token, f.id);
                try self.write(" {\n");
                self.indent += 1;
                try self.writeStatements(f.body);
                self.indent -= 1;
                try self.writeIndent();
                try self.write("}");
            },
            .choice => |c| {
                try self.writeIndent();
                if (c.is_unique) {
                    try self.write("~* ");
                } else {
                    try self.write("~ ");
                }
                if (c.name) |name| {
                    try self.write(name);
                    try self.write(" ");
                }
                try self.writeExpression(&c.content);
                for (c.tags) |tag| {
                    try self.write(" #");
                    try self.write(tag.name);
                }
                try self.writeIdToken(c.id_token, c.id);
                if (c.body.len == 0) {
                    try self.write(" {}");
                } else {
                    if (isSingleLineBody(c.body) and !self.sourceHasBraces(c.body)) {
                        try self.write(" ");
                        self.suppress_indent = true;
                        try self.writeStatement(&c.body[0]);
                    } else {
                        try self.write(" {\n");
                        self.indent += 1;
                        try self.writeStatements(c.body);
                        self.indent -= 1;
                        try self.writeIndent();
                        try self.write("}");
                    }
                }
            },
            .dialogue => |d| {
                try self.writeIndent();
                try self.write(":");
                if (d.speaker) |speaker| {
                    try self.write(speaker);
                }
                try self.write(": ");
                try self.writeExpression(d.content);
                for (d.tags) |tag| {
                    try self.write(" #");
                    try self.write(tag.name);
                }
                try self.writeIdToken(d.id_token, d.id);
            },
            .divert => |d| {
                try self.writeIndent();
                try self.writeDivert(d);
            },
            .@"if" => |i| {
                try self.writeIndent();
                try self.writeIf(i.condition, i.then_branch, i.else_branch);
            },
            .@"while" => |w| {
                try self.writeIndent();
                try self.write("while ");
                try self.writeExpression(&w.condition);
                try self.writeBodyBraces(w.body);
            },
            .@"for" => |f| {
                try self.writeIndent();
                try self.write("for ");
                try self.writeExpression(&f.iterator);
                try self.write(" |");
                try self.write(f.capture);
                try self.write("|");
                try self.writeBodyBraces(f.body);
            },
            .@"switch" => |s| {
                try self.writeIndent();
                try self.write("switch ");
                try self.writeExpression(&s.capture);
                try self.write(" {");
                self.indent += 1;
                var comments = s.comments;
                for (s.prongs, 0..) |*prong, i| {
                    comments = try self.writeTrailingComment(comments, prong.token.start, i == 0);
                    comments = try self.writeCommentsBefore(comments, prong.token.start);
                    try self.write("\n");
                    try self.writeStatement(prong);
                    if (i < s.prongs.len - 1) try self.write(",");
                }
                try self.writeMembersEnd(comments, s.prongs.len == 0);
            },
            .switch_prong => |p| {
                try self.writeIndent();
                if (p.values) |vals| {
                    for (vals, 0..) |*v, i| {
                        if (i > 0) try self.write(", ");
                        try self.writeExpression(v);
                    }
                } else {
                    try self.write("else");
                }
                try self.write(":");
                if (p.body.len == 1 and p.body[0].type != .comment) {
                    try self.write(" ");
                    self.suppress_indent = true;
                    try self.writeStatement(&p.body[0]);
                } else {
                    try self.writeBodyBraces(p.body);
                }
            },
            .return_expression => |*e| {
                try self.writeIndent();
                try self.write("return ");
                try self.writeExpression(e);
            },
            .return_void => {
                try self.writeIndent();
                try self.write("return void");
            },
            .fin => {
                try self.writeIndent();
                try self.write("fin");
            },
            .@"break" => {
                try self.writeIndent();
                try self.write("break");
            },
            .@"continue" => {
                try self.writeIndent();
                try self.write("continue");
            },
            .block => |b| {
                try self.writeIndent();
                try self.write("{\n");
                self.indent += 1;
                try self.writeStatements(b);
                self.indent -= 1;
                try self.writeIndent();
                try self.write("}");
            },
            .comment => |c| {
                try self.writeIndent();
                try self.write(c);
            },
            .expression => |*e| {
                try self.writeIndent();
                try self.writeExpression(e);
            },
        }
    }

    fn writeIf(self: *Formatter, condition: *Expression, then_branch: []const Statement, else_branch: ?[]const Statement) Error!void {
        try self.write("if ");
        try self.writeExpression(condition);
        const inline_then = isSingleLineBody(then_branch) and !self.sourceHasBraces(then_branch) and
            !(then_branch[0].type == .expression and continuesExpression(condition, &then_branch[0].type.expression));
        try self.writeBodyOpts(then_branch, inline_then);
        if (else_branch) |eb| {
            if (inline_then) {
                try self.write("\n");
                try self.writeIndent();
            } else {
                try self.write(" ");
            }
            if (eb.len == 1 and eb[0].type == .@"if") {
                const inner = eb[0].type.@"if";
                try self.write("else ");
                try self.writeIf(inner.condition, inner.then_branch, inner.else_branch);
            } else {
                try self.write("else");
                try self.writeBody(eb);
            }
        }
    }

    // True when `next` written after `prev` on one line would parse as part of it.
    fn continuesExpression(prev: *const Expression, next: *const Expression) bool {
        const first = next.leftmost();
        if (first.is_parenthesized or next.is_parenthesized) {
            var last = prev;
            while (!last.is_parenthesized) last = switch (last.type) {
                .binary => |b| b.right,
                .unary => |u| u.value,
                .range => |r| r.right,
                .@"if" => |i| i.else_value,
                else => break,
            };
            return last.isCallable();
        }
        return first.type == .unary and first.type.unary.operator == .negate;
    }

    fn writeParenthesized(self: *Formatter, expr: *const Expression) Error!void {
        var copy = expr.*;
        copy.is_parenthesized = true;
        try self.writeExpression(&copy);
    }

    fn writeItems(self: *Formatter, expr: *const Expression, items: []const Expression) Error!void {
        const is_instance = expr.type == .instance;
        if (expr.comments.len == 0 and (!expr.is_multiline or items.len == 0)) {
            if (is_instance and items.len > 0) try self.write(" ");
            for (items, 0..) |*item, i| {
                if (i > 0) try self.write(", ");
                try self.writeItem(expr, item, i);
            }
            if (is_instance and items.len > 0) try self.write(" ");
            try self.write("}");
            return;
        }
        self.indent += 1;
        var comments = expr.comments;
        for (items, 0..) |*item, i| {
            const start = if (is_instance) expr.type.instance.field_name_tokens[i].start else item.leftmost().token.start;
            comments = try self.writeTrailingComment(comments, start, i == 0);
            comments = try self.writeCommentsBefore(comments, start);
            try self.write("\n");
            try self.writeIndent();
            try self.writeItem(expr, item, i);
            if (i < items.len - 1) try self.write(",");
        }
        try self.writeMembersEnd(comments, items.len == 0);
    }

    fn writeItem(self: *Formatter, expr: *const Expression, item: *const Expression, index: usize) Error!void {
        if (expr.type == .instance) {
            try self.write(expr.type.instance.field_names[index]);
            try self.write(" = ");
        }
        try self.writeExpression(item);
    }

    fn writeBody(self: *Formatter, body: []const Statement) Error!void {
        try self.writeBodyOpts(body, true);
    }

    fn writeBodyBraces(self: *Formatter, body: []const Statement) Error!void {
        try self.writeBodyOpts(body, false);
    }

    fn writeBodyOpts(self: *Formatter, body: []const Statement, allow_inline: bool) Error!void {
        if (allow_inline and isSingleLineBody(body) and !self.sourceHasBraces(body)) {
            try self.write(" ");
            self.suppress_indent = true;
            try self.writeStatement(&body[0]);
        } else {
            try self.write(" {\n");
            self.indent += 1;
            try self.writeStatements(body);
            self.indent -= 1;
            try self.writeIndent();
            try self.write("}");
        }
    }

    fn isSingleLineBody(body: []const Statement) bool {
        return body.len == 1 and switch (body[0].type) {
            .dialogue, .divert, .fin, .@"break", .@"continue", .return_expression, .return_void, .expression => true,
            else => false,
        };
    }

    /// Check if the original source used braces for this body
    fn sourceHasBraces(self: *Formatter, body: []const Statement) bool {
        if (body.len == 0) return true;
        var pos = body[0].token.start;
        while (pos > 0) {
            pos -= 1;
            switch (self.source[pos]) {
                ' ', '\t', '\n', '\r' => continue,
                '{' => return true,
                else => return false,
            }
        }
        return false;
    }

    fn writeDivert(self: *Formatter, d: anytype) Error!void {
        try self.write("=>");
        if (d.is_backup) try self.write("^");
        try self.write(" ");
        for (d.path, 0..) |p, i| {
            if (i > 0) try self.write(".");
            try self.write(p);
        }
    }

    fn writeStatements(self: *Formatter, stmts: []const Statement) Error!void {
        for (stmts, 0..) |*stmt, i| {
            if (i > 0) try self.writeSeparator(&stmts[i - 1], stmt);
            try self.writeStatement(stmt);
        }
        if (stmts.len > 0) try self.write("\n");
    }

    fn writeExpression(self: *Formatter, expr: *const Expression) Error!void {
        if (expr.is_parenthesized) try self.write("(");
        switch (expr.type) {
            .binary => |b| {
                try self.writeExpression(b.left);
                try self.write(" ");
                try self.write(b.operator.toString());
                try self.write(" ");
                try self.writeExpression(b.right);
            },
            .unary => |u| {
                try self.write(u.operator.toString());
                try self.writeExpression(u.value);
            },
            .call => |c| {
                try self.writeExpression(c.target);
                try self.write("(");
                for (c.arguments, 0..) |*arg, i| {
                    if (i > 0) try self.write(", ");
                    try self.writeExpression(arg);
                }
                try self.write(")");
            },
            .indexer => |ix| {
                try self.writeExpression(ix.target);
                if (expr.token.token_type == .dot) {
                    try self.write(".");
                    try self.writeExpression(ix.index);
                } else {
                    try self.write("[");
                    try self.writeExpression(ix.index);
                    try self.write("]");
                }
            },
            .identifier => |id| {
                try self.write(id);
            },
            .number => {
                try self.write(self.source[expr.token.start..expr.token.end]);
            },
            .boolean => |b| {
                try self.write(if (b) "true" else "false");
            },
            .nil => {
                try self.write("nil");
            },
            .string => |s| {
                try self.write("\"");
                try self.write(s.raw);
                try self.write("\"");
            },
            .list => |l| {
                try self.write("List{");
                try self.writeItems(expr, l);
            },
            .set => |s| {
                try self.write("Set{");
                try self.writeItems(expr, s);
            },
            .map => |m| {
                try self.write("Map{");
                try self.writeItems(expr, m);
            },
            .map_pair => |p| {
                try self.writeExpression(p.key);
                try self.write(": ");
                try self.writeExpression(p.value);
            },
            .instance => |inst| {
                try self.write("new ");
                try self.write(inst.name);
                try self.write("{");
                try self.writeItems(expr, inst.fields);
            },
            .range => |r| {
                try self.writeExpression(r.left);
                try self.write("..");
                try self.writeExpression(r.right);
            },
            .@"if" => |i| {
                try self.write("if ");
                if (continuesExpression(i.condition, i.then_value)) {
                    try self.writeParenthesized(i.condition);
                    try self.write(" ");
                    try self.writeParenthesized(i.then_value);
                } else {
                    try self.writeExpression(i.condition);
                    try self.write(" ");
                    try self.writeExpression(i.then_value);
                }
                try self.write(" else ");
                try self.writeExpression(i.else_value);
            },
            .@"extern" => {
                try self.write("extern");
            },
        }
        if (expr.is_parenthesized) try self.write(")");
    }

    fn writeIndent(self: *Formatter) Error!void {
        if (self.suppress_indent) {
            self.suppress_indent = false;
            return;
        }
        const total = self.indent * self.indent_width;
        var i: usize = 0;
        while (i < total) : (i += 1) {
            try self.write(" ");
        }
    }

    fn write(self: *Formatter, bytes: []const u8) Error!void {
        try self.buf.appendSlice(self.allocator, bytes);
    }
};
