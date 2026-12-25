const std = @import("std");
const topi = @import("topi");
const Formatter = topi.frontend.Formatter;
const Module = topi.module.Module;
const File = topi.module.File;
const Tree = topi.frontend.Tree;
const UUID = topi.utils.UUID;

const testing = std.testing;
const allocator = testing.allocator;

fn formatSource(source: []const u8) ![]const u8 {
    return formatSourceWithIndent(source, 4);
}

fn formatSourceWithIndent(source: []const u8, indent_width: usize) ![]const u8 {
    const mod = try Module.initEmpty(allocator, std.testing.io);
    defer mod.deinit();
    const file = try mod.arena.allocator().create(File);
    file.* = .{
        .module = mod,
        .path = "_test_",
        .name = "",
        .dir_name = ".",
        .source = source,
    };
    mod.entry = file;
    try file.buildTree();
    const tree = file.tree orelse return error.NoTree;
    return Formatter.format(source, tree, allocator, indent_width, false);
}

fn formatSourceWithStamp(source: []const u8) ![]const u8 {
    const mod = try Module.initEmpty(allocator, std.testing.io);
    defer mod.deinit();
    const file = try mod.arena.allocator().create(File);
    file.* = .{
        .module = mod,
        .path = "_test_",
        .name = "",
        .dir_name = ".",
        .source = source,
    };
    mod.entry = file;
    try file.buildTree();
    const tree = file.tree orelse return error.NoTree;
    return Formatter.format(source, tree, allocator, 4, true);
}

test "format: simple variable declaration" {
    const result = try formatSource("var   x  =  5");
    defer allocator.free(result);
    try testing.expectEqualStrings("var x = 5\n", result);
}

test "format: const declaration" {
    const result = try formatSource("const name = \"hello\"");
    defer allocator.free(result);
    try testing.expectEqualStrings("const name = \"hello\"\n", result);
}

test "format: simple bough" {
    const result = try formatSource("=== START { :: \"hello\" }");
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== START {
        \\    :: "hello"
        \\}
        \\
    , result);
}

test "format: fork with choices (braced preserved)" {
    const result = try formatSource(
        \\=== START { fork { ~ "yes" { :: "ok" } ~ "no" { :: "nope" } } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== START {
        \\    fork {
        \\        ~ "yes" {
        \\            :: "ok"
        \\        }
        \\        ~ "no" {
        \\            :: "nope"
        \\        }
        \\    }
        \\}
        \\
    , result);
}

test "format: comment preservation" {
    const result = try formatSource(
        \\// first comment
        \\// second comment
        \\var x = 1
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\// first comment
        \\// second comment
        \\var x = 1
        \\
    , result);
}

test "format: comments inside body stay inside body" {
    const result = try formatSource(
        \\=== START {
        \\    // leading comment
        \\    :: "hello"
        \\    // middle comment
        \\    :: "world"
        \\    // trailing comment
        \\}
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== START {
        \\    // leading comment
        \\    :: "hello"
        \\    // middle comment
        \\    :: "world"
        \\    // trailing comment
        \\}
        \\
    , result);
}

test "format: comments inside function body stay inside" {
    const result = try formatSource(
        \\fn add |x, y| {
        \\    // sum them
        \\    return x + y
        \\}
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\fn add |x, y| {
        \\    // sum them
        \\    return x + y
        \\}
        \\
    , result);
}

test "format: comments inside if/fork stay inside" {
    const result = try formatSource(
        \\=== S {
        \\    fork {
        \\        // pick one
        \\        ~ "yes" {
        \\            // confirm
        \\            :: "ok"
        \\        }
        \\    }
        \\}
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    fork {
        \\        // pick one
        \\        ~ "yes" {
        \\            // confirm
        \\            :: "ok"
        \\        }
        \\    }
        \\}
        \\
    , result);
}

test "format: single-line if with dialogue" {
    const result = try formatSource(
        \\=== S { if   true  :: "yes" }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    if true :: "yes"
        \\}
        \\
    , result);
}

test "format: if-else braced preserved" {
    const result = try formatSource(
        \\=== S { if true { :: "yes" } else { :: "no" } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    if true {
        \\        :: "yes"
        \\    } else {
        \\        :: "no"
        \\    }
        \\}
        \\
    , result);
}

test "format: if-else multi then, braced else preserved" {
    const result = try formatSource(
        \\=== S { if true { :: "yes"
        \\:: "more" } else { :: "no" } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    if true {
        \\        :: "yes"
        \\        :: "more"
        \\    } else {
        \\        :: "no"
        \\    }
        \\}
        \\
    , result);
}

test "format: divert" {
    const result = try formatSource(
        \\=== S { => OTHER }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    => OTHER
        \\}
        \\
    , result);
}

test "format: backup divert" {
    const result = try formatSource(
        \\=== S { =>^ OTHER }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    =>^ OTHER
        \\}
        \\
    , result);
}

test "format: backup divert normalizes spacing" {
    const result = try formatSource(
        \\=== S { => ^OTHER }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    =>^ OTHER
        \\}
        \\
    , result);
}

test "format: backup fork normalizes spacing" {
    const result = try formatSource(
        \\=== S { fork ^CHOICES { ~ "x" :: "y" } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    fork^ CHOICES {
        \\        ~ "x" :: "y"
        \\    }
        \\}
        \\
    , result);
}

test "format: function declaration" {
    const result = try formatSource("fn add |x, y| return x + y");
    defer allocator.free(result);
    try testing.expectEqualStrings("fn add |x, y| return x + y\n", result);
}

test "format: function with body" {
    const result = try formatSource(
        \\fn fib |n| { if n < 2 return n
        \\return fib(n - 1) + fib(n - 2) }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\fn fib |n| {
        \\    if n < 2 return n
        \\    return fib(n - 1) + fib(n - 2)
        \\}
        \\
    , result);
}

test "format: configurable indent width" {
    const result = try formatSourceWithIndent("=== S { :: \"hi\" }", 2);
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\  :: "hi"
        \\}
        \\
    , result);
}

test "format: enum declaration" {
    const result = try formatSource("enum Color { Red, Green, Blue }");
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\enum Color {
        \\    Red,
        \\    Green,
        \\    Blue
        \\}
        \\
    , result);
}

test "format: while loop always braced" {
    const result = try formatSource(
        \\=== S { var i = 0
        \\while i < 3 {  i += 1   } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    var i = 0
        \\    while i < 3 {
        \\        i += 1
        \\    }
        \\}
        \\
    , result);
}

test "format: for loop always braced" {
    const result = try formatSource(
        \\=== S { for 0..2 |i| {  :: "hi"   } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    for 0..2 |i| {
        \\        :: "hi"
        \\    }
        \\}
        \\
    , result);
}

test "format: blank line between top-level declarations" {
    const result = try formatSource(
        \\var x = 1
        \\=== START { :: "hi" }
        \\=== END { :: "bye" }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\var x = 1
        \\
        \\=== START {
        \\    :: "hi"
        \\}
        \\
        \\=== END {
        \\    :: "bye"
        \\}
        \\
    , result);
}

test "format: choice with inline divert" {
    const result = try formatSource(
        \\=== S { fork { ~ "go" => OTHER } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    fork {
        \\        ~ "go" => OTHER
        \\    }
        \\}
        \\
    , result);
}

test "format: unique choice (braced preserved)" {
    const result = try formatSource(
        \\=== S { fork { ~* "once" { :: "done" } } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    fork {
        \\        ~* "once" {
        \\            :: "done"
        \\        }
        \\    }
        \\}
        \\
    , result);
}

test "format: speaker dialogue" {
    const result = try formatSource(
        \\=== S { :Bob: "hello" }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    :Bob: "hello"
        \\}
        \\
    , result);
}

test "format: choice with inline dialogue (unbraced preserved)" {
    const result = try formatSource(
        \\=== S { fork { ~ "go" :: "ok" } }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    fork {
        \\        ~ "go" :: "ok"
        \\    }
        \\}
        \\
    , result);
}

test "format: single-line fn body stays inline" {
    const source = "fn greet || return \"hello\"\n";
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: single-line extern fn body stays inline" {
    const source = "extern fn triggerAnim |name, clip| print(\"TriggerAnim: {name} {clip}\")\n";
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: single-line fn body with interpolated string" {
    const source = "fn greet |name| return \"{name}\"\n";
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: multi-line fn body gets braces" {
    const result = try formatSource(
        \\fn add |x, y| { var z = x + y
        \\return z }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\fn add |x, y| {
        \\    var z = x + y
        \\    return z
        \\}
        \\
    , result);
}

test "format: single-line if with interpolated string" {
    const result = try formatSource(
        \\=== S { if   true  :Bob: "{greet()}, hi" }
    );
    defer allocator.free(result);
    try testing.expectEqualStrings(
        \\=== S {
        \\    if true :Bob: "{greet()}, hi"
        \\}
        \\
    , result);
}

test "format: interpolated string with function call" {
    const source =
        \\=== S {
        \\    :Bob: "{greet("hello")}, how are you?"
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: idempotency" {
    const source =
        \\=== START {
        \\    :: "hello"
        \\    fork^ {
        \\        ~ "yes" {
        \\            :: "ok"
        \\            => OTHER
        \\        }
        \\        ~ "no" :: "nope"
        \\    }
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

fn hasUuidAt(haystack: []const u8, pos: usize) bool {
    if (pos + 1 + UUID.Size > haystack.len) return false;
    if (haystack[pos] != '@') return false;
    const candidate = haystack[pos + 1 .. pos + 1 + UUID.Size];
    if (candidate[8] != '-') return false;
    return !UUID.isEmpty(UUID.fromString(candidate));
}

fn countUuids(haystack: []const u8) usize {
    var count: usize = 0;
    var i: usize = 0;
    while (i < haystack.len) : (i += 1) {
        if (hasUuidAt(haystack, i)) count += 1;
    }
    return count;
}

test "format: stamp inserts IDs for unstamped nodes" {
    const source =
        \\=== START {
        \\    :: "hello"
        \\    fork {
        \\        ~ "yes" :: "ok"
        \\    }
        \\}
        \\
    ;
    const result = try formatSourceWithStamp(source);
    defer allocator.free(result);
    // bough, dialogue, fork, choice, inner dialogue = 5 UUIDs
    try testing.expectEqual(@as(usize, 5), countUuids(result));
}

test "format: stamp preserves existing IDs" {
    const id = UUID.create(42);
    var source_buf: [256]u8 = undefined;
    const source = try std.fmt.bufPrint(&source_buf, "=== START @{s} {{\n    :: \"hello\"\n}}\n", .{id});
    const result = try formatSourceWithStamp(source);
    defer allocator.free(result);
    // The original bough ID should be preserved
    try testing.expect(std.mem.indexOf(u8, result, &id) != null);
}

test "format: no stamp by default" {
    const source =
        \\=== START {
        \\    :: "hello"
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqual(@as(usize, 0), countUuids(result));
}

test "format: comments after an unbraced fn stay with the next declaration" {
    const source =
        \\fn say |str| return "{str}"
        \\
        \\// first line
        \\// second line
        \\enum Lesson {
        \\    Flank,
        \\    Focus
        \\}
        \\
    ;
    const expected =
        \\fn say |str| return "{str}"
        \\
        \\// first line
        \\// second line
        \\enum Lesson {
        \\    Flank,
        \\    Focus
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: comments after a braced body stay outside it" {
    const source =
        \\=== A {
        \\    :: "a"
        \\}
        \\
        \\// about B
        \\=== B {
        \\    :: "b"
        \\}
        \\
    ;
    const expected =
        \\=== A {
        \\    :: "a"
        \\}
        \\
        \\// about B
        \\=== B {
        \\    :: "b"
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: trailing and own-line comments keep their place" {
    const source =
        \\fn f |x| return x // about f
        \\
        \\=== S {
        \\    if true break // stop
        \\    // before hi
        \\    :: "hi" // greeting
        \\    fin
        \\    // after fin
        \\}
        \\
    ;
    const expected =
        \\fn f |x| return x // about f
        \\
        \\=== S {
        \\    if true break // stop
        \\    // before hi
        \\    :: "hi" // greeting
        \\    fin
        \\    // after fin
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: comments around else keep the chain" {
    const source =
        \\=== S {
        \\    if true :: "a" // about a
        \\    // about b
        \\    else if false :: "b"
        \\    // about c
        \\    else :: "c"
        \\}
    ;
    const expected =
        \\=== S {
        \\    if true {
        \\        :: "a" // about a
        \\    } else if false {
        \\        // about b
        \\        :: "b"
        \\    } else {
        \\        // about c
        \\        :: "c"
        \\    }
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: multi-statement switch prong keeps braces" {
    const source =
        \\=== S {
        \\    switch 1 {
        \\        // one
        \\        1: { :: "a"
        \\        :: "b" },
        \\        2: :: "c",
        \\        3: {},
        \\        else: fin
        \\    }
        \\}
    ;
    const expected =
        \\=== S {
        \\    switch 1 {
        \\        // one
        \\        1: {
        \\            :: "a"
        \\            :: "b"
        \\        },
        \\        2: :: "c",
        \\        3: {
        \\        },
        \\        else: fin
        \\    }
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: parentheses are preserved" {
    const source =
        \\var a = (1 + 2) * 3
        \\var b = 10 - (4 - 3)
        \\var c = !(x and (y or z))
        \\var d = -(a + b)
        \\var e = (if x a else b) + 1
        \\var f = (a + b).size
        \\var g = fun((a + b) * 2, List{(1 + 2) * 3})
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: comments inside enum keep their place" {
    const source =
        \\// about Lesson
        \\enum Lesson {
        \\    // first
        \\    Flank, // flank
        \\    // second
        \\    Focus // focus
        \\    // end
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: comments inside class keep their place" {
    const source =
        \\class K {
        \\    // about a
        \\    a = 1, // one
        \\    b = 2, // two
        \\
        \\    // about f
        \\    fn f || return 1 // f
        \\
        \\    fn g || {
        \\        // in g
        \\        return 2
        \\    }
        \\    // end
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: comments inside switch keep their place" {
    const source =
        \\=== S {
        \\    switch 1 {
        \\        // one
        \\        1: {
        \\            // in one
        \\            :: "a"
        \\            :: "b"
        \\        }, // after one
        \\        // two
        \\        2: :: "c", // c
        \\        else: fin // done
        \\        // end
        \\    }
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(source, result);
}

test "format: named and empty choices" {
    const source =
        \\=== S {
        \\    fork {
        \\        ~ FIRST "Go first" #tag :: "a"
        \\        ~* SECOND "Go {1 + 1}" {
        \\            :: "b"
        \\        }
        \\        ~ "Nothing" {}
        \\    }
        \\}
        \\
    ;
    const expected =
        \\=== S {
        \\    fork {
        \\        ~ FIRST "Go first" #tag :: "a"
        \\        ~* SECOND "Go {1 + 1}" {
        \\            :: "b"
        \\        }
        \\        ~ "Nothing" {}
        \\    }
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: multi-line collections stay multi-line" {
    const source =
        \\var l = List{
        \\    // first
        \\    1, // one
        \\    a + b,
        \\    // last
        \\    Map{ "k": 2 }, // two
        \\    // end
        \\}
        \\var m = Map{
        \\    "a": Set{1,
        \\    2},
        \\    "b": 2 }
        \\var k = new K{
        \\    // about a
        \\    a = 1, b = 2,
        \\}
        \\var e = List{ // empty
        \\}
        \\var n = List{
        \\}
        \\
    ;
    const expected =
        \\var l = List{
        \\    // first
        \\    1, // one
        \\    a + b,
        \\    // last
        \\    Map{"k": 2} // two
        \\    // end
        \\}
        \\var m = Map{
        \\    "a": Set{1, 2},
        \\    "b": 2
        \\}
        \\var k = new K{
        \\    // about a
        \\    a = 1,
        \\    b = 2
        \\}
        \\var e = List{
        \\    // empty
        \\}
        \\var n = List{}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: single-line collections stay on one line" {
    const source =
        \\var l = List{1, 2, }
        \\var s = Set{1, 2,}
        \\var m = Map{"a": 1, "b": 2}
        \\var k = new K{a = 1,b = 2}
        \\var e = new K{}
        \\
    ;
    const expected =
        \\var l = List{1, 2}
        \\var s = Set{1, 2}
        \\var m = Map{"a": 1, "b": 2}
        \\var k = new K{ a = 1, b = 2 }
        \\var e = new K{}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}

test "format: expressions that cannot share a line stay apart" {
    const source =
        \\=== S {
        \\    b = 3
        \\    (g(4))
        \\    -1
        \\    if ready
        \\        (g(4))
        \\    if ready
        \\        -b
        \\    if a > 1 (g(4))
        \\    var c = if ready
        \\        (3) else 4
        \\    var d = if ready
        \\        -3 else 4
        \\    var e = if a > 1 (3) else 4
        \\}
        \\
    ;
    const expected =
        \\=== S {
        \\    b = 3
        \\    (g(4))
        \\    -1
        \\    if ready {
        \\        (g(4))
        \\    }
        \\    if ready {
        \\        -b
        \\    }
        \\    if a > 1 (g(4))
        \\    var c = if (ready) (3) else 4
        \\    var d = if (ready) (-3) else 4
        \\    var e = if a > 1 (3) else 4
        \\}
        \\
    ;
    const result = try formatSource(source);
    defer allocator.free(result);
    try testing.expectEqualStrings(expected, result);
    const again = try formatSource(result);
    defer allocator.free(again);
    try testing.expectEqualStrings(expected, again);
}
