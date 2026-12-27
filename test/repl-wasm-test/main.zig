//! Bytebox integration tests for the dedicated REPL WebAssembly protocol.

const std = @import("std");
const build_options = @import("build_options");
const bytebox = @import("bytebox");

const Interface = struct {
    instance: *bytebox.ModuleInstance,
    memory: *bytebox.MemoryInstance,
    alloc: bytebox.FunctionHandle,
    free: bytebox.FunctionHandle,
    process: bytebox.FunctionHandle,
    free_response: bytebox.FunctionHandle,
};

fn readU32(bytes: []const u8) u32 {
    return @as(u32, bytes[0]) |
        (@as(u32, bytes[1]) << 8) |
        (@as(u32, bytes[2]) << 16) |
        (@as(u32, bytes[3]) << 24);
}

fn invoke(interface: Interface, allocator: std.mem.Allocator, request: []const u8) anyerror![]u8 {
    var alloc_params = [_]bytebox.Val{.{ .I32 = @intCast(request.len) }};
    var alloc_returns = [_]bytebox.Val{.{ .I32 = 0 }};
    try interface.instance.invoke(interface.alloc, &alloc_params, &alloc_returns, .{});
    const request_ptr: u32 = @intCast(alloc_returns[0].I32);
    if (request_ptr == 0) return error.WasmAllocationFailed;

    var memory = interface.memory.buffer();
    if (@as(usize, request_ptr) + request.len > memory.len) return error.WasmBufferOutOfBounds;
    @memcpy(memory[request_ptr..][0..request.len], request);

    var process_params = [_]bytebox.Val{
        .{ .I32 = @intCast(request_ptr) },
        .{ .I32 = @intCast(request.len) },
    };
    var process_returns = [_]bytebox.Val{.{ .I32 = 0 }};
    try interface.instance.invoke(interface.process, &process_params, &process_returns, .{});

    var free_params = [_]bytebox.Val{
        .{ .I32 = @intCast(request_ptr) },
        .{ .I32 = @intCast(request.len) },
    };
    var no_returns = [_]bytebox.Val{};
    try interface.instance.invoke(interface.free, &free_params, &no_returns, .{});

    const response_ptr: u32 = @intCast(process_returns[0].I32);
    if (response_ptr == 0) return error.WasmProcessFailed;
    memory = interface.memory.buffer();
    if (@as(usize, response_ptr) + 4 > memory.len) return error.WasmBufferOutOfBounds;
    const response_len = readU32(memory[response_ptr..][0..4]);
    if (@as(usize, response_ptr) + 4 + response_len > memory.len) return error.WasmBufferOutOfBounds;
    const response = try allocator.dupe(u8, memory[response_ptr + 4 ..][0..response_len]);

    var response_free_params = [_]bytebox.Val{.{ .I32 = @intCast(response_ptr) }};
    try interface.instance.invoke(interface.free_response, &response_free_params, &no_returns, .{});
    return response;
}

fn requireContains(response: []const u8, expected: []const u8) anyerror!void {
    if (std.mem.find(u8, response, expected) != null) return;
    std.debug.print("Expected response to contain:\n{s}\nActual response:\n{s}\n", .{ expected, response });
    return error.UnexpectedResponse;
}

fn sendAndRequire(interface: Interface, allocator: std.mem.Allocator, request: []const u8, expected: []const []const u8) anyerror!void {
    const response = try invoke(interface, allocator, request);
    defer allocator.free(response);
    for (expected) |fragment| try requireContains(response, fragment);
}

fn sendAndCheck(
    interface: Interface,
    allocator: std.mem.Allocator,
    request: []const u8,
    expected: []const []const u8,
    rejected: []const []const u8,
) anyerror!void {
    const response = try invoke(interface, allocator, request);
    defer allocator.free(response);
    for (expected) |fragment| try requireContains(response, fragment);
    for (rejected) |fragment| {
        if (std.mem.find(u8, response, fragment) == null) continue;
        std.debug.print("Expected response not to contain:\n{s}\nActual response:\n{s}\n", .{ fragment, response });
        return error.UnexpectedResponse;
    }
}

pub fn main(init: std.process.Init) anyerror!void {
    var gpa_impl: std.heap.DebugAllocator(.{ .stack_trace_frames = build_options.debug_gpa_stack_trace_frames }) = .init;
    defer _ = build_options.debugGpaOk(gpa_impl.deinit());
    const gpa = gpa_impl.allocator();

    var arena_impl = std.heap.ArenaAllocator.init(gpa);
    defer arena_impl.deinit();
    const arena = arena_impl.allocator();

    const args = try init.minimal.args.toSlice(arena);
    if (args.len != 2) return error.ExpectedWasmPath;
    const wasm_bytes = try std.Io.Dir.cwd().readFileAlloc(init.io, args[1], arena, .unlimited);

    var definition = try bytebox.createModuleDefinition(arena, .{ .debug_name = "repl_wasm" });
    defer definition.destroy();
    try definition.decode(wasm_bytes);
    var instance = try bytebox.createModuleInstance(.Stack, definition, gpa);
    defer instance.destroy();
    try instance.instantiate(.{ .stack_size = 1024 * 256 });

    const interface: Interface = .{
        .instance = instance,
        .memory = instance.store.getMemory(0),
        .alloc = try instance.getFunctionHandle("roc_repl_alloc"),
        .free = try instance.getFunctionHandle("roc_repl_free"),
        .process = try instance.getFunctionHandle("roc_repl_process"),
        .free_response = try instance.getFunctionHandle("roc_repl_free_response"),
    };

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":1,"op":"capabilities"}
    , &.{ "\"ok\":true", "one_session_per_wasm_instance", "\"revision_bits\":32", "\"presentation_strings\":false", "\"diagnostic_scope\":\"blocking_only\"", "\"completion_scope\":\"session_definitions\"", "\"filesystem\":false", "\"platform_effects\":false" }, &.{ "one_way_events", "\"effect_module\"", "\"effect_function\"", "\"effect_payload_encoding\"", "\"effect_responses\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":2,"op":"eval","params":{"source":"x = 41"}}
    , &.{ "\"kind\":\"definition\"", "\"definition_kind\":\"value\"", "\"name\":\"x\"", "\"committed\":true", "\"revision\":1", "\"type\":\"" }, &.{ "assigned", "\"display\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":3,"op":"eval","params":{"source":"x + 1"}}
    , &.{ "\"kind\":\"expression\"", "\"committed\":false", "\"value\":\"42.0\"", "\"type\":\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":4,"op":"eval","params":{"source":"y = 1\ny + 2"}}
    , &.{ "\"name\":\"y\"", "\"committed\":true", "\"value\":\"3.0\"", "\"committed_count\":1" }, &.{"assigned"});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":5,"op":"analyze","params":{"source":"[1,"}}
    , &.{"\"status\":\"incomplete\""});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":6,"op":"inspect","params":{"source":"x + 1"}}
    , &.{ "\"ok\":true", "\"status\":\"ok\"", "\"type\":\"", "\"diagnostics\":[]" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":61,"op":"inspect","params":{"source":"not_committed = 1"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"expected_expression\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":7,"op":"complete","params":{"source":"x","cursor":1}}
    , &.{ "\"label\":\"x\"", "\"insert_text\":\"x\"", "\"detail\":\"", "\"prefix\":\"x\"", "\"replacement\":{\"start\":0,\"end\":1}", "\"offset_unit\":\"utf8_bytes\"" }, &.{"\"label\":\"y\""});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":8,"op":"get_state"}
    , &.{ "\"definitions\":[{\"name\":\"x\",\"source\":\"x = 41\",\"kind\":\"value\"}", "\"definition_source\":\"x = 41\\ny = 1\\n\"", "\"modules\":[]" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":9,"op":"eval","params":{"source":"a = 1\nbad = \"x\" + 1"}}
    , &.{ "\"name\":\"a\"", "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "\"severity\":\"error\"", "\"region\":null", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":1" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":10,"op":"eval","params":{"source":"a + 1"}}
    , &.{"\"value\":\"2.0\""});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":11,"op":"eval","params":{"source":"dbg \"hello\""}}
    , &.{ "\"kind\":\"dbg\"", "hello" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":111,"op":"eval","params":{"source":"{ expect 1 == 0\n42 }"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Compile Time Expect Failed", "expect failed", "\"events\":[]", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":0" }, &.{ "\"kind\":\"expect_failed\"", "\"value\":\"42.0\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":112,"op":"eval","params":{"source":"expect x == 41"}}
    , &.{ "\"ok\":true", "\"kind\":\"statement\"", "\"status\":\"ok\"", "\"committed\":false", "\"revision\":3", "\"value\":null", "\"type\":null", "\"completed\":true", "\"committed_count\":0" }, &.{"internal_error"});

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":113,"op":"eval","params":{"source":"expect x == 0"}}
    , &.{ "\"kind\":\"statement\"", "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Compile Time Expect Failed", "\"completed\":false" }, &.{"internal_error"});

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":12,"op":"eval","params":{"source":"crash \"boom\""}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Compile Time Crash", "boom", "\"events\":[]", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":0" }, &.{ "\"status\":\"crashed\"", "\"crash\":{\"message\":\"boom\"}", "\"kind\":\"crashed\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":13,"op":"eval","params":{"source":"1 + 1"}}
    , &.{ "\"status\":\"ok\"", "\"value\":\"2.0\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":130,"op":"eval","params":{"source":"import Repl\n{\n    Repl.emit!({ name: \"log\", payload: \"héllo\" })\n    dbg \"middle\"\n    Repl.emit!({ name: \"toast\", payload: \"done\" })\n}"}}
    , &.{ "\"definition_kind\":\"import\"", "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Effectful Compile Time Expression", "\"events\":[]", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":1" }, &.{ "\"kind\":\"effect\"", "\"kind\":\"dbg\"", "\"type\":\"{}\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":1300,"op":"inspect","params":{"source":"Repl.emit!({ name: \"log\", payload: \"inspection does not run\" })"}}
    , &.{ "\"status\":\"ok\"", "\"type\":\"{}\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":1301,"op":"eval","params":{"source":"{\n    Repl.emit!({ name: \"log\", payload: \"before crash\" })\n    crash \"effect boom\"\n}"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Effectful Compile Time Expression", "\"events\":[]", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":0" }, &.{ "\"kind\":\"effect\"", "\"crash\":{\"message\":\"effect boom\"}", "\"kind\":\"crashed\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":131,"op":"eval","params":{"source":"pending : Str"}}
    , &.{ "\"definition_kind\":\"annotation\"", "\"name\":\"pending\"", "\"committed\":true" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":1311,"op":"eval","params":{"source":"pending = 42"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "\"committed_count\":0" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":1312,"op":"get_state"}
    , &.{ "\"name\":\"pending\",\"source\":\"pending : Str\",\"kind\":\"annotation\"", "\"has_pending_annotation\":true" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":132,"op":"complete","params":{"source":"pend","cursor":4}}
    , &.{ "\"label\":\"pending\"", "\"kind\":\"annotation\"", "\"details_available\":false" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":133,"op":"eval","params":{"source":"pending = \"yes\""}}
    , &.{ "\"definition_kind\":\"value\"", "\"name\":\"pending\"", "\"type\":\"Str\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":134,"op":"complete","params":{"source":"é","cursor":1}}
    , &.{ "\"ok\":false", "\"code\":\"invalid_cursor\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":135,"op":"complete","params":{"source":"x","cursor":1,"typo":true}}
    , &.{ "\"ok\":false", "\"code\":\"invalid_json\"" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":136,"op":"eval","params":{"source":":help"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"parse_error\"" }, &.{"Enter an expression"});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":14,"op":"set_modules","params":{"modules":[{"name":"Util","source":"Util := [].{\n    answer = 42\n}\n"}]}}
    , &.{ "\"module_count\":1", "\"module_names\":[\"Util\"]", "\"cleared_definition_count\":" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":141,"op":"get_state"}
    , &.{"\"modules\":[{\"name\":\"Util\",\"source\":\"Util := [].{\\n    answer = 42\\n}\\n\"}]"});

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":15,"op":"eval","params":{"source":"import Util\nUtil.answer"}}
    , &.{ "\"definition_kind\":\"import\"", "\"name\":\"Util\"", "\"value\":\"42.0\"" }, &.{"imported `Util`"});

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":151,"op":"set_modules","params":{"modules":[{"name":"Duplicate","source":"Duplicate := [].{}"},{"name":"Duplicate","source":"Duplicate := [].{}"}]}}
    , &.{ "\"ok\":false", "\"code\":\"duplicate_module\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":1511,"op":"set_modules","params":{"modules":[{"name":"Repl","source":"Repl := [].{}"}]}}
    , &.{ "\"ok\":false", "\"code\":\"reserved_module\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":152,"op":"eval","params":{"source":"Util.answer"}}
    , &.{ "\"status\":\"ok\"", "\"value\":\"42.0\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":16,"op":"clear"}
    , &.{ "\"changed\":true", "\"removed_definition_count\":1" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":17,"op":"eval","params":{"source":"Util.answer"}}
    , &.{ "\"status\":\"diagnostic\"", "\"committed\":false" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":18,"op":"eval","params":{"source":"import \"secret.txt\" as secret : Str"}}
    , &.{ "\"status\":\"diagnostic\"", "\"definition_kind\":\"file_import\"", "\"code\":\"unsupported_file_import\"", "File imports are not available" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":19,"op":"set_modules","params":{"modules":[{"name":"Other","source":"Other := [].{\n    emit! : { name : Str, payload : Str } => {}\n}"}]}}
    , &.{ "\"ok\":true", "\"module_names\":[\"Other\"]" });

    try sendAndCheck(interface, gpa,
        \\{"protocol":1,"id":20,"op":"eval","params":{"source":"import Other\nOther.emit!({ name: \"log\", payload: \"not Repl\" })"}}
    , &.{ "\"status\":\"diagnostic\"", "\"code\":\"compile_error\"", "Effectful Compile Time Expression", "\"events\":[]", "\"completed\":false", "\"stop_reason\":\"diagnostic\"", "\"committed_count\":1" }, &.{ "This REPL only supports the hosted function Repl.emit!.", "\"kind\":\"effect\"" });

    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":21,"op":"clear"}
    , &.{"\"changed\":true"});

    // A definition holding function values, and an expression calling them.
    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":22,"op":"eval","params":{"source":"table = [|n| n + 1, |n| n * 2]\ntable.fold(40, |acc, f| f(acc))"}}
    , &.{ "\"name\":\"table\"", "\"committed\":true", "\"value\":\"82.0\"" });

    // The same definition annotated, then function values that capture data, a
    // function, and a function of a type variable's method.
    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":23,"op":"eval","params":{"source":"typed : List((I64 -> I64))\ntyped = [|n| n + 1, |n| n * 2]\ntyped.fold(40, |acc, f| f(acc))"}}
    , &.{ "\"name\":\"typed\"", "\"committed\":true", "\"value\":\"82\"" });
    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":24,"op":"eval","params":{"source":"plus : I64 -> (I64 -> I64)\nplus = |a| |b| a + b\nadd = plus(5)\nadd(2)"}}
    , &.{ "\"name\":\"add\"", "\"committed\":true", "\"value\":\"7\"" });
    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":25,"op":"eval","params":{"source":"twice : (I64 -> I64) -> (I64 -> I64)\ntwice = |f| |n| f(f(n))\nops = { by_ten: twice(plus(5)), label: \"ten\" }\n(ops.by_ten)(1)"}}
    , &.{ "\"name\":\"ops\"", "\"committed\":true", "\"value\":\"11\"" });
    try sendAndRequire(interface, gpa,
        \\{"protocol":1,"id":26,"op":"eval","params":{"source":"shows : List((I64 -> Str))\nshows = [Str.inspect, |n| Str.inspect([n])]\nshows.map(|f| f(3))"}}
    , &.{ "\"name\":\"shows\"", "\"committed\":true", "\"value\":\"[\\\"3\\\", \\\"[3]\\\"]\"" });
}
