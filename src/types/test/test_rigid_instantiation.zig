//! Tests for rigid variable instantiation in the type system.
//!
//! This module contains tests that verify the correct behavior of rigid type
//! variables during instantiation, particularly for polymorphic functions
//! where type variables need to be properly instantiated with concrete types.

const std = @import("std");
const base = @import("base");

const types_mod = @import("../types.zig");
const Store = @import("../store.zig").Store;
const Instantiator = @import("../instantiate.zig").Instantiator;

const Ident = base.Ident;

const TypeIdent = types_mod.TypeIdent;
const Var = types_mod.Var;
const Flex = types_mod.Flex;
const Rigid = types_mod.Rigid;
const Content = types_mod.Content;
const Record = types_mod.Record;
const RecordField = types_mod.RecordField;
const TagUnion = types_mod.TagUnion;
const Tag = types_mod.Tag;

test "instantiate - generalized flex var creates new flex var" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const original = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    // Should be a different variable
    try std.testing.expect(instantiated != original);

    // Should still be flex
    const resolved = env.types.resolveVar(instantiated);
    try std.testing.expect(resolved.desc.content == .flex);
}

test "instantiate - non-generalized flex var DOES NOT create new flex var" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const original = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .outermost);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    // Should be a different variable
    try std.testing.expect(instantiated == original);
}

test "instantiate - generalized rigid var with fresh_flex creates flex var" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const original = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    // Should be a different variable
    try std.testing.expect(instantiated != original);

    // Should now be flex
    const resolved = env.types.resolveVar(instantiated);
    try std.testing.expect(resolved.desc.content == .flex);
}

test "instantiate - generalized rigid var with fresh_rigid creates new rigid var" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const original = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_rigid,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    // Should be a different variable
    try std.testing.expect(instantiated != original);

    // Should still be rigid
    const resolved = env.types.resolveVar(instantiated);
    try std.testing.expect(resolved.desc.content == .rigid);
}

test "instantiate - preserves generalized rigid var structure in function" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create a -> a function
    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);
    const func_content = try env.mkFuncPure(&[_]Var{rigid_a}, rigid_a);
    const original = try env.types.freshFromContentWithRank(func_content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    // Should be a different function
    try std.testing.expect(instantiated != original);

    // Get the function structure
    const resolved = env.types.resolveVar(instantiated);
    const func = resolved.desc.content.structure.fn_pure;

    const args = env.types.sliceVars(func.args);
    try std.testing.expectEqual(1, args.len);

    // The arg and return should be the SAME new flex var
    try std.testing.expectEqual(args[0], func.ret);
}

test "expected shape preserves sharing without copying dispatch-only graphs" {
    const gpa = std.testing.allocator;
    inline for (.{ false, true }) |is_rigid| {
        var env = try TestEnv.init(gpa);
        defer env.deinit();

        const name = try env.idents.insert(gpa, Ident.for_text("a"));
        const method_name = try env.idents.insert(gpa, Ident.for_text("method"));
        const method_arg = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
        const method = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{method_arg}, method_arg), .generalized);
        const constraints = try env.types.appendStaticDispatchConstraints(&.{.{
            .fn_name = method_name,
            .fn_var = method,
            .origin = .method_call,
        }});
        const source = try env.types.freshFromContentWithRank(if (is_rigid)
            .{ .rigid = .{ .name = name, .constraints = constraints } }
        else
            .{ .flex = .{ .name = name, .constraints = constraints } }, .generalized);
        const root = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{source}, source), .generalized);

        var instantiator = Instantiator{
            .store = &env.types,
            .idents = &env.idents,
            .var_map = &env.var_map,
            .rigid_behavior = .fresh_flex,
            .rank_behavior = .ignore_rank,
            .current_rank = .outermost,
            .purpose = .expected_shape,
        };
        const shape = try instantiator.instantiateVar(root);
        const func = env.types.resolveVar(shape).desc.content.structure.fn_pure;
        try std.testing.expectEqual(env.types.getVarAt(func.args, 0), func.ret);
        try std.testing.expect(func.ret != source);
        try std.testing.expectEqual(@as(usize, 0), env.types.resolveVar(func.ret).desc.content.flex.constraints.len());
        try std.testing.expect(!env.var_map.contains(method));
        try std.testing.expect(!env.var_map.contains(method_arg));
        const original = env.types.resolveVar(source).desc.content;
        try std.testing.expectEqual(constraints, if (is_rigid) original.rigid.constraints else original.flex.constraints);
    }
}

test "instantiate - func with some generalized and some not preserve non-generalized" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    // Create a, b -> a function
    const var_a = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    const var_b = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .outermost);
    const var_fn = try env.types.freshFromContentWithRank(try env.mkFuncPure(&[_]Var{ var_a, var_b }, var_a), .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const var_fn_inst = try instantiator.instantiateVar(var_fn);

    // Should be a different function
    try std.testing.expect(var_fn_inst != var_fn);

    // Get the function structure
    const resolved = env.types.resolveVar(var_fn_inst);
    try std.testing.expect(resolved.desc.content == .structure);
    try std.testing.expect(resolved.desc.content.structure == .fn_pure);
    const fn_inst = resolved.desc.content.structure.fn_pure;

    const args = env.types.sliceVars(fn_inst.args);
    try std.testing.expectEqual(2, args.len);

    const var_a_inst = args[0];
    const var_b_inst = args[1];

    // The arg and return should be the SAME new flex var
    try std.testing.expect(var_a != var_a_inst);
    try std.testing.expectEqual(var_a_inst, fn_inst.ret);

    // Since var_b was NOT generalized, it should be the same after instantiation
    try std.testing.expectEqual(var_b, var_b_inst);
}

test "instantiate type scheme copies a monomorphic structural spine" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const quantified = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    const monomorphic = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .outermost);
    const inner = try env.types.freshFromContentWithRank(
        try env.mkFuncPure(&.{quantified}, quantified),
        .outermost,
    );
    const scheme = try env.types.freshFromContentWithRank(
        try env.mkFuncPure(&.{monomorphic}, inner),
        .outermost,
    );

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };
    const instantiated = try instantiator.instantiateTypeScheme(scheme);

    const outer_fn = env.types.resolveVar(instantiated).desc.content.structure.fn_pure;
    const outer_args = env.types.sliceVars(outer_fn.args);
    try std.testing.expectEqual(monomorphic, outer_args[0]);
    try std.testing.expect(inner != outer_fn.ret);

    const inner_fn = env.types.resolveVar(outer_fn.ret).desc.content.structure.fn_pure;
    const inner_args = env.types.sliceVars(inner_fn.args);
    try std.testing.expect(quantified != inner_args[0]);
    try std.testing.expectEqual(inner_args[0], inner_fn.ret);
}

test "instantiate relation substitutes monomorphic receiver and callable alike" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const replaced = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .outermost);
    const shared = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .outermost);
    const receiver = try env.types.freshFromContentWithRank(try env.mkTuple(&.{ replaced, shared }), .outermost);
    const callable_arg = try env.types.freshFromContentWithRank(try env.mkTuple(&.{ replaced, shared }), .outermost);
    const unrelated = try env.types.freshFromContentWithRank(try env.mkTuple(&.{ shared, shared }), .outermost);
    const inner = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{callable_arg}, unrelated), .outermost);
    const callable = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{shared}, inner), .outermost);

    const replacement = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .outermost);
    try env.var_map.put(replaced, replacement);
    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };
    const copy = try instantiator.instantiateRelation(receiver, .{
        .fn_name = try env.idents.insert(gpa, Ident.for_text("encoder_for")),
        .fn_var = callable,
        .origin = .method_call,
    }, true);

    const receiver_elems = env.types.sliceVars(env.types.resolveVar(copy.receiver_var).desc.content.structure.tuple.elems);
    try std.testing.expectEqual(replacement, receiver_elems[0]);
    try std.testing.expectEqual(shared, receiver_elems[1]);

    const outer_fn = env.types.resolveVar(copy.constraint.fn_var).desc.content.structure.fn_pure;
    const inner_fn = env.types.resolveVar(outer_fn.ret).desc.content.structure.fn_pure;
    const arg_elems = env.types.sliceVars(env.types.resolveVar(env.types.sliceVars(inner_fn.args)[0]).desc.content.structure.tuple.elems);
    try std.testing.expectEqual(replacement, arg_elems[0]);
    try std.testing.expectEqual(shared, arg_elems[1]);
    try std.testing.expectEqual(unrelated, inner_fn.ret);
}

test "instantiate - tuple with multiple vars" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);
    const rigid_b = try env.types.freshFromContentWithRank(try env.mkRigidVar("b"), .generalized);
    const tuple_content = try env.mkTuple(&[_]Var{ rigid_a, rigid_b, rigid_a });
    const original = try env.types.freshFromContentWithRank(tuple_content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    const resolved = env.types.resolveVar(instantiated);
    const tuple = resolved.desc.content.structure.tuple;
    const elems = env.types.sliceVars(tuple.elems);

    try std.testing.expectEqual(3, elems.len);
    // First and third should be the same (both were rigid_a)
    try std.testing.expectEqual(elems[0], elems[2]);
    // Second should be different (was rigid_b)
    try std.testing.expect(elems[0] != elems[1]);
}

test "instantiate - record with multiple fields" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);
    const rigid_b = try env.types.freshFromContentWithRank(try env.mkRigidVar("b"), .generalized);

    const record_info = try env.mkRecordClosed(&[_]RecordField{
        try env.mkRecordField("x", rigid_a),
        try env.mkRecordField("y", rigid_b),
        try env.mkRecordField("z", rigid_a),
    });
    const original = try env.types.freshFromContentWithRank(record_info.content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    const resolved = env.types.resolveVar(instantiated);
    const record = resolved.desc.content.structure.record;
    const fields = env.types.getRecordFieldsSlice(record.fields);

    try std.testing.expectEqual(3, fields.len);

    const x_var = fields.items(.presence)[0].typeVar();
    const y_var = fields.items(.presence)[1].typeVar();
    const z_var = fields.items(.presence)[2].typeVar();

    // x and z should be the same (both were rigid_a)
    try std.testing.expectEqual(x_var, z_var);
    // y should be different (was rigid_b)
    try std.testing.expect(x_var != y_var);
}

test "instantiate - tag union preserves structure" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);

    const tag_union_info = try env.mkTagUnionClosed(&[_]Tag{
        try env.mkTag("Some", &[_]Var{rigid_a}),
        try env.mkTag("None", &[_]Var{}),
    });
    const original = try env.types.freshFromContentWithRank(tag_union_info.content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    const resolved = env.types.resolveVar(instantiated);
    const tag_union = resolved.desc.content.structure.tag_union;
    const tags = env.types.getTagsSlice(tag_union.tags);

    try std.testing.expectEqual(2, tags.len);

    // Tags are sorted alphabetically by name after instantiation.
    // Find tags by name rather than assuming order.
    const tag_names = tags.items(.name);
    const tag_args = tags.items(.args);

    var some_idx: ?usize = null;
    var none_idx: ?usize = null;
    for (tag_names, 0..) |name, i| {
        const name_str = env.idents.getText(name);
        if (std.mem.eql(u8, name_str, "Some")) some_idx = i;
        if (std.mem.eql(u8, name_str, "None")) none_idx = i;
    }

    // Check Some tag has one arg that's different from original
    const some_args = env.types.sliceVars(tag_args[some_idx.?]);
    try std.testing.expectEqual(1, some_args.len);
    try std.testing.expect(some_args[0] != rigid_a);

    // Check None tag has no args
    const none_args = env.types.sliceVars(tag_args[none_idx.?]);
    try std.testing.expectEqual(0, none_args.len);
}

test "instantiate - alias preserves structure" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);
    const list_ident_idx = try env.idents.insert(gpa, .for_text("List"));
    const builtin_module_idx = @as(base.ModuleIdentity.Idx, @fromBackingInt(1));
    const backing_content = try env.types.mkNominal(
        .{ .ident_idx = list_ident_idx },
        &[_]Var{rigid_a},
        builtin_module_idx,
        false,
    );
    const backing = try env.types.freshFromContentWithRank(backing_content, .generalized);
    const alias_content = try env.mkAlias("MyList", backing, &[_]Var{rigid_a}, builtin_module_idx);
    const original = try env.types.freshFromContentWithRank(alias_content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const instantiated = try instantiator.instantiateVar(original);

    const resolved = env.types.resolveVar(instantiated);
    const alias = resolved.desc.content.alias;

    // Get the args
    const args = env.types.sliceAliasArgs(alias);
    try std.testing.expectEqual(1, args.len);

    // Get the backing var
    const backing_var = env.types.getAliasBackingVar(alias);
    const backing_resolved = env.types.resolveVar(backing_var);
    const backing_nominal = backing_resolved.desc.content.structure.nominal_type;
    const backing_list_args = env.types.sliceNominalArgs(backing_nominal);
    const backing_list_elem = backing_list_args[0];

    // The alias arg and the list element should be the same fresh var
    try std.testing.expectEqual(args[0], backing_list_elem);
}

test "instantiate - nominal type application instantiates its args" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);

    // Test Box a
    {
        const box_ident_idx = try env.idents.insert(gpa, .for_text("Box"));
        const builtin_module_idx = @as(base.ModuleIdentity.Idx, @fromBackingInt(1));
        const box_content = try env.types.mkNominal(
            .{ .ident_idx = box_ident_idx },
            &[_]Var{rigid_a},
            builtin_module_idx,
            false,
        );
        const box_var = try env.types.freshFromContentWithRank(box_content, .generalized);

        var instantiator = Instantiator{
            .store = &env.types,
            .idents = &env.idents,
            .var_map = &env.var_map,
            .rigid_behavior = .fresh_flex,
            .current_rank = .outermost,
        };

        const instantiated = try instantiator.instantiateVar(box_var);
        const resolved = env.types.resolveVar(instantiated);

        try std.testing.expect(resolved.desc.content.structure == .nominal_type);
        const nominal = resolved.desc.content.structure.nominal_type;
        const args = env.types.sliceNominalArgs(nominal);
        try std.testing.expect(args.len == 1);
        try std.testing.expect(args[0] != rigid_a);
    }
}

test "instantiate - multiple instantiations are independent" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const rigid_a = try env.types.freshFromContentWithRank(try env.mkRigidVar("a"), .generalized);
    const func_content = try env.mkFuncPure(&[_]Var{rigid_a}, rigid_a);
    const original = try env.types.freshFromContentWithRank(func_content, .generalized);

    // First instantiation
    var var_map1 = @import("collections").EpochMap(Var, Var).init(gpa);
    defer var_map1.deinit();

    var instantiator1 = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &var_map1,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const inst1 = try instantiator1.instantiateVar(original);

    // Second instantiation
    var var_map2 = @import("collections").EpochMap(Var, Var).init(gpa);
    defer var_map2.deinit();

    var instantiator2 = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &var_map2,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };

    const inst2 = try instantiator2.instantiateVar(original);

    // The two instantiations should be completely independent
    try std.testing.expect(inst1 != inst2);

    const resolved1 = env.types.resolveVar(inst1);
    const func1 = resolved1.desc.content.structure.fn_pure;
    const args1 = env.types.sliceVars(func1.args);

    const resolved2 = env.types.resolveVar(inst2);
    const func2 = resolved2.desc.content.structure.fn_pure;
    const args2 = env.types.sliceVars(func2.args);

    // Even the inner vars should be different
    try std.testing.expect(args1[0] != args2[0]);
    try std.testing.expect(func1.ret != func2.ret);
}

/// Env to make test setup/teardown easier
const TestEnv = struct {
    const Self = @This();

    gpa: std.mem.Allocator,
    types: Store,
    idents: Ident.Store,
    var_map: @import("collections").EpochMap(Var, Var),

    fn init(gpa: std.mem.Allocator) std.mem.Allocator.Error!Self {
        return .{
            .gpa = gpa,
            .types = try Store.initCapacity(gpa, 16, 8),
            .idents = try Ident.Store.initCapacity(gpa, 16),
            .var_map = @import("collections").EpochMap(Var, Var).init(gpa),
        };
    }

    /// Deinit the test env, including deallocing the module_env from the heap
    fn deinit(self: *Self) void {
        self.types.deinit();
        self.idents.deinit(self.gpa);
        self.var_map.deinit();
    }

    fn mkTypeIdent(self: *Self, name: []const u8) std.mem.Allocator.Error!TypeIdent {
        const ident_idx = try self.idents.insert(self.gpa, Ident.for_text(name));
        return TypeIdent{ .ident_idx = ident_idx };
    }

    // helpers - alias //

    fn mkAlias(self: *Self, name: []const u8, backing_var: Var, args: []const Var, module_idx: base.ModuleIdentity.Idx) std.mem.Allocator.Error!Content {
        return try self.types.mkAlias(try self.mkTypeIdent(name), backing_var, args, module_idx);
    }

    // helpers - rigid var //

    fn mkRigidVar(self: *Self, name: []const u8) std.mem.Allocator.Error!Content {
        const ident_idx = try self.idents.insert(self.gpa, Ident.for_text(name));
        return Self.mkRigidVarFromIdent(ident_idx);
    }

    fn mkRigidVarFromIdent(ident_idx: Ident.Idx) Content {
        return .{ .rigid = Rigid.init(ident_idx) };
    }

    // helpers - tuple //

    fn mkTuple(self: *Self, slice: []const Var) std.mem.Allocator.Error!Content {
        const elems_range = try self.types.appendVars(slice);
        return Content{ .structure = .{ .tuple = .{ .elems = elems_range } } };
    }

    // helpers - records //

    fn mkRecordField(self: *Self, name: []const u8, var_: Var) std.mem.Allocator.Error!RecordField {
        const ident_idx = try self.idents.insert(self.gpa, Ident.for_text(name));
        return Self.mkRecordFieldFromIdent(ident_idx, var_);
    }

    fn mkRecordFieldFromIdent(ident_idx: Ident.Idx, var_: Var) RecordField {
        return RecordField{ .name = ident_idx, .presence = .required(var_) };
    }

    const RecordInfo = struct { record: Record, content: Content };

    fn mkRecord(self: *Self, fields: []const RecordField, ext_var: Var) std.mem.Allocator.Error!RecordInfo {
        const fields_range = try self.types.appendRecordFields(fields);
        const record = Record{ .fields = fields_range, .ext = ext_var };
        return .{ .content = Content{ .structure = .{ .record = record } }, .record = record };
    }

    fn mkRecordClosed(self: *Self, fields: []const RecordField) std.mem.Allocator.Error!RecordInfo {
        const ext_var = try self.types.freshFromContentWithRank(.{ .structure = .empty_record }, .outermost);
        return self.mkRecord(fields, ext_var);
    }

    // helpers - func //

    fn mkFuncPure(self: *Self, args: []const Var, ret: Var) std.mem.Allocator.Error!Content {
        return try self.types.mkFuncPure(args, ret);
    }

    // helpers - tag union //

    const TagUnionInfo = struct { tag_union: TagUnion, content: Content };

    fn mkTag(self: *Self, name: []const u8, args: []const Var) std.mem.Allocator.Error!Tag {
        const ident_idx = try self.idents.insert(self.gpa, Ident.for_text(name));
        return Tag{ .name = ident_idx, .args = try self.types.appendVars(args) };
    }

    fn mkTagUnion(self: *Self, tags: []const Tag, ext_var: Var) std.mem.Allocator.Error!TagUnionInfo {
        const tags_range = try self.types.appendTags(tags);
        const tag_union = TagUnion{ .tags = tags_range, .ext = ext_var };
        return .{ .content = Content{ .structure = .{ .tag_union = tag_union } }, .tag_union = tag_union };
    }

    fn mkTagUnionClosed(self: *Self, tags: []const Tag) std.mem.Allocator.Error!TagUnionInfo {
        const ext_var = try self.types.freshFromContentWithRank(.{ .structure = .empty_tag_union }, .outermost);
        return self.mkTagUnion(tags, ext_var);
    }
};

test "instantiate - annotation tag closure authority belongs to the definition" {
    var env = try TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const original = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    try env.types.markAnnotationTagExt(original);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };
    const use = try instantiator.instantiateVar(original);
    try std.testing.expect(!env.types.resolveVar(use).desc.flags.annotation_tag_ext);
    try std.testing.expect(env.types.resolveVar(original).desc.flags.annotation_tag_ext);

    env.var_map.clearRetainingCapacity();
    instantiator.preserve_annotation_tag_ext = true;
    const faithful_copy = try instantiator.instantiateVar(original);
    try std.testing.expect(faithful_copy != original);
    try std.testing.expect(env.types.resolveVar(faithful_copy).desc.flags.annotation_tag_ext);
}

test "instantiate - rejected nominal positions produce error and unwind partial copies" {
    const Provider = struct {
        fn position(_: *anyopaque, _: types_mod.NominalType, index: u32, _: types_mod.Polarity) std.mem.Allocator.Error!?Instantiator.NominalArgumentPosition {
            return if (index == 1) null else .{ .at = .pos };
        }
    };
    for ([_]Instantiator.PolarityVarBehavior{ .close, .preserve, .resolve_by_polarity }) |behavior| {
        const gpa = std.testing.allocator;
        var env = try TestEnv.init(gpa);
        defer env.deinit();
        const first = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
        const second = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
        const content = try env.types.mkNominal(try env.mkTypeIdent("Rejected"), &.{ first, second }, @fromBackingInt(1), false);
        const original = try env.types.freshFromContentWithRank(content, .generalized);
        var instantiator = Instantiator{
            .store = &env.types,
            .idents = &env.idents,
            .var_map = &env.var_map,
            .rigid_behavior = .fresh_flex,
            .current_rank = .outermost,
            .polarity_var_behavior = behavior,
            .polarity_var_ident = try env.idents.insert(gpa, .for_text(types_mod.polarity_var_text)),
            .nominal_argument_position = .{ .context = &env, .resolve = Provider.position },
        };
        const result = try instantiator.instantiateVar(original);
        try std.testing.expect(env.types.resolveVar(result).desc.content == .err);
        try std.testing.expectEqualDeep(content, env.types.resolveVar(original).desc.content);
        const independent = try instantiator.instantiateVar(first);
        try std.testing.expect(env.types.resolveVar(independent).desc.content == .flex);
    }
}

test "instantiate - effect formula and explicit requirement reuse one structural substitution" {
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();

    const quantified = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    const ret = try env.types.freshFromContentWithRank(.{ .structure = .empty_record }, .outermost);
    const callable = try env.types.freshFromContentWithRank(
        try env.types.mkFuncUnbound(&.{quantified}, ret),
        .outermost,
    );
    const scheme = try env.types.freshFromContentWithRank(
        try env.types.mkFuncUnboundWithEffectDeps(&.{}, ret, &.{callable}),
        .generalized,
    );
    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
    };
    const fresh_scheme = try instantiator.instantiateTypeScheme(scheme);
    const fresh_func = env.types.resolveVar(fresh_scheme).desc.content.structure.fn_unbound;
    const fresh_callable = env.types.sliceVars(fresh_func.effect_deps)[0];
    try std.testing.expect(fresh_callable != callable);
    // Subsequent scheme requirements use the existing substitution even when
    // their callable's original rank would ordinarily require sharing.
    try std.testing.expectEqual(fresh_callable, try instantiator.instantiateVar(callable));
    const fresh_arg = env.types.sliceVars(env.types.resolveVar(fresh_callable).desc.content.structure.fn_unbound.args)[0];
    try std.testing.expect(fresh_arg != quantified);
    try std.testing.expectEqual(ret, env.types.resolveVar(fresh_callable).desc.content.structure.fn_unbound.ret);
}

test "instantiate - markers in a constraint signature get their own choices" {
    // The copy descends into a flex's static-dispatch constraints, so their
    // markers are occurrences the choice walk decides: the signature's
    // result opens and its argument closes.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const marker_ident = try env.idents.insert(gpa, .for_text(types_mod.polarity_var_text));
    const arg_marker = try env.types.freshFromContentWithRank(.{ .rigid = Rigid.init(marker_ident) }, .generalized);
    const ret_marker = try env.types.freshFromContentWithRank(.{ .rigid = Rigid.init(marker_ident) }, .generalized);
    const arg_union = try env.types.freshFromContentWithRank((try env.mkTagUnion(&.{try env.mkTag("B", &.{})}, arg_marker)).content, .generalized);
    const ret_union = try env.types.freshFromContentWithRank((try env.mkTagUnion(&.{try env.mkTag("A", &.{})}, ret_marker)).content, .generalized);
    const method = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{arg_union}, ret_union), .generalized);
    const constraints = try env.types.appendStaticDispatchConstraints(&.{.{
        .fn_name = try env.idents.insert(gpa, Ident.for_text("method")),
        .fn_var = method,
        .origin = .method_call,
    }});
    const source = try env.types.freshFromContentWithRank(.{ .flex = .{ .name = null, .constraints = constraints } }, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
        .polarity_var_behavior = .resolve_by_polarity,
        .polarity_var_ident = marker_ident,
    };
    const copy = try instantiator.instantiateVar(source);
    const copied_constraints = env.types.resolveVar(copy).desc.content.flex.constraints;
    try std.testing.expectEqual(@as(usize, 1), copied_constraints.len());
    const copied_method = env.types.static_dispatch_constraints.items()[@backingInt(copied_constraints.start)].fn_var;
    const func = env.types.resolveVar(copied_method).desc.content.structure.fn_pure;
    const copied_arg = env.types.resolveVar(env.types.getVarAt(func.args, 0)).desc.content.structure.tag_union;
    const copied_ret = env.types.resolveVar(func.ret).desc.content.structure.tag_union;
    try std.testing.expect(env.types.resolveVar(copied_arg.ext).desc.content == .structure);
    try std.testing.expect(env.types.resolveVar(copied_arg.ext).desc.content.structure == .empty_tag_union);
    try std.testing.expect(env.types.resolveVar(copied_ret.ext).desc.content == .flex);
}

test "instantiate - markers in interpolation metadata get their own choices" {
    // The copy descends into an interpolation constraint's parts and item
    // var, so their markers are occurrences the choice walk decides.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const marker_ident = try env.idents.insert(gpa, .for_text(types_mod.polarity_var_text));
    const part_marker = try env.types.freshFromContentWithRank(.{ .rigid = Rigid.init(marker_ident) }, .generalized);
    const item_marker = try env.types.freshFromContentWithRank(.{ .rigid = Rigid.init(marker_ident) }, .generalized);
    const part_union = try env.types.freshFromContentWithRank((try env.mkTagUnion(&.{try env.mkTag("P", &.{})}, part_marker)).content, .generalized);
    const item_union = try env.types.freshFromContentWithRank((try env.mkTagUnion(&.{try env.mkTag("I", &.{})}, item_marker)).content, .generalized);
    const method = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    const region = base.Region{ .start = .{ .offset = 0 }, .end = .{ .offset = 1 } };
    const parts = try env.types.appendInterpolationParts(&.{.{ .var_ = part_union, .region = region }});
    const constraints = try env.types.appendStaticDispatchConstraints(&.{.{
        .fn_name = try env.idents.insert(gpa, Ident.for_text("from_interpolation")),
        .fn_var = method,
        .origin = .{ .from_literal = .interpolation },
        .extra = .ofInterpolation(try env.types.appendInterpolationMetadata(.{
            .expr_region = .some(region),
            .item_var = item_union,
            .interpolated_parts = parts,
            .regions = .this_module,
        })),
    }});
    const source = try env.types.freshFromContentWithRank(.{ .flex = .{ .name = null, .constraints = constraints } }, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
        .polarity_var_behavior = .resolve_by_polarity,
        .polarity_var_ident = marker_ident,
    };
    const copy = try instantiator.instantiateVar(source);
    const copied_constraints = env.types.resolveVar(copy).desc.content.flex.constraints;
    try std.testing.expectEqual(@as(usize, 1), copied_constraints.len());
    const metadata = env.types.getInterpolationMetadata(env.types.static_dispatch_constraints.items()[@backingInt(copied_constraints.start)].interpolationIdx());
    try std.testing.expect(metadata.isPresent());
    const copied_part = env.types.resolveVar(env.types.getInterpolationPartAt(metadata.interpolated_parts, 0).var_).desc.content.structure.tag_union;
    const copied_item = env.types.resolveVar(metadata.item_var).desc.content.structure.tag_union;
    try std.testing.expect(env.types.resolveVar(copied_part.ext).desc.content == .flex);
    try std.testing.expect(env.types.resolveVar(copied_item.ext).desc.content == .flex);
}

test "instantiate - markers reached through a record presence var get their own choices" {
    // The copy visits a kind-carrying field's presence var as well as its
    // type var; a marker in a constraint on that presence var is an
    // occurrence the choice walk decides.
    const gpa = std.testing.allocator;
    var env = try TestEnv.init(gpa);
    defer env.deinit();
    const marker_ident = try env.idents.insert(gpa, .for_text(types_mod.polarity_var_text));
    const ret_marker = try env.types.freshFromContentWithRank(.{ .rigid = Rigid.init(marker_ident) }, .generalized);
    const ret_union = try env.types.freshFromContentWithRank((try env.mkTagUnion(&.{try env.mkTag("A", &.{})}, ret_marker)).content, .generalized);
    const method = try env.types.freshFromContentWithRank(try env.mkFuncPure(&.{}, ret_union), .generalized);
    const constraints = try env.types.appendStaticDispatchConstraints(&.{.{
        .fn_name = try env.idents.insert(gpa, Ident.for_text("method")),
        .fn_var = method,
        .origin = .method_call,
    }});
    const presence = try env.types.freshFromContentWithRank(.{ .flex = .{ .name = null, .constraints = constraints } }, .generalized);
    const field_type = try env.types.freshFromContentWithRank(.{ .flex = Flex.init() }, .generalized);
    const field = RecordField{ .name = try env.idents.insert(gpa, Ident.for_text("x")), .presence = .unknown(presence, field_type) };
    const source = try env.types.freshFromContentWithRank((try env.mkRecordClosed(&.{field})).content, .generalized);

    var instantiator = Instantiator{
        .store = &env.types,
        .idents = &env.idents,
        .var_map = &env.var_map,
        .rigid_behavior = .fresh_flex,
        .current_rank = .outermost,
        .polarity_var_behavior = .resolve_by_polarity,
        .polarity_var_ident = marker_ident,
    };
    const copy = try instantiator.instantiateVar(source);
    const record = env.types.resolveVar(copy).desc.content.structure.record;
    const copied_presence = env.types.getRecordFieldAt(record.fields, 0).presence.presenceVar().?;
    const copied_constraints = env.types.resolveVar(copied_presence).desc.content.flex.constraints;
    try std.testing.expectEqual(@as(usize, 1), copied_constraints.len());
    const copied_method = env.types.static_dispatch_constraints.items()[@backingInt(copied_constraints.start)].fn_var;
    const copied_ret = env.types.resolveVar(env.types.resolveVar(copied_method).desc.content.structure.fn_pure.ret).desc.content.structure.tag_union;
    try std.testing.expect(env.types.resolveVar(copied_ret.ext).desc.content == .flex);
}
