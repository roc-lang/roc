//! What a module's Boxy object is a function of (design.md "Caching Under
//! `.boxy`"): the module's own source and stored values, and the interfaces
//! of the modules it imports, never their implementations. An edit that
//! leaves a module's interface alone therefore rebuilds only that module's
//! object.
//!
//! An interface has two halves. `Digests.interfaceOf` covers what a module's
//! checked data tells an importer's lowering; it is known once the module's
//! compile-time values are. `Digests.recordExportsDigest` covers the ownership
//! signatures the module's own object solved, known once that object exists.
//! Each folds in the same half of the module's imports, because lowering
//! reads through an import to the modules behind it.

const std = @import("std");
const base = @import("base");
const check = @import("check");
const eval = @import("eval");

const Allocator = std.mem.Allocator;
const Sha256 = base.Sha256;
const CheckedArtifact = check.CheckedArtifact;
const Artifact = CheckedArtifact.CheckedModuleArtifact;
const ConstStore = check.ConstStore;
const canonical = check.CanonicalNames;
const ModuleNames = eval.CompileTimeFinalization.ModuleNames;
const EmbeddedUnits = @import("boxy_embedded_units.zig").Units;

const Key = [32]u8;
const Digest = [32]u8;

/// The digests of the modules of one link, each computed once.
pub const Digests = struct {
    gpa: Allocator,
    io: std.Io,
    names: ModuleNames,
    artifacts: std.AutoHashMapUnmanaged(Key, *const Artifact) = .empty,
    /// Each module of `artifacts`' name under `names`.
    module_names: std.AutoHashMapUnmanaged(Key, [32]u8) = .empty,
    interfaces: std.AutoHashMapUnmanaged(Key, Digest) = .empty,
    exports: std.AutoHashMapUnmanaged(Key, Digest) = .empty,
    /// The hashing of each module's own part of its digests, done ahead of
    /// `interfaceOf` and `objectInput` (`prepare`), which then add only
    /// the imports' digests.
    prepared: std.AutoHashMapUnmanaged(Key, Prepared) = .empty,
    /// The object inputs of the modules whose digests the compiler carries
    /// in its binary (`embedded`), which import nothing; their interfaces
    /// are in `interfaces` from the moment they are added.
    object_inputs: std.AutoHashMapUnmanaged(Key, Digest) = .empty,
    /// The digests the compiler carries in its binary (design.md "Embedded
    /// Units"): a module of the link whose checked artifact and link name
    /// they were computed for takes them instead of hashing itself.
    embedded: EmbeddedUnits = .none,
    /// Guards `interfaces`, `exports` and `prepared`, which the units of a
    /// link read and record from their lanes.
    mutex: Mutex = .init,
    /// Guards `artifacts` and `module_names`, which `add` grows on the
    /// thread owning the digests while units already running read them.
    /// Taken under `mutex` when both are held, never the other way around.
    link_mutex: Mutex = .init,

    /// A mutex on hosts with threads; a freestanding compiler runs every
    /// unit on its one thread.
    const Mutex = if (@import("builtin").os.tag == .freestanding) struct {
        pub const init: @This() = .{};
        pub fn lockUncancelable(_: *@This(), _: std.Io) void {}
        pub fn unlock(_: *@This(), _: std.Io) void {}
    } else std.Io.Mutex;

    /// The part of a module's digests that is a function of the module
    /// alone, as a hasher that has consumed it: what `interfaceOf` hashes
    /// before its imports' interfaces, and what `objectInput` hashes before
    /// its imports' interfaces and exports. Hashing a module's stored
    /// values and public surface is the bulk of either digest's cost, and it
    /// reads only the module, so `prepare` runs for every module of a link
    /// in parallel, off the thread that keys the units.
    pub const Prepared = struct {
        interface: Sha256,
        object_input: Sha256,
    };

    /// The digests of `artifacts`, every module of the link.
    pub fn init(gpa: Allocator, io: std.Io, artifacts: []const *const Artifact, embedded: EmbeddedUnits) Allocator.Error!Digests {
        const views = try gpa.alloc(CheckedArtifact.ImportedModuleView, artifacts.len);
        defer gpa.free(views);
        for (artifacts, views) |artifact, *view| view.* = CheckedArtifact.importedView(artifact);
        var digests: Digests = .{ .gpa = gpa, .io = io, .names = try ModuleNames.fromViews(gpa, views), .embedded = embedded };
        errdefer digests.deinit();
        for (artifacts) |artifact| _ = try digests.add(artifact);
        return digests;
    }

    /// Add `artifact` to the link; false when it is already there. A module
    /// whose digests the compiler carries for its checked artifact and its
    /// name in this link takes them.
    pub fn add(self: *Digests, artifact: *const Artifact) Allocator.Error!bool {
        const name = name: {
            self.link_mutex.lockUncancelable(self.io);
            defer self.link_mutex.unlock(self.io);
            const entry = try self.artifacts.getOrPut(self.gpa, artifact.key.bytes);
            if (entry.found_existing) return false;
            entry.value_ptr.* = artifact;
            const name = self.names.of(&CheckedArtifact.importedView(artifact));
            try self.module_names.put(self.gpa, artifact.key.bytes, name);
            break :name name;
        };
        const embedded = self.embedded.moduleDigests(artifact.key.bytes, name) orelse return true;
        // The compiler's build embeds the digests of modules that import
        // nothing, whose digests are therefore their own part alone.
        std.debug.assert(artifact.direct_import_module_keys.items().len == 0);
        if (base.dev_diagnostics.isSet(.verify_boxy_object_reuse)) {
            var prepared = try self.prepare(artifact);
            if (!std.mem.eql(u8, &prepared.interface.finalResult(), &embedded.interface) or !std.mem.eql(u8, &prepared.object_input.finalResult(), &embedded.object_input)) {
                base.invariant("the embedded digests of module {s} differ from hashing it: they miss an input", .{artifact.moduleEnvConst().module_name});
            }
        }
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        try self.interfaces.put(self.gpa, artifact.key.bytes, embedded.interface);
        try self.object_inputs.put(self.gpa, artifact.key.bytes, embedded.object_input);
        return true;
    }

    pub fn nameOf(self: *Digests, key: Key) [32]u8 {
        self.link_mutex.lockUncancelable(self.io);
        defer self.link_mutex.unlock(self.io);
        return self.module_names.get(key) orelse base.invariant("a module of a link was never added to its digests", .{});
    }

    /// The module of the link imported under `key`.
    fn artifactOf(self: *Digests, key: Key) *const Artifact {
        self.link_mutex.lockUncancelable(self.io);
        defer self.link_mutex.unlock(self.io);
        return self.artifacts.get(key) orelse base.invariant("a module of a link imports a module outside it", .{});
    }

    /// The path debug information gives each module's file
    /// (`base.SourceFileEntry.debugPath`), by the name the link's units know
    /// the module by. The path of a file with no place names its content
    /// identity, as it does in a whole program, and not that name. Allocated
    /// in `arena`.
    pub fn sourcePaths(self: *Digests, arena: Allocator) Allocator.Error!std.AutoHashMapUnmanaged([32]u8, []const u8) {
        self.link_mutex.lockUncancelable(self.io);
        defer self.link_mutex.unlock(self.io);
        var paths: std.AutoHashMapUnmanaged([32]u8, []const u8) = .empty;
        var modules = self.artifacts.iterator();
        while (modules.next()) |module| {
            const artifact = module.value_ptr.*;
            const env = artifact.moduleEnvConst();
            const file: base.SourceFileEntry = .{
                .name = env.module_name,
                .qualified_name = env.qualifiedModuleName(),
                .module_identity = artifact.module_identity.stable_hash,
                .path = env.source_path,
            };
            // Modules of one name have one content, and the coordinator gave
            // those one place.
            try paths.put(arena, self.module_names.get(module.key_ptr.*).?, try file.debugPath(arena));
        }
        return paths;
    }

    pub fn deinit(self: *Digests) void {
        self.names.deinit(self.gpa);
        self.artifacts.deinit(self.gpa);
        self.module_names.deinit(self.gpa);
        self.interfaces.deinit(self.gpa);
        self.exports.deinit(self.gpa);
        self.prepared.deinit(self.gpa);
        self.object_inputs.deinit(self.gpa);
    }

    /// Hash the part of `artifact`'s digests that is a function of the
    /// module alone (`Prepared`), unless a unit did already. Reads only
    /// `artifact` and the link's names outside the mutex, so the units of
    /// a link hash their own parts in parallel.
    pub fn ensurePrepared(self: *Digests, artifact: *const Artifact) Allocator.Error!void {
        self.mutex.lockUncancelable(self.io);
        const known = self.prepared.contains(artifact.key.bytes) or self.object_inputs.contains(artifact.key.bytes);
        self.mutex.unlock(self.io);
        if (known) return;
        const prepared = try self.prepare(artifact);
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        const entry = try self.prepared.getOrPut(self.gpa, artifact.key.bytes);
        if (!entry.found_existing) entry.value_ptr.* = prepared;
    }

    /// Hash the part of `artifact`'s digests that is a function of the
    /// module alone (`Prepared`). Reads only `artifact` and the link's
    /// names, so it runs on any thread while nothing adds to the link.
    fn prepare(self: *Digests, artifact: *const Artifact) Allocator.Error!Prepared {
        var interface = Sha256.init(.{});
        interface.update("roc.boxy.interface.v2");
        interface.update(&self.nameOf(artifact.key.bytes));
        try self.hashPublicSurface(&interface, artifact);
        var object_input = Sha256.init(.{});
        object_input.update("roc.boxy.object_input.v1");
        object_input.update(&artifact.source_hash);
        object_input.update(&self.nameOf(artifact.key.bytes));
        object_input.update(&CheckedArtifact.checkingContextPolicyHash(artifact.checking_context_identity));
        try self.hashStoredValues(&object_input, artifact, .every_root);
        return .{ .interface = interface, .object_input = object_input };
    }

    /// `artifact`'s part of its digests, hashed now when no unit did
    /// (a module with no unit of its own, such as a platform module
    /// lowered at its app's types). Called with the mutex held.
    fn preparedOf(self: *Digests, artifact: *const Artifact) Allocator.Error!Prepared {
        const entry = try self.prepared.getOrPut(self.gpa, artifact.key.bytes);
        if (!entry.found_existing) entry.value_ptr.* = try self.prepare(artifact);
        return entry.value_ptr.*;
    }

    /// The digest of `artifact`'s interface and its imports'. The caller
    /// asks for a module only once its compile-time values are final.
    pub fn interfaceOf(self: *Digests, artifact: *const Artifact) Allocator.Error!Digest {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        return try self.interfaceOfLocked(artifact);
    }

    /// `interfaceOf` with the mutex held.
    fn interfaceOfLocked(self: *Digests, artifact: *const Artifact) Allocator.Error!Digest {
        if (self.interfaces.get(artifact.key.bytes)) |known| return known;
        var hasher = (try self.preparedOf(artifact)).interface;
        for (artifact.direct_import_module_keys.items()) |key| {
            const imported = self.artifactOf(key.bytes);
            hasher.update(&try self.interfaceOfLocked(imported));
        }
        const digest = hasher.finalResult();
        try self.interfaces.put(self.gpa, artifact.key.bytes, digest);
        if (base.dev_diagnostics.isSet(.trace_boxy_digests)) try self.traceInterface(artifact, digest);
        return digest;
    }

    /// Print the digest of each part of `artifact`'s interface, so a trace
    /// of two builds shows which part an edit changed.
    fn traceInterface(self: *Digests, artifact: *const Artifact, digest: Digest) Allocator.Error!void {
        std.debug.print("boxy-work: interface of {s}: {s}", .{ artifact.moduleEnvConst().module_name, &std.fmt.bytesToHex(digest[0..8], .lower) });
        for (std.enums.values(SurfacePart)) |part| {
            var hasher = Sha256.init(.{});
            try self.hashSurfacePart(&hasher, artifact, part);
            std.debug.print(" {s} {s}", .{ @tagName(part), &std.fmt.bytesToHex(hasher.finalResult()[0..8], .lower) });
        }
        std.debug.print("\n", .{});
    }

    const SurfacePart = enum { name, checking, templates, bindings, methods, defaults, nominals, consts, values, imports };

    fn hashSurfacePart(self: *Digests, hasher: *Sha256, artifact: *const Artifact, part: SurfacePart) Allocator.Error!void {
        switch (part) {
            .name => hasher.update(&self.nameOf(artifact.key.bytes)),
            .checking => hasher.update(&artifact.moduleEnvConst().checking_dependency.digest),
            .templates => for (artifact.exported_procedure_templates.templates.items()) |exported| self.hashTemplateRef(hasher, artifact, exported.template),
            .bindings => self.hashBindings(hasher, artifact),
            .methods => try self.hashMethods(hasher, artifact),
            .defaults => hasher.update(std.mem.asBytes(&@as(u32, @intCast(try artifact.bodies().defaultExprCount(self.gpa))))),
            .nominals => try self.hashNominals(hasher, artifact),
            .consts => try self.hashConsts(hasher, artifact),
            .values => try self.hashStoredValues(hasher, artifact, .read_by_importers),
            .imports => for (artifact.direct_import_module_keys.items()) |key| {
                const imported = self.artifactOf(key.bytes);
                hasher.update(&try self.interfaceOfLocked(imported));
            },
        }
    }

    /// Record the exports of `artifact`'s object by `records_digest`, the
    /// `object_cache.exportRecordsDigest` of its export records, which its
    /// cache entry files. The caller records a module only after every
    /// import of it that has an object.
    pub fn recordExportsDigest(self: *Digests, artifact: *const Artifact, records_digest: Digest) Allocator.Error!void {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        var hasher = Sha256.init(.{});
        hasher.update("roc.boxy.exports.v2");
        hasher.update(&records_digest);
        self.hashImportedExports(&hasher, artifact);
        try self.exports.put(self.gpa, artifact.key.bytes, hasher.finalResult());
    }

    /// Take `artifact`'s exports as `other`, digests no unit records to
    /// any more, recorded them.
    pub fn adoptExports(self: *Digests, other: *const Digests, artifact: *const Artifact) Allocator.Error!void {
        const digest = other.exports.get(artifact.key.bytes) orelse return;
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        try self.exports.put(self.gpa, artifact.key.bytes, digest);
    }

    /// What `artifact`'s object is a function of beyond the compilation's
    /// target and policy: the key its cache entry is filed under folds this
    /// in. Every import with an object has recorded its exports.
    pub fn objectInput(self: *Digests, artifact: *const Artifact) Allocator.Error!Digest {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        if (self.object_inputs.get(artifact.key.bytes)) |embedded| return embedded;
        var hasher = (try self.preparedOf(artifact)).object_input;
        for (artifact.direct_import_module_keys.items()) |key| {
            const imported = self.artifactOf(key.bytes);
            hasher.update(&try self.interfaceOfLocked(imported));
        }
        self.hashImportedExports(&hasher, artifact);
        const digest = hasher.finalResult();
        if (base.dev_diagnostics.isSet(.trace_boxy_digests)) try self.traceObjectInput(artifact, digest);
        return digest;
    }

    /// Print the digest of each part of `artifact`'s object input, so a
    /// trace of two builds shows which part an edit changed. Called with
    /// the mutex held.
    fn traceObjectInput(self: *Digests, artifact: *const Artifact, digest: Digest) Allocator.Error!void {
        var values = Sha256.init(.{});
        try self.hashStoredValues(&values, artifact, .every_root);
        var imports = Sha256.init(.{});
        for (artifact.direct_import_module_keys.items()) |key| {
            const imported = self.artifactOf(key.bytes);
            imports.update(&try self.interfaceOfLocked(imported));
        }
        var exports = Sha256.init(.{});
        self.hashImportedExports(&exports, artifact);
        std.debug.print("boxy-work: object input of {s}: {s} source {s} name {s} policy {s} values {s} imports {s} exports {s}\n", .{
            artifact.moduleEnvConst().module_name,
            &std.fmt.bytesToHex(digest[0..8], .lower),
            &std.fmt.bytesToHex(artifact.source_hash[0..8], .lower),
            &std.fmt.bytesToHex(self.nameOf(artifact.key.bytes)[0..8], .lower),
            &std.fmt.bytesToHex(CheckedArtifact.checkingContextPolicyHash(artifact.checking_context_identity)[0..8], .lower),
            &std.fmt.bytesToHex(values.finalResult()[0..8], .lower),
            &std.fmt.bytesToHex(imports.finalResult()[0..8], .lower),
            &std.fmt.bytesToHex(exports.finalResult()[0..8], .lower),
        });
    }

    /// Called with the mutex held.
    fn hashImportedExports(self: *const Digests, hasher: *Sha256, artifact: *const Artifact) void {
        for (artifact.direct_import_module_keys.items()) |key| {
            if (self.exports.get(key.bytes)) |digest| hasher.update(&digest);
        }
    }

    /// Everything of `artifact` lowering an importer reads: the checking
    /// interface (its names, schemes, nominal backings and method bindings),
    /// what checking's commit derives from bodies for callers, the workers
    /// they name, and the stored values they restore.
    fn hashPublicSurface(self: *Digests, hasher: *Sha256, artifact: *const Artifact) Allocator.Error!void {
        hasher.update(&artifact.moduleEnvConst().checking_dependency.digest);
        for (artifact.exported_procedure_templates.templates.items()) |exported| {
            self.hashTemplateRef(hasher, artifact, exported.template);
        }
        self.hashBindings(hasher, artifact);
        try self.hashMethods(hasher, artifact);
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(try artifact.bodies().defaultExprCount(self.gpa)))));
        try self.hashNominals(hasher, artifact);
        try self.hashConsts(hasher, artifact);
        try self.hashStoredValues(hasher, artifact, .read_by_importers);
    }

    fn hashBindings(self: *Digests, hasher: *Sha256, artifact: *const Artifact) void {
        for (artifact.exported_procedure_bindings.bindings.items()) |binding| {
            hashTag(hasher, @tagName(std.meta.activeTag(binding.body)));
            switch (binding.body) {
                .direct_template => |direct| switch (direct.template) {
                    .checked => |ref| self.hashTemplateRef(hasher, artifact, ref),
                    .lifted, .synthetic => hasher.update(&artifact.key.bytes),
                },
                .callable_eval_template, .checked_error => {},
            }
        }
    }

    /// `artifact`'s registered methods, each by its owner (a builtin, or a
    /// nominal type by its name and its position among the module's
    /// declarations sharing that name, as a lowering names it), its method
    /// name, and its target, in an order none of their checked ids decides.
    fn hashMethods(self: *Digests, hasher: *Sha256, artifact: *const Artifact) Allocator.Error!void {
        const entries = artifact.method_registry.entries.items();
        if (entries.len == 0) return;
        const names = &artifact.canonical_names;
        const checked_types = artifact.typesView();
        const declarations = checked_types.nominal_declarations;
        // Each declaration's place among the declarations of its name,
        // then the declarations by key for the owners' lookups.
        const by_name = try self.gpa.alloc(u32, declarations.len);
        defer self.gpa.free(by_name);
        for (by_name, 0..) |*slot, index| slot.* = @intCast(index);
        std.mem.sort(u32, by_name, checked_types, struct {
            fn lessThan(types_view: CheckedArtifact.CheckedTypeStoreView, a: u32, b: u32) bool {
                const name_a = @backingInt(types_view.nominalDeclarationName(types_view.nominal_declarations[a]));
                const name_b = @backingInt(types_view.nominalDeclarationName(types_view.nominal_declarations[b]));
                return name_a < name_b or (name_a == name_b and a < b);
            }
        }.lessThan);
        const Owner = struct { key: canonical.NominalTypeKey, name: canonical.TypeNameId, ordinal: u32 };
        const owners = try self.gpa.alloc(Owner, declarations.len);
        defer self.gpa.free(owners);
        for (by_name, 0..) |index, at| {
            const name = checked_types.nominalDeclarationName(declarations[index]);
            const same = at != 0 and checked_types.nominalDeclarationName(declarations[by_name[at - 1]]) == name;
            owners[at] = .{ .key = declarations[index].nominal, .name = name, .ordinal = if (same) owners[at - 1].ordinal + 1 else 0 };
        }
        const keyOrder = struct {
            fn lessThan(_: void, a: Owner, b: Owner) bool {
                return keyLess(a.key, b.key);
            }
            fn keyLess(a: canonical.NominalTypeKey, b: canonical.NominalTypeKey) bool {
                const module_a = @backingInt(a.module);
                const module_b = @backingInt(b.module);
                return module_a < module_b or (module_a == module_b and a.source_decl < b.source_decl);
            }
            fn order(key: canonical.NominalTypeKey, owner: Owner) std.math.Order {
                if (keyLess(key, owner.key)) return .lt;
                if (keyLess(owner.key, key)) return .gt;
                return .eq;
            }
        };
        std.mem.sort(Owner, owners, {}, keyOrder.lessThan);
        const digests = try self.gpa.alloc([32]u8, entries.len);
        defer self.gpa.free(digests);
        for (entries, digests) |entry, *digest| {
            var entry_hasher = Sha256.init(.{});
            switch (entry.key.owner) {
                .builtin => |builtin| hashTag(&entry_hasher, @tagName(builtin)),
                .nominal => |key| {
                    const found = std.sort.binarySearch(Owner, owners, key, keyOrder.order) orelse
                        base.invariant("a registered method's owner is no nominal declaration of its module", .{});
                    hashBytes(&entry_hasher, names.typeNameText(owners[found].name));
                    entry_hasher.update(std.mem.asBytes(&owners[found].ordinal));
                },
            }
            hashBytes(&entry_hasher, names.methodNameText(entry.key.method));
            if (entry.target) |target| {
                hashTag(&entry_hasher, @tagName(std.meta.activeTag(target.kind)));
                switch (target.kind) {
                    .procedure => |procedure| self.hashTemplateRef(&entry_hasher, artifact, procedure.template),
                    .callable_binding => |binding| hashBytes(&entry_hasher, std.mem.asBytes(&@backingInt(binding.template))),
                    .local_proc, .structural => {},
                }
            } else hashTag(&entry_hasher, "rejected");
            digest.* = entry_hasher.finalResult();
        }
        std.mem.sort([32]u8, digests, {}, struct {
            fn lessThan(_: void, a: [32]u8, b: [32]u8) bool {
                return std.mem.order(u8, &a, &b) == .lt;
            }
        }.lessThan);
        for (digests) |digest| hasher.update(&digest);
    }

    /// The names a lowering gives `artifact`'s nominal declarations: each
    /// is its name and its position among the declarations sharing it
    /// (`types.Converter.declName`), so this hashes each name with the
    /// number of declarations of it, in name order. Where a declaration of
    /// another name lies changes no name.
    fn hashNominals(self: *Digests, hasher: *Sha256, artifact: *const Artifact) Allocator.Error!void {
        const checked_types = artifact.typesView();
        const names = try self.gpa.alloc(canonical.TypeNameId, checked_types.nominal_declarations.len);
        defer self.gpa.free(names);
        for (names, checked_types.nominal_declarations) |*name, declaration| name.* = checked_types.nominalDeclarationName(declaration);
        std.mem.sort(canonical.TypeNameId, names, &artifact.canonical_names, struct {
            fn lessThan(store: *const canonical.CanonicalNameStore, a: canonical.TypeNameId, b: canonical.TypeNameId) bool {
                return std.mem.order(u8, store.typeNameText(a), store.typeNameText(b)) == .lt;
            }
        }.lessThan);
        var at: usize = 0;
        while (at < names.len) {
            var count: u32 = 1;
            while (at + count < names.len and names[at + count] == names[at]) count += 1;
            hashBytes(hasher, artifact.canonical_names.typeNameText(names[at]));
            hasher.update(std.mem.asBytes(&count));
            at += count;
        }
    }

    /// `artifact`'s exposed constants, the only ones another unit reads: an
    /// importer's reference resolves to an exported constant
    /// (`importedConstTemplateForDef`), and a private constant is read only
    /// by its own module's code, whose object holds its value. A function
    /// value compile-time evaluation stored for an exposed constant is read
    /// whatever its template says.
    fn hashConsts(self: *Digests, hasher: *Sha256, artifact: *const Artifact) Allocator.Error!void {
        for (artifact.exported_const_templates.templates.items()) |exported| {
            try self.hashConstTemplate(hasher, artifact, exported.template);
            const root_id = switch (exported.template.owner) {
                .top_level_binding => |top_level| artifact.compile_time_roots.lookupIdByPattern(top_level.pattern) orelse continue,
                .hoisted_root => continue,
            };
            const root = artifact.compile_time_roots.root(root_id);
            if (root.boxy_value != null) try self.hashRootValue(hasher, artifact, root);
        }
    }

    /// The name of `ref`'s worker (its module's link name and the
    /// template's name, `ImportedModuleView.templateName`, never its
    /// position), and the hidden inputs a call to it passes when `artifact`
    /// declares it. An imported template's are part of its own module's
    /// interface.
    fn hashTemplateRef(self: *Digests, hasher: *Sha256, artifact: *const Artifact, ref: canonical.ProcedureTemplateRef) void {
        hasher.update(&self.nameOf(ref.artifact.bytes));
        const own = std.mem.eql(u8, &ref.artifact.bytes, &artifact.key.bytes);
        const owner = if (own) artifact else self.artifactOf(ref.artifact.bytes);
        hashTemplateName(hasher, CheckedArtifact.importedView(owner).templateName(ref.template));
        if (!own) return;
        const templates = &artifact.checked_procedure_templates;
        const template = templates.templates.items()[@backingInt(ref.template)];
        hasher.update(std.mem.asBytes(&template.scheme_vars.len));
        // An importer's worker for the template takes a hidden input per
        // closed row node.
        hasher.update(std.mem.asBytes(&template.closed_row_nodes.len));
        for (templates.evidence_params_pool.items()[template.evidence_params.start..][0..template.evidence_params.len]) |param| {
            hashBytes(hasher, artifact.canonical_names.methodNameText(param.method));
            const slot = param.slot.get();
            hasher.update(&.{@intFromBool(slot != null)});
            if (slot) |present| hasher.update(std.mem.asBytes(&present));
        }
        hasher.update(std.mem.asBytes(&@as(u32, @intCast(templates.templateLiteralRequirements(&template).len))));
    }

    /// How an importer reads a constant: the value stored for it, or the
    /// entry procedure of one compile-time evaluation did not store.
    fn hashConstTemplate(self: *Digests, hasher: *Sha256, artifact: *const Artifact, template: CheckedArtifact.ConstTemplate) Allocator.Error!void {
        hashTag(hasher, @tagName(std.meta.activeTag(template.state)));
        switch (template.state) {
            .eval_template => |eval_template| self.hashTemplateRef(hasher, artifact, eval_template.entry_template),
            .stored_const => {
                const root = switch (template.owner) {
                    .hoisted_root => |hoisted| (artifact.hoisted_constants.lookupByRoot(hoisted.root) orelse return).root,
                    .top_level_binding => |top_level| artifact.compile_time_roots.lookupIdByPattern(top_level.pattern) orelse return,
                };
                try self.hashRootValue(hasher, artifact, artifact.compile_time_roots.root(root));
            },
            .reserved, .unimplemented => {},
        }
    }

    /// `read_by_importers` names the roots an importer restores whatever
    /// their constant template says: callable bindings, whose stored
    /// function values a method bound to one or an exposed binding restores
    /// (design.md "Stored Function Values"), and polymorphic constant
    /// instances, which an importer deriving an instance from its types
    /// restores from whichever module holds it (design.md "Polymorphic
    /// Constants"). An exposed constant's stored function value is in
    /// `hashConsts`.
    const RootScope = enum { every_root, read_by_importers };

    /// The values of `artifact`'s compile-time roots in `scope`. A module's
    /// own object stores all of them.
    fn hashStoredValues(self: *Digests, hasher: *Sha256, artifact: *const Artifact, scope: RootScope) Allocator.Error!void {
        for (artifact.compile_time_roots.roots.items()) |root| {
            switch (scope) {
                .every_root => {},
                .read_by_importers => switch (root.kind) {
                    .callable_binding => {},
                    .literal_argument => {
                        const argument = root.literal_argument orelse base.invariant("a literal argument root records no literal argument", .{});
                        if (argument.site.kind != .constant_instance or argument.sealed) continue;
                    },
                    .constant, .hoisted_constant, .hoisted_validation, .expect, .numeral_conversion, .quote_conversion, .interpolation_conversion, .repl_expr => continue,
                },
            }
            try self.hashRootValue(hasher, artifact, root);
        }
    }

    fn hashRootValue(self: *Digests, hasher: *Sha256, artifact: *const Artifact, root: CheckedArtifact.CompileTimeRoot) Allocator.Error!void {
        const context: ValueContext = .{ .digests = self, .artifact = artifact };
        const payload = root.payloadFor(.boxy);
        hashTag(hasher, @tagName(std.meta.activeTag(payload)));
        switch (payload) {
            // A value that is data alone names itself by the digest its
            // image was stored with, which nothing recomputes.
            .const_node => |node| if (artifact.const_store.imageOf(node)) |image| {
                hashTag(hasher, "image");
                hasher.update(&artifact.const_store.image(image).digest);
            } else try artifact.const_store.hashGraph(self.gpa, node, hasher, context),
            .fn_value => |id| hasher.update(&context.fnValueDigest(id)),
            .pending, .unevaluated, .discarded, .expect, .runtime => {},
        }
    }
};

/// How `ConstStore.hashGraph` names what a value refers to outside itself.
const ValueContext = struct {
    digests: *Digests,
    artifact: *const Artifact,

    pub fn moduleDigest(self: ValueContext, module: check.CheckedArtifact.CheckedModuleDigest) Digest {
        return self.digests.nameOf(module.bytes);
    }

    /// A stored function's evidence names types by canonical key, which
    /// names their modules by content, so a function value changes with its
    /// own module's key.
    pub fn fnValueDigest(self: ValueContext, _: ConstStore.ConstFnId) Digest {
        return self.artifact.key.bytes;
    }
};

fn hashTemplateName(hasher: *Sha256, name: CheckedArtifact.TemplateName) void {
    hashTag(hasher, @tagName(std.meta.activeTag(name)));
    switch (name) {
        .definition, .constant => |named| {
            hashBytes(hasher, named.text);
            hasher.update(std.mem.asBytes(&named.shadow));
        },
        .position => |index| hasher.update(std.mem.asBytes(&index)),
    }
}

fn hashTag(hasher: *Sha256, tag: []const u8) void {
    hasher.update(tag);
    hasher.update(&[_]u8{0});
}

fn hashBytes(hasher: *Sha256, bytes: []const u8) void {
    hasher.update(std.mem.asBytes(&@as(u32, @intCast(bytes.len))));
    hasher.update(bytes);
}
