const std = @import("std");

pub fn build(b: *std.Build) void {
    const target = b.standardTargetOptions(.{});
    const optimize = b.standardOptimizeOption(.{});

    const stdgo_dep = b.dependency("stdgo", .{
        .target = target,
        .optimize = optimize,
        .sqlite = true,
    });
    const stdgo_mod = stdgo_dep.module("stdgo");

    const emacs_dep = b.dependency("emacs", .{
        .target = target,
        .optimize = optimize,
    });
    const emacs_mod = emacs_dep.module("emacs");

    const core_mod = b.createModule(.{
        .root_source_file = b.path("core/omg.zig"),
        .target = target,
        .optimize = optimize,
        .imports = &.{
            .{ .name = "stdgo", .module = stdgo_mod },
        },
    });

    const dyn_lib = b.addLibrary(.{
        .linkage = .dynamic,
        .name = "omg-dyn",
        .root_module = b.createModule(.{
            .root_source_file = b.path("emacs/main.zig"),
            .target = target,
            .optimize = optimize,
            .pic = true,
            .link_libc = true,
            .imports = &.{
                .{ .name = "emacs", .module = emacs_mod },
                .{ .name = "omg", .module = core_mod },
                .{ .name = "stdgo", .module = stdgo_mod },
            },
        }),
    });
    b.installArtifact(dyn_lib);

    const workspace_mod = b.createModule(.{
        .root_source_file = b.path("core/workspace.zig"),
        .target = target,
        .optimize = optimize,
    });

    // Native C-ABI bridge library for macOS Swift client
    const bridge_lib = b.addLibrary(.{
        .linkage = .static,
        .name = "omgbridge",
        .root_module = b.createModule(.{
            .root_source_file = b.path("macos/bridge/omg_bridge.zig"),
            .target = target,
            .optimize = optimize,
            .link_libc = true,
            .imports = &.{
                .{ .name = "omg", .module = core_mod },
                .{ .name = "stdgo", .module = stdgo_mod },
                .{ .name = "workspace", .module = workspace_mod },
            },
        }),
    });
    bridge_lib.bundle_compiler_rt = true;
    b.installArtifact(bridge_lib);
}
