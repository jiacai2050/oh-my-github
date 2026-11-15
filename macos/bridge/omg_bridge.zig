//! C-ABI Export Bridge for Oh My GitHub macOS Client.
//! Connects Zig Core (SQLite, HTTP, Workspace) directly to Swift.
//! Follows TigerStyle coding guidelines.

const std = @import("std");
const stdgo = @import("stdgo");
const omg = @import("omg");
const workspace_mod = @import("workspace");

const assert = std.debug.assert;
const WorkspaceDetector = workspace_mod.WorkspaceDetector;

pub const OMGAsyncCallback = ?*const fn (
    status_code: i32,
    json_payload: [*:0]const u8,
    user_data: ?*anyopaque,
) callconv(.c) void;

pub const ClientContext = struct {
    allocator: std.mem.Allocator,
    threaded_io: *std.Io.Threaded,
    storage: *omg.Storage,
    github_client: omg.GitHubClient,
    workspace: WorkspaceDetector,
    token: [:0]const u8,

    pub fn deinit(self: *ClientContext) void {
        self.storage.deinit();
        self.threaded_io.deinit();
        self.allocator.destroy(self.threaded_io);
        self.allocator.free(self.token);
        self.allocator.free(self.workspace.workspace_root);
        self.allocator.destroy(self);
    }
};

export fn omg_client_create(
    token_c: [*:0]const u8,
    db_path_c: [*:0]const u8,
    workspace_root_c: [*:0]const u8,
) ?*ClientContext {
    const allocator = std.heap.smp_allocator;

    const token = allocator.dupeSentinel(u8, std.mem.span(token_c), 0) catch return null;
    errdefer allocator.free(token);

    const db_path = std.mem.span(db_path_c);
    const workspace_root = allocator.dupe(u8, std.mem.span(workspace_root_c)) catch return null;
    errdefer allocator.free(workspace_root);

    const threaded_io = allocator.create(std.Io.Threaded) catch return null;
    errdefer allocator.destroy(threaded_io);
    threaded_io.* = std.Io.Threaded.init(allocator, .{});

    const io = threaded_io.io();
    const storage = omg.Storage.init(allocator, io, db_path) catch return null;
    errdefer storage.deinit();

    const gh_client = omg.GitHubClient.init(allocator, io, token, 15) catch return null;

    const client = allocator.create(ClientContext) catch return null;
    client.* = .{
        .allocator = allocator,
        .threaded_io = threaded_io,
        .storage = storage,
        .github_client = gh_client,
        .workspace = WorkspaceDetector.init(io, workspace_root),
        .token = token,
    };

    std.log.info("omg_client_create: token_len={d}, db_path={s}, workspace_root={s}", .{ token.len, db_path, workspace_root });

    return client;
}

export fn omg_client_destroy(handle: ?*ClientContext) void {
    if (handle) |client| {
        client.deinit();
    }
}

pub const JsonRepoItem = struct {
    id: i64,
    full_name: []const u8,
    description: []const u8,
    stars: i64,
    language: []const u8,
    is_cloned: bool,
    status: []const u8,
    branch: []const u8,
    local_path: []const u8,
};

export fn omg_query_repos_json(
    handle: ?*ClientContext,
    keyword_c: ?[*:0]const u8,
    lang_c: ?[*:0]const u8,
) ?[*:0]u8 {
    const client = handle orelse return null;

    var arena = std.heap.ArenaAllocator.init(client.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    const keyword: ?[]const u8 = if (keyword_c) |k| std.mem.span(k) else null;
    const lang: ?[]const u8 = if (lang_c) |l| std.mem.span(l) else null;

    const repos = client.storage.queryCreatedRepos(allocator, keyword, lang) catch return null;

    var list: std.ArrayList(JsonRepoItem) = .empty;
    defer list.deinit(allocator);

    for (repos) |repo| {
        const info = client.workspace.inspectRepo(allocator, repo.full_name) catch continue;
        if (list.items.len == 0) {
            std.log.info("inspectRepo: full_name={s}, local_path={s}, len={d}", .{ repo.full_name, info.local_path, info.local_path.len });
        }

        const status_str = switch (info.status) {
            .not_cloned => "not_cloned",
            .clean => "clean",
            .dirty => "dirty",
            .unknown => "unknown",
        };

        const branch_str = info.current_branch orelse "";
        const desc_str = repo.description orelse "";
        const lang_str = repo.language orelse "";

        list.append(allocator, .{
            .id = repo.id,
            .full_name = repo.full_name,
            .description = desc_str,
            .stars = repo.stargazers_count,
            .language = lang_str,
            .is_cloned = info.is_cloned,
            .status = status_str,
            .branch = branch_str,
            .local_path = info.local_path,
        }) catch return null;
    }

    const json_bytes = stdgo.encoding.json.marshal(allocator, list.items) catch return null;

    return std.heap.smp_allocator.dupeSentinel(u8, json_bytes, 0) catch return null;
}

export fn omg_free_string(ptr: ?[*:0]u8) void {
    if (ptr) |p| {
        const slice = std.mem.span(p);
        std.heap.smp_allocator.free(slice);
    }
}

const DummyChannel = struct {
    pub fn print(_: @This(), comptime _: []const u8, _: anytype) !void {}
};

const SyncWorkerPayload = struct {
    client: *ClientContext,
    callback: OMGAsyncCallback,
    user_data: ?*anyopaque,
};

fn syncWorker(payload: *SyncWorkerPayload) void {
    const client = payload.client;
    const allocator = client.allocator;
    defer allocator.destroy(payload);

    std.log.info("syncWorker: starting syncCreatedRepos...", .{});
    var dummy: DummyChannel = .{};
    client.github_client.syncCreatedRepos(client.storage, &dummy) catch |err| {
        std.log.err("syncWorker syncCreatedRepos failed: {s}", .{@errorName(err)});
        if (payload.callback) |cb| {
            cb(1, @errorName(err), payload.user_data);
        }
        return;
    };

    std.log.info("syncWorker: syncCreatedRepos finished successfully", .{});
    if (payload.callback) |cb| {
        cb(0, "{}", payload.user_data);
    }
}

export fn omg_sync_repos_async(
    handle: ?*ClientContext,
    callback: OMGAsyncCallback,
    user_data: ?*anyopaque,
) void {
    const client = handle orelse {
        if (callback) |cb| cb(1, "HandleIsNull", user_data);
        return;
    };
    const payload = client.allocator.create(SyncWorkerPayload) catch {
        if (callback) |cb| cb(1, "OutOfMemory", user_data);
        return;
    };
    payload.* = .{
        .client = client,
        .callback = callback,
        .user_data = user_data,
    };

    const thread = std.Thread.spawn(.{}, syncWorker, .{payload}) catch {
        client.allocator.destroy(payload);
        if (callback) |cb| cb(1, "ThreadSpawnFailed", user_data);
        return;
    };
    thread.detach();
}

const GitWorkerPayload = struct {
    client: *ClientContext,
    full_name: [:0]const u8,
    action: enum { clone, pull },
    callback: OMGAsyncCallback,
    user_data: ?*anyopaque,
};

fn gitWorker(payload: *GitWorkerPayload) void {
    const client = payload.client;
    const allocator = client.allocator;
    defer {
        allocator.free(payload.full_name);
        allocator.destroy(payload);
    }

    const repo_path = client.workspace.getRepoPath(allocator, payload.full_name) catch {
        if (payload.callback) |cb| cb(1, "ResolvePathFailed", payload.user_data);
        return;
    };
    defer allocator.free(repo_path);

    const io = client.threaded_io.io();
    var child = switch (payload.action) {
        .clone => blk: {
            const clone_url = std.fmt.allocPrint(allocator, "https://github.com/{s}.git", .{payload.full_name}) catch {
                if (payload.callback) |cb| cb(1, "OutOfMemory", payload.user_data);
                return;
            };
            defer allocator.free(clone_url);

            // Ensure parent directory exists via pure std.Io
            if (std.fs.path.dirname(repo_path)) |parent_dir| {
                std.Io.Dir.createDirPath(.cwd(), io, parent_dir) catch {};
            }

            const argv = [_][]const u8{
                "/usr/bin/git",
                "clone",
                "--depth=1",
                clone_url,
                repo_path,
            };
            break :blk std.process.spawn(io, .{
                .argv = &argv,
                .stdin = .ignore,
                .stdout = .ignore,
                .stderr = .ignore,
            }) catch {
                if (payload.callback) |cb| cb(1, "SpawnFailed", payload.user_data);
                return;
            };
        },
        .pull => blk: {
            const argv = [_][]const u8{
                "/usr/bin/git",
                "-C",
                repo_path,
                "pull",
                "--ff-only",
            };
            break :blk std.process.spawn(io, .{
                .argv = &argv,
                .stdin = .ignore,
                .stdout = .ignore,
                .stderr = .ignore,
            }) catch {
                if (payload.callback) |cb| cb(1, "SpawnFailed", payload.user_data);
                return;
            };
        },
    };

    const term = child.wait(io) catch {
        if (payload.callback) |cb| cb(1, "WaitFailed", payload.user_data);
        return;
    };

    const exit_code: i32 = switch (term) {
        .exited => |code| @intCast(code),
        else => 1,
    };

    if (payload.callback) |cb| {
        cb(exit_code, "{}", payload.user_data);
    }
}

export fn omg_clone_repo_async(
    handle: ?*ClientContext,
    full_name_c: [*:0]const u8,
    callback: OMGAsyncCallback,
    user_data: ?*anyopaque,
) void {
    const client = handle orelse {
        if (callback) |cb| cb(1, "HandleIsNull", user_data);
        return;
    };
    const full_name = client.allocator.dupeSentinel(u8, std.mem.span(full_name_c), 0) catch {
        if (callback) |cb| cb(1, "OutOfMemory", user_data);
        return;
    };
    errdefer client.allocator.free(full_name);

    const payload = client.allocator.create(GitWorkerPayload) catch {
        client.allocator.free(full_name);
        if (callback) |cb| cb(1, "OutOfMemory", user_data);
        return;
    };
    payload.* = .{
        .client = client,
        .full_name = full_name,
        .action = .clone,
        .callback = callback,
        .user_data = user_data,
    };

    const thread = std.Thread.spawn(.{}, gitWorker, .{payload}) catch {
        client.allocator.free(full_name);
        client.allocator.destroy(payload);
        if (callback) |cb| cb(1, "ThreadSpawnFailed", user_data);
        return;
    };
    thread.detach();
}

export fn omg_pull_repo_async(
    handle: ?*ClientContext,
    full_name_c: [*:0]const u8,
    callback: OMGAsyncCallback,
    user_data: ?*anyopaque,
) void {
    const client = handle orelse {
        if (callback) |cb| cb(1, "HandleIsNull", user_data);
        return;
    };
    const full_name = client.allocator.dupeSentinel(u8, std.mem.span(full_name_c), 0) catch {
        if (callback) |cb| cb(1, "OutOfMemory", user_data);
        return;
    };
    errdefer client.allocator.free(full_name);

    const payload = client.allocator.create(GitWorkerPayload) catch {
        client.allocator.free(full_name);
        if (callback) |cb| cb(1, "OutOfMemory", user_data);
        return;
    };
    payload.* = .{
        .client = client,
        .full_name = full_name,
        .action = .pull,
        .callback = callback,
        .user_data = user_data,
    };

    const thread = std.Thread.spawn(.{}, gitWorker, .{payload}) catch {
        client.allocator.free(full_name);
        client.allocator.destroy(payload);
        if (callback) |cb| cb(1, "ThreadSpawnFailed", user_data);
        return;
    };
    thread.detach();
}
