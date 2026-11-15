//! Oh My GitHub dynamic module for Emacs, written in pure Zig.
//! Follows TigerStyle coding guidelines (Safety > Performance > Developer Experience).
//! Powered by zig-emacs and stdgo.

const std = @import("std");
const emacs = @import("emacs");
const stdgo = @import("stdgo");
const assert = std.debug.assert;
const omg = @import("omg");

comptime {
    emacs.moduleInit(@This());
}

var gpa_instance: std.heap.SafeAllocator = .init(std.heap.page_allocator, .{});

fn getAllocator() std.mem.Allocator {
    return switch (@import("builtin").mode) {
        .Debug, .ReleaseSafe => gpa_instance.allocator(),
        .ReleaseFast, .ReleaseSmall => std.heap.smp_allocator,
    };
}

var global_threaded_io: ?*std.Io.Threaded = null;
var global_context: ?*omg.Context = null;
var active_workers = std.atomic.Value(usize).init(0);

fn waitWorkers() void {
    var tries: usize = 0;
    const ts = std.c.timespec{ .sec = 0, .nsec = 100 * std.time.ns_per_ms };
    while (active_workers.load(.seq_cst) > 0 and tries < 50) : (tries += 1) {
        _ = std.c.nanosleep(&ts, null);
    }
}

fn extractOptionalString(env: emacs.Env, allocator: std.mem.Allocator, val: emacs.Value) !?[:0]const u8 {
    if (env.isNil(val)) return null;
    return try env.extractString(allocator, val);
}

fn getContext() !*omg.Context {
    return global_context orelse error.NotSetup;
}

fn textButton(env: emacs.Env, label: []const u8, help_echo: []const u8) !emacs.Value {
    const property_list = try env.list(.{
        env.intern("face"),      env.nil,
        env.intern("help-echo"), help_echo,
    });
    return env.cons(env.makeString(label), property_list);
}

fn humanSize(allocator: std.mem.Allocator, size_bytes: i64) ![]const u8 {
    assert(size_bytes >= 0);

    const units = [_][]const u8{ "B", "KB", "MB", "GB" };
    var dimension: f64 = @floatFromInt(size_bytes);
    var order_index: usize = 0;
    while (dimension >= 1024.0 and order_index < units.len - 1) {
        order_index += 1;
        dimension /= 1024.0;
    }
    return std.fmt.allocPrint(
        allocator,
        "{d:.1}{s}",
        .{ dimension, units[order_index] },
    );
}

fn formatTimeLocal(env: emacs.Env, iso8601: []const u8) !emacs.Value {
    if (iso8601.len == 0) return env.makeString("");

    const iso_value = env.makeString(iso8601);
    const parsed_time = env.funcall("parse-iso8601-time-string", &.{iso_value}) catch {
        return iso_value;
    };
    return env.funcall("format-time-string", &.{
        env.makeString("%Y-%m-%d %T"),
        parsed_time,
    }) catch {
        return iso_value;
    };
}

fn omgDynSetup(
    env: emacs.Env,
    path_val: emacs.Value,
    token_val: emacs.Value,
    timeout_val: emacs.Value,
) !emacs.Value {
    const allocator = getAllocator();
    if (global_context) |ctx| {
        waitWorkers();
        ctx.deinit();
        global_context = null;
    }
    if (global_threaded_io) |t_io| {
        t_io.deinit();
        allocator.destroy(t_io);
        global_threaded_io = null;
    }

    const db_path = try env.extractString(allocator, path_val);
    defer allocator.free(db_path);

    const token = try extractOptionalString(env, allocator, token_val);
    defer {
        if (token) |tok| allocator.free(tok);
    }

    const timeout_sec: i32 = @intCast(env.extractInteger(timeout_val));

    const t_io = try allocator.create(std.Io.Threaded);
    errdefer allocator.destroy(t_io);
    t_io.* = std.Io.Threaded.init(allocator, .{});
    global_threaded_io = t_io;

    const io = t_io.io();
    global_context = omg.Context.init(
        allocator,
        io,
        db_path,
        token,
        timeout_sec,
    ) catch |err| {
        return env.reportError("Failed to setup omg context: ", err);
    };

    return env.t;
}

fn omgDynTeardown(env: emacs.Env) emacs.Value {
    const allocator = getAllocator();
    if (global_context) |ctx| {
        waitWorkers();
        ctx.deinit();
        global_context = null;
    }
    if (global_threaded_io) |t_io| {
        t_io.deinit();
        allocator.destroy(t_io);
        global_threaded_io = null;
        return env.t;
    }
    return env.nil;
}

const SyncWorker = struct {
    context: *omg.Context,
    channel: emacs.Channel,

    fn run(self: *SyncWorker) void {
        defer {
            _ = active_workers.fetchSub(1, .seq_cst);
            var active_channel = self.channel;
            active_channel.deinit() catch |err| {
                std.log.warn("Channel close failed: {s}", .{@errorName(err)});
            };
            self.context.allocator.destroy(self);
        }
        self.context.syncAll(&self.channel) catch |err| {
            self.channel.print("Sync failed: {s}\n\n", .{@errorName(err)}) catch |write_err| {
                std.log.warn("Channel write failed: {s}", .{@errorName(write_err)});
            };
        };
    }
};

fn omgDynSync(env: emacs.Env, proc_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    if (ctx.is_syncing.load(.seq_cst)) {
        return env.reportError("Sync is in progress. Wait a moment... ", error.SyncInProgress);
    }

    var channel = try env.openChannel(proc_val);
    var channel_transferred = false;
    defer if (!channel_transferred) channel.deinit() catch {};

    const worker = try ctx.allocator.create(SyncWorker);
    errdefer ctx.allocator.destroy(worker);
    worker.* = .{
        .context = ctx,
        .channel = channel,
    };

    _ = active_workers.fetchAdd(1, .seq_cst);
    errdefer _ = active_workers.fetchSub(1, .seq_cst);

    const worker_thread = try std.Thread.spawn(.{}, SyncWorker.run, .{worker});
    worker_thread.detach();
    channel_transferred = true;

    return env.t;
}

fn omgDynWhoami(env: emacs.Env, username_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const username = try extractOptionalString(env, allocator, username_val);

    const user = ctx.client.whoami(username) catch |err| {
        return env.reportError("Failed to fetch user info: ", err);
    };

    return env.list(.{
        env.intern("login"),         user.login,
        env.intern("id"),            user.id,
        env.intern("name"),          user.name orelse "",
        env.intern("company"),       user.company orelse "",
        env.intern("blog"),          user.blog orelse "",
        env.intern("location"),      user.location orelse "",
        env.intern("email"),         user.email orelse "",
        env.intern("hireable"),      @as(i64, if (user.hireable) 1 else 0),
        env.intern("public-repos"),  user.public_repos,
        env.intern("public-gists"),  user.public_gists,
        env.intern("private-repos"), user.private_repos,
        env.intern("private-gists"), user.private_gists,
        env.intern("followers"),     user.followers,
        env.intern("following"),     user.following,
        env.intern("created-at"),    user.created_at,
        env.intern("disk-usage"),    user.disk_usage_bytes,
    });
}

fn buildRepoRow(
    env: emacs.Env,
    allocator: std.mem.Allocator,
    repo: omg.Repo,
    time_string: []const u8,
    is_starred: bool,
) !emacs.Value {
    const readable_size = try humanSize(allocator, repo.size_bytes);
    const help_echo = try std.fmt.allocPrint(
        allocator,
        "{s}\n\nLanguage:{s}\nStars:{d}\nForks:{d}\nSize:{s}\n{s}:{s}",
        .{
            repo.full_name,
            repo.language orelse "",
            repo.stargazers_count,
            repo.forks_count,
            readable_size,
            if (is_starred) "StarredAt" else "CreatedAt",
            time_string,
        },
    );

    const name_button = try textButton(env, repo.full_name, help_echo);
    const row_vector = try env.vector(.{
        name_button,
        repo.language orelse "",
        repo.description orelse "",
    });

    var id_buf: [32]u8 = undefined;
    const repo_id_str = std.fmt.bufPrint(&id_buf, "{d}", .{repo.id}) catch unreachable;
    return env.list(.{ repo_id_str, row_vector });
}

fn omgDynQueryCreatedRepos(
    env: emacs.Env,
    keyword_val: emacs.Value,
    language_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const keyword = try extractOptionalString(env, allocator, keyword_val);
    const language = try extractOptionalString(env, allocator, language_val);

    const repos = ctx.storage.queryCreatedRepos(allocator, keyword, language) catch |err| {
        return env.reportError("Query created repos failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, repos.len);
    for (repos, 0..) |repo, i| {
        const row = try buildRepoRow(env, allocator, repo, repo.created_at, false);
        vector.set(i, row);
    }
    return vector.value;
}

fn omgDynQueryStarredRepos(
    env: emacs.Env,
    keyword_val: emacs.Value,
    language_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const keyword = try extractOptionalString(env, allocator, keyword_val);
    const language = try extractOptionalString(env, allocator, language_val);

    const stars = ctx.storage.queryStarredRepos(allocator, keyword, language) catch |err| {
        return env.reportError("Query starred repos failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, stars.len);
    for (stars, 0..) |star, i| {
        const row = try buildRepoRow(env, allocator, star.repo, star.starred_at, true);
        vector.set(i, row);
    }
    return vector.value;
}

fn queryGistsCommon(env: emacs.Env, is_starred: bool) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const gists = ctx.storage.queryGists(allocator, is_starred) catch |err| {
        return env.reportError("Query gists failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, gists.len);
    for (gists, 0..) |gist, i| {
        const readable_size = try humanSize(allocator, gist.size_bytes);

        const file_button_props = try env.list(.{
            env.intern("face"),      env.nil,
            env.intern("raw-url"),   gist.raw_url,
            env.intern("language"),  gist.language,
            env.intern("help-echo"), readable_size,
        });
        const file_button = try env.cons(
            env.makeString(gist.filename),
            file_button_props,
        );

        const row_vector = try env.vector(.{
            gist.created_at,
            file_button,
            gist.description orelse "",
        });

        const row_list = try env.list(.{ gist.id, row_vector });
        vector.set(i, row_list);
    }
    return vector.value;
}

fn omgDynQueryCreatedGists(env: emacs.Env) !emacs.Value {
    return queryGistsCommon(env, false);
}

fn omgDynQueryStarredGists(env: emacs.Env) !emacs.Value {
    return queryGistsCommon(env, true);
}

fn omgDynStarRepo(env: emacs.Env, full_name_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const full_name = try env.extractString(allocator, full_name_val);

    ctx.client.starRepo(full_name) catch |err| {
        return env.reportError("Star repo failed: ", err);
    };
    return env.t;
}

fn omgDynUnstarRepo(env: emacs.Env, repo_id_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    var full_name: ?[]const u8 = null;
    if (env.isInteger(repo_id_val)) {
        const id = env.extractInteger(repo_id_val);
        full_name = try ctx.storage.getRepoFullName(allocator, id);
        try ctx.storage.deleteStarredRepo(id);
    } else {
        full_name = try env.extractString(allocator, repo_id_val);
    }

    if (full_name) |name| {
        if (name.len > 0) {
            ctx.client.unstarRepo(name) catch |err| {
                return env.reportError("Unstar repo failed: ", err);
            };
        }
    }
    return env.t;
}

fn omgDynDeleteGist(env: emacs.Env, gist_id_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const gist_id = try env.extractString(allocator, gist_id_val);

    ctx.client.deleteGist(gist_id) catch |err| {
        return env.reportError("Delete gist failed: ", err);
    };
    ctx.storage.deleteGist(gist_id) catch |err| {
        return env.reportError("Delete local gist record failed: ", err);
    };
    return env.t;
}

fn omgDynUnstarGist(env: emacs.Env, gist_id_val: emacs.Value) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const gist_id = try env.extractString(allocator, gist_id_val);

    ctx.client.unstarGist(gist_id) catch |err| {
        return env.reportError("Unstar gist failed: ", err);
    };
    ctx.storage.unstarGist(gist_id) catch |err| {
        return env.reportError("Delete local starred gist record failed: ", err);
    };
    return env.t;
}

fn omgDynQueryCommits(
    env: emacs.Env,
    repo_val: emacs.Value,
    limit_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const full_name = try env.extractString(allocator, repo_val);

    const limit_count: i32 = if (env.isInteger(limit_val))
        @intCast(env.extractInteger(limit_val))
    else
        30;

    const commits = ctx.client.queryCommits(allocator, full_name, limit_count) catch |err| {
        return env.reportError("Query commits failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, commits.len);
    for (commits, 0..) |commit, i| {
        var id_buf: [16]u8 = undefined;
        const id_string = std.fmt.bufPrint(&id_buf, "{d}", .{i}) catch unreachable;

        const short_sha = commit.sha[0..@min(7, commit.sha.len)];
        const first_line = if (std.mem.indexOfScalar(u8, commit.message, '\n')) |nl|
            commit.message[0..nl]
        else
            commit.message;

        const message_button = try textButton(env, first_line, commit.message);
        const time_val = try formatTimeLocal(env, commit.date);

        const row_vector = try env.vector(.{
            short_sha,
            message_button,
            commit.author,
            time_val,
        });

        const row_list = try env.list(.{ id_string, row_vector });
        vector.set(i, row_list);
    }

    return vector.value;
}

fn omgDynQueryReleases(
    env: emacs.Env,
    repo_val: emacs.Value,
    limit_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const full_name = try env.extractString(allocator, repo_val);

    const limit_count: i32 = if (env.isInteger(limit_val))
        @intCast(env.extractInteger(limit_val))
    else
        30;

    const releases = ctx.client.queryReleases(allocator, full_name, limit_count) catch |err| {
        return env.reportError("Query releases failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, releases.len);
    for (releases, 0..) |release, i| {
        var id_buf: [32]u8 = undefined;
        const id_string = std.fmt.bufPrint(&id_buf, "{d}", .{release.id}) catch unreachable;

        const release_name = if (release.name) |n|
            if (n.len > 0) n else release.tag_name
        else
            release.tag_name;

        const asset_vector = try emacs.Vector.createEmpty(env, release.assets.len);
        for (release.assets, 0..) |asset, j| {
            const readable_size = try humanSize(allocator, asset.size_bytes);

            const asset_button = try env.cons(
                env.makeString(asset.name),
                try env.list(.{
                    env.intern("face"),    env.nil,
                    env.intern("raw-url"), asset.download_url,
                }),
            );

            var count_buf: [32]u8 = undefined;
            const count_str = std.fmt.bufPrint(&count_buf, "{d}", .{asset.download_count}) catch unreachable;

            const asset_row_vector = try env.vector(.{
                asset_button,
                readable_size,
                count_str,
            });
            const asset_row = try env.list(.{
                asset.name,
                asset_row_vector,
            });
            asset_vector.set(j, asset_row);
        }

        const name_button = try env.cons(
            env.makeString(release_name),
            try env.list(.{
                env.intern("face"),         env.nil,
                env.intern("help-echo"),    release.body orelse "",
                env.intern("asset-length"), @as(i64, @intCast(release.assets.len)),
                env.intern("asset-files"),  asset_vector.value,
            }),
        );
        const time_val = try formatTimeLocal(env, release.published_at);

        const row_vector = try env.vector(.{
            time_val,
            name_button,
            release.login,
            release.tag_name,
            if (release.is_draft) "true" else "false",
            if (release.is_prerelease) "true" else "false",
        });

        const row_list = try env.list(.{ id_string, row_vector });
        vector.set(i, row_list);
    }

    return vector.value;
}

const DownloadWorker = struct {
    client: omg.GitHubClient,
    url: [:0]const u8,
    destination: [:0]const u8,
    channel: emacs.Channel,

    fn run(self: *DownloadWorker) void {
        defer {
            _ = active_workers.fetchSub(1, .seq_cst);
            self.client.allocator.free(self.url);
            self.client.allocator.free(self.destination);
            var active_channel = self.channel;
            active_channel.deinit() catch |err| {
                std.log.warn("Channel close failed: {s}", .{@errorName(err)});
            };
            self.client.allocator.destroy(self);
        }
        self.client.download(self.url, self.destination, &self.channel) catch |err| {
            self.channel.print("Download failed: {s}\n\n", .{@errorName(err)}) catch |write_err| {
                std.log.warn("Channel write failed: {s}", .{@errorName(write_err)});
            };
        };
    }
};

fn omgDynDownload(
    env: emacs.Env,
    proc_val: emacs.Value,
    url_val: emacs.Value,
    dest_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    const allocator = getAllocator();

    var channel = try env.openChannel(proc_val);
    var channel_transferred = false;
    defer if (!channel_transferred) channel.deinit() catch {};

    const url = try env.extractString(allocator, url_val);
    errdefer allocator.free(url);

    const destination = try env.extractString(allocator, dest_val);
    errdefer allocator.free(destination);

    const worker = try allocator.create(DownloadWorker);
    errdefer allocator.destroy(worker);
    worker.* = .{
        .client = ctx.client,
        .url = url,
        .destination = destination,
        .channel = channel,
    };

    _ = active_workers.fetchAdd(1, .seq_cst);
    errdefer _ = active_workers.fetchSub(1, .seq_cst);

    const worker_thread = try std.Thread.spawn(.{}, DownloadWorker.run, .{worker});
    worker_thread.detach();
    channel_transferred = true;

    return env.t;
}

fn omgDynQueryTrendings(
    env: emacs.Env,
    spoken_lang_val: emacs.Value,
    lang_val: emacs.Value,
    since_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const spoken_language = try extractOptionalString(env, allocator, spoken_lang_val);
    const language = try extractOptionalString(env, allocator, lang_val);
    const since = try extractOptionalString(env, allocator, since_val);

    const trendings = ctx.client.queryTrending(
        allocator,
        spoken_language,
        language,
        since,
    ) catch |err| {
        return env.reportError("Query trending failed: ", err);
    };

    const vector = try emacs.Vector.createEmpty(env, trendings.len);
    for (trendings, 0..) |item, i| {
        var id_buf: [16]u8 = undefined;
        const id_string = std.fmt.bufPrint(&id_buf, "{d}", .{i}) catch unreachable;

        const button = try textButton(env, item.full_name, item.full_name);
        const row_vector = try env.vector(.{
            button,
            item.stargazers_count,
            item.description orelse "",
        });

        const row = try env.list(.{ id_string, row_vector });
        vector.set(i, row);
    }

    return vector.value;
}

fn omgDynCreatePull(
    env: emacs.Env,
    title_val: emacs.Value,
    target_repo_val: emacs.Value,
    target_branch_val: emacs.Value,
    source_head_val: emacs.Value,
    draft_val: emacs.Value,
    body_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const title = try env.extractString(allocator, title_val);
    const target_repo = try env.extractString(allocator, target_repo_val);
    const target_branch = try env.extractString(allocator, target_branch_val);
    const source_head = try env.extractString(allocator, source_head_val);
    const body = try env.extractString(allocator, body_val);

    const is_draft = if (env.isInteger(draft_val)) env.extractInteger(draft_val) != 0 else false;

    const pull = ctx.client.createPull(
        target_repo,
        title,
        body,
        source_head,
        target_branch,
        is_draft,
    ) catch |err| {
        return env.reportError("Create pull failed: ", err);
    };

    return env.list(.{
        env.intern("number"),    pull.number,
        env.intern("commits"),   pull.commits,
        env.intern("additions"), pull.additions,
        env.intern("deletions"), pull.deletions,
    });
}

fn omgDynCreateDiscussion(
    env: emacs.Env,
    repo_id_val: emacs.Value,
    category_id_val: emacs.Value,
    title_val: emacs.Value,
    body_val: emacs.Value,
) !emacs.Value {
    const ctx = try getContext();
    var arena = env.arena(getAllocator());
    defer arena.deinit();
    const allocator = arena.allocator();

    const repo_id = try env.extractString(allocator, repo_id_val);
    const category_id = try env.extractString(allocator, category_id_val);
    const title = try env.extractString(allocator, title_val);
    const body = try env.extractString(allocator, body_val);

    const discussion = ctx.client.createDiscussion(
        allocator,
        repo_id,
        category_id,
        title,
        body,
    ) catch |err| {
        return env.reportError("Create discussion failed: ", err);
    };

    return env.list(.{
        env.intern("id"),  discussion.id,
        env.intern("url"), discussion.url,
    });
}

pub fn init(env: emacs.Env) c_int {
    env.makeFunction("omg-dyn-setup", omgDynSetup, .{
        .doc_string = "Initialize omg-dyn",
    }) catch return 1;
    env.makeFunction("omg-dyn-teardown", omgDynTeardown, .{
        .doc_string = "Teardown omg-dyn",
    }) catch return 1;
    env.makeFunction("omg-dyn-sync", omgDynSync, .{
        .doc_string = "Sync Github repositories/gists to local database",
    }) catch return 1;
    env.makeFunction("omg-dyn-whoami", omgDynWhoami, .{
        .doc_string = "Fetch user information",
        .min_args = 0,
        .max_args = 1,
    }) catch return 1;
    env.makeFunction("omg-dyn-query-starred-repos", omgDynQueryStarredRepos, .{
        .doc_string = "Query starred repos",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-created-repos", omgDynQueryCreatedRepos, .{
        .doc_string = "Query created repos",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-starred-gists", omgDynQueryStarredGists, .{
        .doc_string = "Query starred gists",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-created-gists", omgDynQueryCreatedGists, .{
        .doc_string = "Query created gists",
    }) catch return 1;
    env.makeFunction("omg-dyn-unstar-repo", omgDynUnstarRepo, .{
        .doc_string = "Unstar repository",
    }) catch return 1;
    env.makeFunction("omg-dyn-star-repo", omgDynStarRepo, .{
        .doc_string = "Star repository",
    }) catch return 1;
    env.makeFunction("omg-dyn-delete-gist", omgDynDeleteGist, .{
        .doc_string = "Delete gist",
    }) catch return 1;
    env.makeFunction("omg-dyn-unstar-gist", omgDynUnstarGist, .{
        .doc_string = "Unstar gist",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-commits", omgDynQueryCommits, .{
        .doc_string = "Query commits of a repository",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-releases", omgDynQueryReleases, .{
        .doc_string = "Query releases of a repository",
    }) catch return 1;
    env.makeFunction("omg-dyn-download", omgDynDownload, .{
        .doc_string = "Download asset file in background",
    }) catch return 1;
    env.makeFunction("omg-dyn-query-trendings", omgDynQueryTrendings, .{
        .doc_string = "Query GitHub trendings",
    }) catch return 1;
    env.makeFunction("omg-dyn-create-pull", omgDynCreatePull, .{
        .doc_string = "Create GitHub pull request",
    }) catch return 1;
    env.makeFunction("omg-dyn-create-discussion", omgDynCreateDiscussion, .{
        .doc_string = "Create GitHub discussion",
    }) catch return 1;

    const provide_result = env.funcall("provide", &.{env.intern("omg-dyn")}) catch return 1;
    assert(env.eq(provide_result, env.intern("omg-dyn")));

    return 0;
}
