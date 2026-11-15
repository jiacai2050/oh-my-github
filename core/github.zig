//! GitHub API client implementation in pure Zig.
//! Follows TigerStyle coding guidelines (Safety > Performance > Developer Experience).
//! Powered by stdgo (net/http, encoding/json).

const std = @import("std");
const stdgo = @import("stdgo");
const assert = std.debug.assert;
const http = stdgo.net.http;
const json = stdgo.encoding.json;
const types = @import("types.zig");

const User = types.User;
const Commit = types.Commit;
const Release = types.Release;
const ReleaseAsset = types.ReleaseAsset;
const TrendingRepo = types.TrendingRepo;
const Pull = types.Pull;
const Discussion = types.Discussion;
const Storage = @import("omg.zig").Storage;

/// Maximum number of paginated API requests permitted per sync session to avoid infinite loops.
pub const PAGE_COUNT_MAX: usize = 10_000;

/// Default size buffer for downloading chunked assets.
pub const DOWNLOAD_BUFFER_SIZE_BYTES: usize = 32 * 1024;

pub const GitHubClient = struct {
    allocator: std.mem.Allocator,
    io: std.Io,
    token: ?[]const u8,
    auth_header: ?[]const u8,
    timeout_ns: u64,

    fn jsonString(val: ?std.json.Value) ?[]const u8 {
        if (val) |v| {
            if (v == .string) return v.string;
        }
        return null;
    }

    pub fn init(
        allocator: std.mem.Allocator,
        io: std.Io,
        token: ?[]const u8,
        timeout_sec: i32,
    ) !GitHubClient {
        assert(timeout_sec >= 0);

        const sec: u64 = if (timeout_sec > 0) @intCast(timeout_sec) else 10;
        const owned_token = if (token) |tok| (if (tok.len > 0) try allocator.dupe(u8, tok) else null) else null;
        errdefer if (owned_token) |tok| allocator.free(tok);

        const auth_header = if (owned_token) |tok|
            try std.fmt.allocPrint(allocator, "Bearer {s}", .{tok})
        else
            null;

        return .{
            .allocator = allocator,
            .io = io,
            .token = owned_token,
            .auth_header = auth_header,
            .timeout_ns = sec * std.time.ns_per_s,
        };
    }

    pub fn deinit(self: *GitHubClient) void {
        if (self.token) |tok| self.allocator.free(tok);
        if (self.auth_header) |auth| self.allocator.free(auth);
    }

    fn newRequest(
        self: *GitHubClient,
        client: *http.Client,
        method: http.Method,
        url: []const u8,
        body: ?[]const u8,
        accept: ?[]const u8,
    ) !http.Response {
        assert(url.len > 0);

        var req = try http.newRequest(self.allocator, method, url, body);
        defer req.deinit();

        try req.header.set("User-Agent", "oh-my-github");
        try req.header.set("Accept", accept orelse "application/vnd.github.v3+json");
        try req.header.set("Connection", "close");
        if (self.auth_header) |auth| {
            try req.header.set("Authorization", auth);
        }

        return client.do(&req);
    }

    pub fn whoami(self: *GitHubClient, target_username: ?[]const u8) !User {
        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = if (target_username) |username|
            try std.fmt.allocPrint(self.allocator, "https://api.github.com/users/{s}", .{username})
        else
            try self.allocator.dupe(u8, "https://api.github.com/user");
        defer self.allocator.free(url);

        var resp = try self.newRequest(&client, .GET, url, null, null);
        defer resp.close();

        if (resp.status_code >= 400) {
            return error.GitHubApiError;
        }

        const body = try resp.readAllAlloc(1024 * 1024);
        defer self.allocator.free(body);

        var parsed = try std.json.parseFromSlice(std.json.Value, self.allocator, body, .{});
        defer parsed.deinit();

        const root = parsed.value.object;
        var user = User{};

        if (root.get("login")) |v| user.login = try self.allocator.dupe(u8, v.string);
        if (root.get("id")) |v| user.id = v.integer;
        if (root.get("name")) |v| if (v == .string) {
            user.name = try self.allocator.dupe(u8, v.string);
        };
        if (root.get("company")) |v| if (v == .string) {
            user.company = try self.allocator.dupe(u8, v.string);
        };
        if (root.get("blog")) |v| if (v == .string) {
            user.blog = try self.allocator.dupe(u8, v.string);
        };
        if (root.get("location")) |v| if (v == .string) {
            user.location = try self.allocator.dupe(u8, v.string);
        };
        if (root.get("email")) |v| if (v == .string) {
            user.email = try self.allocator.dupe(u8, v.string);
        };
        if (root.get("hireable")) |v| if (v == .bool) {
            user.hireable = v.bool;
        };
        if (root.get("public_repos")) |v| user.public_repos = v.integer;
        if (root.get("public_gists")) |v| user.public_gists = v.integer;
        if (root.get("total_private_repos")) |v| user.private_repos = v.integer;
        if (root.get("owned_private_repos")) |v| if (user.private_repos == 0) {
            user.private_repos = v.integer;
        };
        if (root.get("followers")) |v| user.followers = v.integer;
        if (root.get("following")) |v| user.following = v.integer;
        if (root.get("created_at")) |v| user.created_at = try self.allocator.dupe(u8, v.string);
        if (root.get("disk_usage")) |v| user.disk_usage_bytes = v.integer;

        return user;
    }

    pub fn starRepo(self: *GitHubClient, full_name: []const u8) !void {
        assert(full_name.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = try std.fmt.allocPrint(
            self.allocator,
            "https://api.github.com/user/starred/{s}",
            .{full_name},
        );
        defer self.allocator.free(url);

        var resp = try self.newRequest(&client, .PUT, url, null, null);
        defer resp.close();
    }

    pub fn unstarRepo(self: *GitHubClient, full_name: []const u8) !void {
        assert(full_name.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = try std.fmt.allocPrint(
            self.allocator,
            "https://api.github.com/user/starred/{s}",
            .{full_name},
        );
        defer self.allocator.free(url);

        var resp = try self.newRequest(&client, .DELETE, url, null, null);
        defer resp.close();
    }

    pub fn deleteGist(self: *GitHubClient, gist_id: []const u8) !void {
        assert(gist_id.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = try std.fmt.allocPrint(
            self.allocator,
            "https://api.github.com/gists/{s}",
            .{gist_id},
        );
        defer self.allocator.free(url);

        var resp = try self.newRequest(&client, .DELETE, url, null, null);
        defer resp.close();
    }

    pub fn unstarGist(self: *GitHubClient, gist_id: []const u8) !void {
        assert(gist_id.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = try std.fmt.allocPrint(
            self.allocator,
            "https://api.github.com/gists/{s}/star",
            .{gist_id},
        );
        defer self.allocator.free(url);

        var resp = try self.newRequest(&client, .DELETE, url, null, null);
        defer resp.close();
    }

    pub fn queryCommits(
        self: *GitHubClient,
        allocator: std.mem.Allocator,
        full_name: []const u8,
        limit_count: i32,
    ) ![]Commit {
        assert(full_name.len > 0);
        assert(limit_count >= 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const per_page_count: i32 = if (limit_count > 0) limit_count else 30;
        const url = try std.fmt.allocPrint(
            allocator,
            "https://api.github.com/repos/{s}/commits?per_page={d}",
            .{ full_name, per_page_count },
        );
        defer allocator.free(url);

        var resp = try self.newRequest(&client, .GET, url, null, null);
        defer resp.close();

        const body = try resp.readAllAlloc(1024 * 1024 * 2);
        defer self.allocator.free(body);

        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, body, .{});
        defer parsed.deinit();

        if (parsed.value != .array) return error.InvalidApiResponse;

        var commits: std.ArrayList(Commit) = .empty;
        defer commits.deinit(allocator);

        for (parsed.value.array.items) |item| {
            if (item != .object) continue;
            const obj = item.object;
            const sha = if (obj.get("sha")) |v| try allocator.dupe(u8, v.string) else continue;
            var message: []const u8 = "";
            var author: []const u8 = "";
            var date: []const u8 = "";

            if (obj.get("commit")) |c_val| {
                if (c_val == .object) {
                    const c_obj = c_val.object;
                    if (c_obj.get("message")) |m| message = try allocator.dupe(u8, m.string);
                    if (c_obj.get("author")) |a| {
                        if (a == .object) {
                            if (a.object.get("name")) |n| author = try allocator.dupe(u8, n.string);
                            if (a.object.get("date")) |d| date = try allocator.dupe(u8, d.string);
                        }
                    }
                }
            }

            try commits.append(allocator, .{
                .sha = sha,
                .message = message,
                .author = author,
                .date = date,
            });
        }

        return commits.toOwnedSlice(allocator);
    }

    pub fn queryReleases(
        self: *GitHubClient,
        allocator: std.mem.Allocator,
        full_name: []const u8,
        limit_count: i32,
    ) ![]Release {
        assert(full_name.len > 0);
        assert(limit_count >= 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const per_page_count: i32 = if (limit_count > 0) limit_count else 30;
        const url = try std.fmt.allocPrint(
            allocator,
            "https://api.github.com/repos/{s}/releases?per_page={d}",
            .{ full_name, per_page_count },
        );
        defer allocator.free(url);

        var resp = try self.newRequest(&client, .GET, url, null, null);
        defer resp.close();

        const body = try resp.readAllAlloc(1024 * 1024 * 4);
        defer self.allocator.free(body);

        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, body, .{});
        defer parsed.deinit();

        if (parsed.value != .array) return error.InvalidApiResponse;

        var releases: std.ArrayList(Release) = .empty;
        defer releases.deinit(allocator);

        for (parsed.value.array.items) |item| {
            if (item != .object) continue;
            const obj = item.object;
            const id = if (obj.get("id")) |v| v.integer else continue;
            const name = if (jsonString(obj.get("name"))) |s| try allocator.dupe(u8, s) else null;
            const tag_name = if (jsonString(obj.get("tag_name"))) |s|
                try allocator.dupe(u8, s)
            else
                "";
            const body_text = if (jsonString(obj.get("body"))) |s|
                try allocator.dupe(u8, s)
            else
                null;
            const is_draft = if (obj.get("draft")) |v| v.bool else false;
            const is_prerelease = if (obj.get("prerelease")) |v| v.bool else false;
            const published_at = if (jsonString(obj.get("published_at"))) |s|
                try allocator.dupe(u8, s)
            else
                "";
            var author_login: []const u8 = "";
            if (obj.get("author")) |a| {
                if (a == .object) {
                    if (jsonString(a.object.get("login"))) |l| {
                        author_login = try allocator.dupe(u8, l);
                    }
                }
            }

            var asset_list: std.ArrayList(ReleaseAsset) = .empty;
            defer asset_list.deinit(allocator);

            if (obj.get("assets")) |assets_val| {
                if (assets_val == .array) {
                    for (assets_val.array.items) |asset_item| {
                        if (asset_item != .object) continue;
                        const a_obj = asset_item.object;
                        const a_id = if (a_obj.get("id")) |v| v.integer else continue;
                        const a_name = if (jsonString(a_obj.get("name"))) |s|
                            try allocator.dupe(u8, s)
                        else
                            "";
                        const a_size = if (a_obj.get("size")) |v| v.integer else 0;
                        const a_cnt = if (a_obj.get("download_count")) |v| v.integer else 0;
                        const a_url = if (jsonString(a_obj.get("browser_download_url"))) |s|
                            try allocator.dupe(u8, s)
                        else
                            "";
                        try asset_list.append(allocator, .{
                            .id = a_id,
                            .name = a_name,
                            .size_bytes = a_size,
                            .download_count = a_cnt,
                            .download_url = a_url,
                        });
                    }
                }
            }

            try releases.append(allocator, .{
                .id = id,
                .name = name,
                .login = author_login,
                .tag_name = tag_name,
                .body = body_text,
                .is_draft = is_draft,
                .is_prerelease = is_prerelease,
                .published_at = published_at,
                .assets = try asset_list.toOwnedSlice(allocator),
            });
        }

        return releases.toOwnedSlice(allocator);
    }

    pub fn queryTrending(
        self: *GitHubClient,
        allocator: std.mem.Allocator,
        spoken_language: ?[]const u8,
        language: ?[]const u8,
        since_time: ?[]const u8,
    ) ![]TrendingRepo {
        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const language_string = language orelse "";
        const since_string = since_time orelse "";
        const spoken_string = spoken_language orelse "";

        const url = try std.fmt.allocPrint(
            allocator,
            "https://github.com/trending/{s}?since={s}&spoken_language_code={s}",
            .{ language_string, since_string, spoken_string },
        );
        defer allocator.free(url);

        var resp = try self.newRequest(&client, .GET, url, null, "text/html");
        defer resp.close();

        const body = try resp.readAllAlloc(1024 * 1024);
        defer self.allocator.free(body);

        var result_list: std.ArrayList(TrendingRepo) = .empty;
        defer result_list.deinit(allocator);

        var iterator = std.mem.splitSequence(u8, body, "<h2 class=\"h3 lh-condensed\">");
        _ = iterator.next(); // Skip page header.
        while (iterator.next()) |chunk| {
            const href_marker = "href=\"/";
            const href_start_index = std.mem.indexOf(u8, chunk, href_marker) orelse continue;
            const link_start_index = href_start_index + href_marker.len;
            const quote_end_index = std.mem.indexOfScalar(
                u8,
                chunk[link_start_index..],
                '"',
            ) orelse continue;
            const full_name = chunk[link_start_index .. link_start_index + quote_end_index];
            const clean_name = try allocator.dupe(u8, std.mem.trim(u8, full_name, " \t\r\n"));

            const desc_prefix = "<p class=\"col-9 color-fg-muted my-1 pr-4\">";
            var description: ?[]const u8 = null;
            if (std.mem.indexOf(u8, chunk, desc_prefix)) |desc_tag| {
                const desc_start_index = desc_tag + desc_prefix.len;
                if (std.mem.indexOf(u8, chunk[desc_start_index..], "</p>")) |p_end_index| {
                    const desc_raw = chunk[desc_start_index .. desc_start_index + p_end_index];
                    description = try allocator.dupe(u8, std.mem.trim(u8, desc_raw, " \t\r\n"));
                }
            }

            try result_list.append(allocator, .{
                .full_name = clean_name,
                .description = description,
                .stargazers_count = 0,
            });
        }

        return result_list.toOwnedSlice(allocator);
    }

    pub fn syncCreatedRepos(self: *GitHubClient, storage: *Storage, channel: anytype) !void {
        const io = self.io;
        var page_index: usize = 1;
        var total_synced_count: usize = 0;

        while (page_index <= PAGE_COUNT_MAX) : (page_index += 1) {
            var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
            defer client.deinit();

            const url = try std.fmt.allocPrint(
                self.allocator,
                "https://api.github.com/user/repos?type=owner&per_page=100&page={d}",
                .{page_index},
            );
            defer self.allocator.free(url);

            var resp = try self.newRequest(&client, .GET, url, null, null);
            defer resp.close();

            std.log.info("syncCreatedRepos: page={d}, http_status={d}", .{ page_index, resp.status_code });

            const body = try resp.readAllAlloc(1024 * 1024 * 2);
            defer self.allocator.free(body);

            std.log.info("syncCreatedRepos: page={d}, body_len={d}", .{ page_index, body.len });

            if (resp.status_code >= 400) {
                std.log.err("syncCreatedRepos HTTP {d} error: {s}", .{ resp.status_code, body });
                return error.GitHubApiError;
            }

            var parsed = try std.json.parseFromSlice(std.json.Value, self.allocator, body, .{});
            defer parsed.deinit();

            if (parsed.value != .array) {
                std.log.err("syncCreatedRepos expected array but got {s}: {s}", .{ @tagName(parsed.value), body });
                return error.InvalidApiResponse;
            }
            if (parsed.value.array.items.len == 0) {
                std.log.info("syncCreatedRepos page={d} returned 0 items, done.", .{page_index});
                break;
            }

            const items = parsed.value.array.items;
            for (items) |item_val| {
                if (item_val != .object) continue;
                const obj = item_val.object;
                const repo_id = if (obj.get("id")) |v| v.integer else continue;
                const full_name = if (obj.get("full_name")) |v| v.string else "";
                const description = jsonString(obj.get("description"));
                const is_private = if (obj.get("private")) |v| v.bool else false;
                const created_at = jsonString(obj.get("created_at")) orelse "";
                const pushed_at = jsonString(obj.get("pushed_at")) orelse "";
                const stars = if (obj.get("stargazers_count")) |v| v.integer else 0;
                const forks = if (obj.get("forks_count")) |v| v.integer else 0;
                const watchers = if (obj.get("watchers_count")) |v| v.integer else 0;
                const language = jsonString(obj.get("language"));
                const homepage = jsonString(obj.get("homepage"));
                const size_bytes = if (obj.get("size")) |v| v.integer else 0;

                try storage.saveRepo(.{
                    .id = repo_id,
                    .full_name = full_name,
                    .description = description,
                    .is_private = is_private,
                    .created_at = created_at,
                    .pushed_at = pushed_at,
                    .stargazers_count = stars,
                    .watchers_count = watchers,
                    .forks_count = forks,
                    .language = language,
                    .homepage = homepage,
                    .size_bytes = size_bytes,
                });
                try storage.saveCreatedRepo(repo_id);
                total_synced_count += 1;
            }

            channel.print("[created-repos] sync {d}\n", .{total_synced_count}) catch break;
            std.log.info("syncCreatedRepos: page {d} processed, total synced: {d}", .{ page_index, total_synced_count });

            if (items.len < 100) break;
        }
    }

    pub fn syncStarredRepos(self: *GitHubClient, storage: *Storage, channel: anytype) !void {
        const io = self.io;
        var page_index: usize = 1;
        var total_synced_count: usize = 0;

        while (page_index <= PAGE_COUNT_MAX) : (page_index += 1) {
            var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
            defer client.deinit();

            const url = try std.fmt.allocPrint(
                self.allocator,
                "https://api.github.com/user/starred?per_page=100&page={d}",
                .{page_index},
            );
            defer self.allocator.free(url);

            var resp = try self.newRequest(
                &client,
                .GET,
                url,
                null,
                "application/vnd.github.v3.star+json",
            );
            defer resp.close();

            const body = try resp.readAllAlloc(1024 * 1024 * 2);
            defer self.allocator.free(body);

            var parsed = try std.json.parseFromSlice(std.json.Value, self.allocator, body, .{});
            defer parsed.deinit();

            if (parsed.value != .array) break;
            if (parsed.value.array.items.len == 0) break;

            const items = parsed.value.array.items;
            for (items) |item_val| {
                if (item_val != .object) continue;
                const star_obj = item_val.object;
                const starred_at = jsonString(star_obj.get("starred_at")) orelse "";
                const repo_val = star_obj.get("repo") orelse continue;
                if (repo_val != .object) continue;

                const obj = repo_val.object;
                const repo_id = if (obj.get("id")) |v| v.integer else continue;
                const full_name = if (obj.get("full_name")) |v| v.string else "";
                const description = jsonString(obj.get("description"));
                const is_private = if (obj.get("private")) |v| v.bool else false;
                const created_at = jsonString(obj.get("created_at")) orelse "";
                const pushed_at = jsonString(obj.get("pushed_at")) orelse "";
                const stars = if (obj.get("stargazers_count")) |v| v.integer else 0;
                const forks = if (obj.get("forks_count")) |v| v.integer else 0;
                const watchers = if (obj.get("watchers_count")) |v| v.integer else 0;
                const language = jsonString(obj.get("language"));
                const homepage = jsonString(obj.get("homepage"));
                const size_bytes = if (obj.get("size")) |v| v.integer else 0;

                try storage.saveRepo(.{
                    .id = repo_id,
                    .full_name = full_name,
                    .description = description,
                    .is_private = is_private,
                    .created_at = created_at,
                    .pushed_at = pushed_at,
                    .stargazers_count = stars,
                    .watchers_count = watchers,
                    .forks_count = forks,
                    .language = language,
                    .homepage = homepage,
                    .size_bytes = size_bytes,
                });
                try storage.saveStarredRepo(repo_id, starred_at);
                total_synced_count += 1;
            }

            channel.print("[starred-repos] sync {d}\n", .{total_synced_count}) catch break;

            if (items.len < 100) break;
        }
    }

    pub fn syncGists(
        self: *GitHubClient,
        storage: *Storage,
        is_starred: bool,
        channel: anytype,
    ) !void {
        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        var page_index: usize = 1;
        var total_synced_count: usize = 0;

        const endpoint = if (is_starred)
            "https://api.github.com/gists/starred"
        else
            "https://api.github.com/gists";
        const tag = if (is_starred) "[starred-gists]" else "[created-gists]";

        while (page_index <= PAGE_COUNT_MAX) : (page_index += 1) {
            const url = try std.fmt.allocPrint(
                self.allocator,
                "{s}?per_page=100&page={d}",
                .{ endpoint, page_index },
            );
            defer self.allocator.free(url);

            var resp = try self.newRequest(&client, .GET, url, null, null);
            defer resp.close();

            std.log.info("syncCreatedRepos: page={d}, http_status={d}", .{ page_index, resp.status_code });

            const body = try resp.readAllAlloc(1024 * 1024 * 2);
            defer self.allocator.free(body);

            std.log.info("syncCreatedRepos: page={d}, body_len={d}", .{ page_index, body.len });

            if (resp.status_code >= 400) {
                std.log.err("syncCreatedRepos HTTP {d} error: {s}", .{ resp.status_code, body });
                return error.GitHubApiError;
            }

            var parsed = try std.json.parseFromSlice(std.json.Value, self.allocator, body, .{});
            defer parsed.deinit();

            if (parsed.value != .array) {
                std.log.err("syncCreatedRepos expected array but got {s}: {s}", .{ @tagName(parsed.value), body });
                return error.InvalidApiResponse;
            }
            if (parsed.value.array.items.len == 0) {
                std.log.info("syncCreatedRepos page={d} returned 0 items, done.", .{page_index});
                break;
            }

            const items = parsed.value.array.items;
            for (items) |item_val| {
                if (item_val != .object) continue;
                const obj = item_val.object;
                const id = jsonString(obj.get("id")) orelse continue;
                const created_at = jsonString(obj.get("created_at")) orelse "";
                const description = jsonString(obj.get("description"));
                const is_public = if (obj.get("public")) |v| v.bool else true;
                var raw_url: []const u8 = "";

                if (obj.get("files")) |files_val| {
                    if (files_val == .object) {
                        for (files_val.object.values()) |f_info| {
                            if (f_info == .object) {
                                if (f_info.object.get("raw_url")) |ru| {
                                    if (ru == .string) {
                                        raw_url = ru.string;
                                        break;
                                    }
                                }
                            }
                        }
                    }
                }

                try storage.saveGist(.{
                    .id = id,
                    .created_at = created_at,
                    .description = description,
                    .is_public = is_public,
                    .raw_url = raw_url,
                }, is_starred);
                total_synced_count += 1;
            }

            channel.print("{s} sync {d}\n", .{ tag, total_synced_count }) catch break;

            if (items.len < 100) break;
        }
    }

    pub fn createPull(
        self: *GitHubClient,
        repo: []const u8,
        title: []const u8,
        body: []const u8,
        head: []const u8,
        base: []const u8,
        is_draft: bool,
    ) !Pull {
        assert(repo.len > 0);
        assert(title.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const url = try std.fmt.allocPrint(
            self.allocator,
            "https://api.github.com/repos/{s}/pulls",
            .{repo},
        );
        defer self.allocator.free(url);

        const payload = try std.fmt.allocPrint(
            self.allocator,
            \\{{"title": "{s}", "body": "{s}", "head": "{s}", "base": "{s}", "draft": {s}}}
        ,
            .{ title, body, head, base, if (is_draft) "true" else "false" },
        );
        defer self.allocator.free(payload);

        var resp = try self.newRequest(&client, .POST, url, payload, null);
        defer resp.close();

        if (resp.status_code >= 400) return error.GitHubApiError;

        const resp_body = try resp.readAllAlloc(1024 * 1024);
        defer self.allocator.free(resp_body);

        var parsed = try std.json.parseFromSlice(std.json.Value, self.allocator, resp_body, .{});
        defer parsed.deinit();

        const obj = parsed.value.object;
        return Pull{
            .number = if (obj.get("number")) |v| v.integer else 0,
            .commits = if (obj.get("commits")) |v| v.integer else 0,
            .additions = if (obj.get("additions")) |v| v.integer else 0,
            .deletions = if (obj.get("deletions")) |v| v.integer else 0,
        };
    }

    pub fn download(
        self: *GitHubClient,
        url: []const u8,
        dest_path: []const u8,
        channel: anytype,
    ) !void {
        assert(url.len > 0);
        assert(dest_path.len > 0);

        const io = self.io;
        var client = http.Client.init(
            self.allocator,
            io,
            .{ .timeout_ns = 300 * std.time.ns_per_s },
        );
        defer client.deinit();

        var resp = try self.newRequest(&client, .GET, url, null, "application/octet-stream");
        defer resp.close();

        var file = try stdgo.os.create(io, dest_path);
        defer file.close();

        var buffer: [DOWNLOAD_BUFFER_SIZE_BYTES]u8 = undefined;
        var bytes_downloaded: usize = 0;

        while (true) {
            const bytes_read = try resp.body.read(&buffer);
            if (bytes_read == 0) break;
            const bytes_written = try file.write(buffer[0..bytes_read]);
            assert(bytes_written == bytes_read);
            bytes_downloaded += bytes_written;

            channel.print("Downloaded {d} bytes\n", .{bytes_downloaded}) catch break;
        }

        channel.write("\n\n") catch |err| {
            std.log.warn("Channel write completion failed: {s}", .{@errorName(err)});
        };
    }

    pub fn createDiscussion(
        self: *GitHubClient,
        allocator: std.mem.Allocator,
        repo_id: []const u8,
        category_id: []const u8,
        title: []const u8,
        body: []const u8,
    ) !Discussion {
        assert(repo_id.len > 0);
        assert(category_id.len > 0);
        assert(title.len > 0);

        const io = self.io;
        var client = http.Client.init(self.allocator, io, .{ .timeout_ns = self.timeout_ns });
        defer client.deinit();

        const mutation =
            \\mutation($repo_id:ID!, $cat_id:ID!, $title:String!, $body:String!) {
            \\  createDiscussion(
            \\    input: {repositoryId: $repo_id, categoryId: $cat_id, title: $title, body: $body}
            \\  ) {
            \\    discussion {
            \\      id
            \\      url
            \\    }
            \\  }
            \\}
        ;

        const payload = try json.marshal(allocator, .{
            .query = mutation,
            .variables = .{
                .repo_id = repo_id,
                .cat_id = category_id,
                .title = title,
                .body = body,
            },
        });
        defer allocator.free(payload);

        var resp = try self.newRequest(
            &client,
            .POST,
            "https://api.github.com/graphql",
            payload,
            null,
        );
        defer resp.close();

        if (resp.status_code >= 400) return error.GitHubApiError;

        const resp_body = try resp.readAllAlloc(1024 * 1024);
        defer self.allocator.free(resp_body);

        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, resp_body, .{});
        defer parsed.deinit();

        const root = parsed.value.object;
        if (root.get("errors")) |_| return error.GitHubApiError;

        const data_val = root.get("data") orelse return error.InvalidApiResponse;
        if (data_val != .object) return error.InvalidApiResponse;

        const create_disc_val = data_val.object.get("createDiscussion") orelse
            return error.InvalidApiResponse;
        if (create_disc_val != .object) return error.InvalidApiResponse;

        const disc_val = create_disc_val.object.get("discussion") orelse
            return error.InvalidApiResponse;
        if (disc_val != .object) return error.InvalidApiResponse;

        const disc_id = if (jsonString(disc_val.object.get("id"))) |id|
            try allocator.dupe(u8, id)
        else
            return error.InvalidApiResponse;
        errdefer allocator.free(disc_id);

        const disc_url = if (jsonString(disc_val.object.get("url"))) |u|
            try allocator.dupe(u8, u)
        else
            return error.InvalidApiResponse;

        return .{
            .id = disc_id,
            .url = disc_url,
        };
    }
};
