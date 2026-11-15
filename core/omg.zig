//! Oh My GitHub core implementation in pure Zig.
//! Follows TigerStyle coding guidelines (Safety > Performance > Developer Experience).
//! Powered by stdgo (database/sql, net/http, encoding/json).

const std = @import("std");
const stdgo = @import("stdgo");
const assert = std.debug.assert;
const sql = stdgo.database.sql;

pub const types = @import("types.zig");
pub const Repo = types.Repo;
pub const StarredRepo = types.StarredRepo;
pub const Gist = types.Gist;
pub const User = types.User;
pub const Commit = types.Commit;
pub const ReleaseAsset = types.ReleaseAsset;
pub const Release = types.Release;
pub const Pull = types.Pull;
pub const Discussion = types.Discussion;
pub const TrendingRepo = types.TrendingRepo;

pub const github = @import("github.zig");
pub const GitHubClient = github.GitHubClient;
pub const PAGE_COUNT_MAX = github.PAGE_COUNT_MAX;
pub const DOWNLOAD_BUFFER_SIZE_BYTES = github.DOWNLOAD_BUFFER_SIZE_BYTES;

/// SQL DDL to initialize SQLite schema.
const CREATE_TABLE_SQL = @embedFile("create_table.sql");

pub const Storage = struct {
    allocator: std.mem.Allocator,
    sqlite_driver: sql.sqlite.SQLiteDriver,
    db: *sql.DB,

    pub fn init(allocator: std.mem.Allocator, io: std.Io, db_path: []const u8) !*Storage {
        assert(db_path.len > 0);

        const self = try allocator.create(Storage);
        errdefer allocator.destroy(self);

        self.allocator = allocator;
        self.sqlite_driver = sql.sqlite.SQLiteDriver.init(allocator);
        self.db = try sql.DB.open(allocator, io, self.sqlite_driver.driver(), db_path);
        errdefer self.db.close();

        try self.initSchema();
        return self;
    }

    pub fn deinit(self: *Storage) void {
        self.db.close();
        self.allocator.destroy(self);
    }

    fn initSchema(self: *Storage) !void {
        var iterator = std.mem.splitScalar(u8, CREATE_TABLE_SQL, ';');
        while (iterator.next()) |statement_raw| {
            const statement_trimmed = std.mem.trim(u8, statement_raw, " \t\r\n");
            if (statement_trimmed.len == 0) continue;
            _ = try self.db.exec(statement_trimmed, &.{});
        }
    }

    pub fn saveRepo(self: *Storage, repo: Repo) !void {
        assert(repo.id > 0);
        assert(repo.full_name.len > 0);

        _ = try self.db.exec(
            \\INSERT INTO omg_repo (
            \\    id, full_name, description, private, created_at, license,
            \\    pushed_at, stargazers_count, watchers_count, forks_count, lang, homepage, size
            \\) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            \\ON CONFLICT(id) DO UPDATE SET
            \\    full_name=excluded.full_name,
            \\    description=excluded.description,
            \\    pushed_at=excluded.pushed_at,
            \\    stargazers_count=excluded.stargazers_count,
            \\    watchers_count=excluded.watchers_count,
            \\    forks_count=excluded.forks_count,
            \\    lang=excluded.lang,
            \\    homepage=excluded.homepage,
            \\    size=excluded.size;
        , &.{
            sql.Value{ .int = repo.id },
            sql.Value{ .string = repo.full_name },
            if (repo.description) |desc| sql.Value{ .string = desc } else sql.Value{ .null = {} },
            sql.Value{ .int = if (repo.is_private) 1 else 0 },
            sql.Value{ .string = repo.created_at },
            if (repo.license) |lic| sql.Value{ .string = lic } else sql.Value{ .null = {} },
            sql.Value{ .string = repo.pushed_at },
            sql.Value{ .int = repo.stargazers_count },
            sql.Value{ .int = repo.watchers_count },
            sql.Value{ .int = repo.forks_count },
            if (repo.language) |lang| sql.Value{ .string = lang } else sql.Value{ .null = {} },
            if (repo.homepage) |home| sql.Value{ .string = home } else sql.Value{ .null = {} },
            sql.Value{ .int = repo.size_bytes },
        });
    }

    pub fn saveCreatedRepo(self: *Storage, repo_id: i64) !void {
        assert(repo_id > 0);
        _ = try self.db.exec(
            "INSERT OR IGNORE INTO omg_created_repo (repo_id) VALUES (?);",
            &.{sql.Value{ .int = repo_id }},
        );
    }

    pub fn saveStarredRepo(self: *Storage, repo_id: i64, starred_at: []const u8) !void {
        assert(repo_id > 0);
        assert(starred_at.len > 0);

        _ = try self.db.exec(
            "INSERT OR REPLACE INTO omg_starred_repo (repo_id, starred_at) VALUES (?, ?);",
            &.{
                sql.Value{ .int = repo_id },
                sql.Value{ .string = starred_at },
            },
        );
    }

    pub fn deleteStarredRepo(self: *Storage, repo_id: i64) !void {
        assert(repo_id > 0);
        _ = try self.db.exec(
            "DELETE FROM omg_starred_repo WHERE repo_id = ?;",
            &.{sql.Value{ .int = repo_id }},
        );
    }

    pub fn getRepoFullName(self: *Storage, allocator: std.mem.Allocator, repo_id: i64) !?[]const u8 {
        assert(repo_id > 0);
        var rows = try self.db.query(
            "SELECT full_name FROM omg_repo WHERE id = ?",
            &.{sql.Value{ .int = repo_id }},
        );
        defer rows.close();
        var record: [1]sql.Value = undefined;
        if (rows.next(&record)) {
            return try allocator.dupe(u8, record[0].string);
        }
        return null;
    }

    pub fn saveGist(self: *Storage, gist: Gist, is_starred: bool) !void {
        assert(gist.id.len > 0);

        _ = try self.db.exec(
            \\INSERT OR REPLACE INTO omg_gist (
            \\    id, created_at, description, files, public
            \\) VALUES (?, ?, ?, ?, ?);
        , &.{
            sql.Value{ .string = gist.id },
            sql.Value{ .string = gist.created_at },
            if (gist.description) |desc| sql.Value{ .string = desc } else sql.Value{ .null = {} },
            sql.Value{ .string = gist.raw_url },
            sql.Value{ .int = if (gist.is_public) 1 else 0 },
        });

        if (is_starred) {
            _ = try self.db.exec(
                "INSERT OR IGNORE INTO omg_starred_gist (gist_id) VALUES (?);",
                &.{sql.Value{ .string = gist.id }},
            );
        } else {
            _ = try self.db.exec(
                "INSERT OR IGNORE INTO omg_created_gist (gist_id) VALUES (?);",
                &.{sql.Value{ .string = gist.id }},
            );
        }
    }

    pub fn deleteGist(self: *Storage, gist_id: []const u8) !void {
        assert(gist_id.len > 0);
        const args = &.{sql.Value{ .string = gist_id }};
        _ = try self.db.exec("DELETE FROM omg_gist WHERE id = ?;", args);
        _ = try self.db.exec("DELETE FROM omg_created_gist WHERE gist_id = ?;", args);
        _ = try self.db.exec("DELETE FROM omg_starred_gist WHERE gist_id = ?;", args);
    }

    pub fn unstarGist(self: *Storage, gist_id: []const u8) !void {
        assert(gist_id.len > 0);
        const args = &.{sql.Value{ .string = gist_id }};
        _ = try self.db.exec("DELETE FROM omg_starred_gist WHERE gist_id = ?;", args);
    }

    fn dupeNullableString(allocator: std.mem.Allocator, val: sql.Value) !?[]const u8 {
        return if (val == .string) try allocator.dupe(u8, val.string) else null;
    }

    pub fn queryCreatedRepos(
        self: *Storage,
        allocator: std.mem.Allocator,
        keyword: ?[]const u8,
        language: ?[]const u8,
    ) ![]Repo {
        var query_buffer: std.ArrayList(u8) = .empty;
        defer query_buffer.deinit(allocator);

        try query_buffer.appendSlice(
            allocator,
            "SELECT id, full_name, description, private, created_at, license, pushed_at, " ++
                "stargazers_count, watchers_count, forks_count, lang, homepage, size " ++
                "FROM omg_created_repo_view WHERE 1=1 ",
        );

        var arguments: std.ArrayList(sql.Value) = .empty;
        defer arguments.deinit(allocator);

        if (keyword) |kw| {
            if (kw.len > 0) {
                try query_buffer.appendSlice(allocator, "AND full_name LIKE ? ");
                const search_pattern = try std.fmt.allocPrint(allocator, "%{s}%", .{kw});
                try arguments.append(allocator, sql.Value{ .string = search_pattern });
            }
        }
        if (language) |lang| {
            if (lang.len > 0) {
                try query_buffer.appendSlice(allocator, "AND lang = ? ");
                try arguments.append(allocator, sql.Value{ .string = lang });
            }
        }
        try query_buffer.appendSlice(allocator, "ORDER BY pushed_at DESC");

        var rows = try self.db.query(query_buffer.items, arguments.items);
        defer rows.close();

        var result_list: std.ArrayList(Repo) = .empty;
        defer result_list.deinit(allocator);

        var record: [13]sql.Value = undefined;
        while (rows.next(&record)) {
            const item = Repo{
                .id = record[0].int,
                .full_name = try allocator.dupe(u8, record[1].string),
                .description = try dupeNullableString(allocator, record[2]),
                .is_private = record[3].int == 1,
                .created_at = try allocator.dupe(u8, record[4].string),
                .license = try dupeNullableString(allocator, record[5]),
                .pushed_at = try allocator.dupe(u8, record[6].string),
                .stargazers_count = record[7].int,
                .watchers_count = record[8].int,
                .forks_count = record[9].int,
                .language = try dupeNullableString(allocator, record[10]),
                .homepage = try dupeNullableString(allocator, record[11]),
                .size_bytes = record[12].int,
            };
            try result_list.append(allocator, item);
        }

        return result_list.toOwnedSlice(allocator);
    }

    pub fn queryStarredRepos(
        self: *Storage,
        allocator: std.mem.Allocator,
        keyword: ?[]const u8,
        language: ?[]const u8,
    ) ![]StarredRepo {
        var query_buffer: std.ArrayList(u8) = .empty;
        defer query_buffer.deinit(allocator);

        try query_buffer.appendSlice(
            allocator,
            "SELECT id, full_name, description, private, created_at, license, pushed_at, " ++
                "stargazers_count, watchers_count, forks_count, lang, homepage, size, " ++
                "starred_at FROM omg_starred_repo_view WHERE 1=1 ",
        );

        var arguments: std.ArrayList(sql.Value) = .empty;
        defer arguments.deinit(allocator);

        if (keyword) |kw| {
            if (kw.len > 0) {
                try query_buffer.appendSlice(allocator, "AND full_name LIKE ? ");
                const search_pattern = try std.fmt.allocPrint(allocator, "%{s}%", .{kw});
                try arguments.append(allocator, sql.Value{ .string = search_pattern });
            }
        }
        if (language) |lang| {
            if (lang.len > 0) {
                try query_buffer.appendSlice(allocator, "AND lang = ? ");
                try arguments.append(allocator, sql.Value{ .string = lang });
            }
        }
        try query_buffer.appendSlice(allocator, "ORDER BY starred_at DESC");

        var rows = try self.db.query(query_buffer.items, arguments.items);
        defer rows.close();

        var result_list: std.ArrayList(StarredRepo) = .empty;
        defer result_list.deinit(allocator);

        var record: [14]sql.Value = undefined;
        while (rows.next(&record)) {
            const repo = Repo{
                .id = record[0].int,
                .full_name = try allocator.dupe(u8, record[1].string),
                .description = try dupeNullableString(allocator, record[2]),
                .is_private = record[3].int == 1,
                .created_at = try allocator.dupe(u8, record[4].string),
                .license = try dupeNullableString(allocator, record[5]),
                .pushed_at = try allocator.dupe(u8, record[6].string),
                .stargazers_count = record[7].int,
                .watchers_count = record[8].int,
                .forks_count = record[9].int,
                .language = try dupeNullableString(allocator, record[10]),
                .homepage = try dupeNullableString(allocator, record[11]),
                .size_bytes = record[12].int,
            };
            const item = StarredRepo{
                .starred_at = try allocator.dupe(u8, record[13].string),
                .repo = repo,
            };
            try result_list.append(allocator, item);
        }

        return result_list.toOwnedSlice(allocator);
    }

    pub fn queryGists(
        self: *Storage,
        allocator: std.mem.Allocator,
        is_starred: bool,
    ) ![]Gist {
        const sql_statement = if (is_starred)
            "SELECT id, created_at, description, files, public FROM omg_starred_gist_view " ++
                "ORDER BY created_at DESC"
        else
            "SELECT id, created_at, description, files, public FROM omg_created_gist_view " ++
                "ORDER BY created_at DESC";

        var rows = try self.db.query(sql_statement, &.{});
        defer rows.close();

        var result_list: std.ArrayList(Gist) = .empty;
        defer result_list.deinit(allocator);

        var record: [5]sql.Value = undefined;
        while (rows.next(&record)) {
            const item = Gist{
                .id = try allocator.dupe(u8, record[0].string),
                .created_at = try allocator.dupe(u8, record[1].string),
                .description = try dupeNullableString(allocator, record[2]),
                .raw_url = try allocator.dupe(u8, record[3].string),
                .is_public = record[4].int == 1,
            };
            try result_list.append(allocator, item);
        }

        return result_list.toOwnedSlice(allocator);
    }
};

pub const Context = struct {
    allocator: std.mem.Allocator,
    storage: *Storage,
    client: GitHubClient,
    is_syncing: std.atomic.Value(bool),

    pub fn init(
        allocator: std.mem.Allocator,
        io: std.Io,
        db_path: []const u8,
        token: ?[]const u8,
        timeout_sec: i32,
    ) !*Context {
        assert(db_path.len > 0);
        assert(timeout_sec >= 0);

        const self = try allocator.create(Context);
        errdefer allocator.destroy(self);

        self.allocator = allocator;
        self.storage = try Storage.init(allocator, io, db_path);
        errdefer self.storage.deinit();

        self.client = try GitHubClient.init(allocator, io, token, timeout_sec);
        self.is_syncing = .init(false);
        return self;
    }

    pub fn deinit(self: *Context) void {
        self.storage.deinit();
        self.client.deinit();
        self.allocator.destroy(self);
    }

    pub fn syncAll(self: *Context, channel: anytype) !void {
        if (self.is_syncing.cmpxchgStrong(false, true, .seq_cst, .seq_cst) != null) {
            return error.SyncInProgress;
        }
        defer self.is_syncing.store(false, .seq_cst);

        try self.client.syncCreatedRepos(self.storage, channel);
        try self.client.syncStarredRepos(self.storage, channel);
        try self.client.syncGists(self.storage, false, channel);
        try self.client.syncGists(self.storage, true, channel);

        channel.write("\n\n") catch |err| {
            std.log.warn("Channel write completion failed: {s}", .{@errorName(err)});
        };
    }
};
