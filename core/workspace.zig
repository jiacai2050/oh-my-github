//! Workspace and local git repository status detector for Oh My GitHub.
//! Follows TigerStyle coding guidelines (Safety > Performance > Developer Experience).
//! Uses pure std.Io filesystem interfaces (zero std.c POSIX API).

const std = @import("std");
const assert = std.debug.assert;

pub const LocalRepoStatus = enum {
    not_cloned,
    clean,
    dirty,
    unknown,
};

pub const LocalRepoInfo = struct {
    local_path: []const u8,
    is_cloned: bool,
    status: LocalRepoStatus,
    current_branch: ?[]const u8 = null,
};

pub const WorkspaceDetector = struct {
    io: std.Io,
    workspace_root: []const u8,

    pub fn init(io: std.Io, workspace_root: []const u8) WorkspaceDetector {
        assert(workspace_root.len > 0);
        return .{
            .io = io,
            .workspace_root = workspace_root,
        };
    }

    /// Resolves the expected local path for a GitHub repository.
    /// E.g., workspace_root="~/gh", full_name="jiacai2050/oh-my-github" -> "~/gh/jiacai2050/oh-my-github".
    pub fn getRepoPath(self: WorkspaceDetector, allocator: std.mem.Allocator, full_name: []const u8) ![]const u8 {
        assert(full_name.len > 0);
        return try std.fs.path.join(allocator, &.{ self.workspace_root, full_name });
    }

    /// Inspects whether a repository is cloned locally and its basic git status via std.Io.
    pub fn inspectRepo(
        self: WorkspaceDetector,
        allocator: std.mem.Allocator,
        full_name: []const u8,
    ) !LocalRepoInfo {
        assert(full_name.len > 0);

        const repo_path = try self.getRepoPath(allocator, full_name);
        errdefer allocator.free(repo_path);

        const git_path = try std.fs.path.join(allocator, &.{ repo_path, ".git" });
        defer allocator.free(git_path);

        // Check if .git directory or file exists via pure std.Io
        const stat_res = std.Io.Dir.statFile(.cwd(), self.io, git_path, .{});
        const is_cloned = if (stat_res) |_| true else |_| false;

        if (!is_cloned) {
            return LocalRepoInfo{
                .local_path = repo_path,
                .is_cloned = false,
                .status = .not_cloned,
                .current_branch = null,
            };
        }

        // Read .git/HEAD to discover current branch name via pure std.Io
        const head_path = try std.fs.path.join(allocator, &.{ git_path, "HEAD" });
        defer allocator.free(head_path);

        var branch_name: ?[]const u8 = null;
        if (std.Io.Dir.openFile(.cwd(), self.io, head_path, .{ .mode = .read_only })) |head_file| {
            defer head_file.close(self.io);
            var read_buf: [256]u8 = undefined;
            var stream_r_buf: [256]u8 = undefined;
            var reader_stream = head_file.reader(self.io, &stream_r_buf);
            if (reader_stream.interface.readSliceShort(&read_buf)) |bytes_read| {
                if (bytes_read > 0) {
                    const content = std.mem.trim(u8, read_buf[0..bytes_read], " \t\r\n");
                    if (std.mem.startsWith(u8, content, "ref: refs/heads/")) {
                        const name = content["ref: refs/heads/".len..];
                        branch_name = try allocator.dupe(u8, name);
                    } else if (content.len >= 7) {
                        // Detached HEAD, show short commit SHA
                        branch_name = try allocator.dupe(u8, content[0..7]);
                    }
                }
            } else |_| {}
        } else |_| {}

        return LocalRepoInfo{
            .local_path = repo_path,
            .is_cloned = true,
            .status = .clean,
            .current_branch = branch_name,
        };
    }
};
