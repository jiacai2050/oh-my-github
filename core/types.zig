//! Domain models and data structures for Oh My GitHub.
//! Follows TigerStyle coding guidelines (Safety > Performance > Developer Experience).

pub const Repo = struct {
    id: i64,
    full_name: []const u8,
    description: ?[]const u8 = null,
    is_private: bool = false,
    created_at: []const u8 = "",
    license: ?[]const u8 = null,
    pushed_at: []const u8 = "",
    stargazers_count: i64 = 0,
    watchers_count: i64 = 0,
    forks_count: i64 = 0,
    language: ?[]const u8 = null,
    homepage: ?[]const u8 = null,
    size_bytes: i64 = 0,
};

pub const StarredRepo = struct {
    starred_at: []const u8,
    repo: Repo,
};

pub const Gist = struct {
    id: []const u8,
    created_at: []const u8,
    description: ?[]const u8 = null,
    is_public: bool = true,
    filename: []const u8 = "",
    language: []const u8 = "",
    raw_url: []const u8 = "",
    size_bytes: i64 = 0,
};

pub const User = struct {
    login: []const u8 = "",
    id: i64 = 0,
    name: ?[]const u8 = null,
    company: ?[]const u8 = null,
    blog: ?[]const u8 = null,
    location: ?[]const u8 = null,
    email: ?[]const u8 = null,
    hireable: bool = false,
    bio: ?[]const u8 = null,
    public_repos: i64 = 0,
    public_gists: i64 = 0,
    private_repos: i64 = 0,
    private_gists: i64 = 0,
    followers: i64 = 0,
    following: i64 = 0,
    created_at: []const u8 = "",
    disk_usage_bytes: i64 = 0,
};

pub const Commit = struct {
    sha: []const u8,
    message: []const u8,
    author: []const u8,
    email: []const u8 = "",
    date: []const u8,
};

pub const ReleaseAsset = struct {
    id: i64,
    name: []const u8,
    size_bytes: i64,
    download_count: i64,
    download_url: []const u8,
};

pub const Release = struct {
    id: i64,
    name: ?[]const u8 = null,
    login: []const u8 = "",
    tag_name: []const u8 = "",
    body: ?[]const u8 = null,
    is_draft: bool = false,
    is_prerelease: bool = false,
    published_at: []const u8 = "",
    assets: []ReleaseAsset = &.{},
};

pub const Pull = struct {
    number: i64 = 0,
    commits: i64 = 0,
    additions: i64 = 0,
    deletions: i64 = 0,
};

pub const Discussion = struct {
    id: []const u8,
    url: []const u8,
};

pub const TrendingRepo = struct {
    full_name: []const u8,
    description: ?[]const u8 = null,
    stargazers_count: i64 = 0,
};
