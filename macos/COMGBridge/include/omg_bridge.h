#ifndef OMG_BRIDGE_H
#define OMG_BRIDGE_H

#include <stdint.h>
#include <stdbool.h>

#ifdef __cplusplus
extern "C" {
#endif

typedef void* OMGClientHandle;

// Async callback signature: status_code (0 = success), json_payload, user_data
typedef void (*OMGAsyncCallback)(int32_t status_code, const char* json_payload, void* user_data);

/// Initializes the core client with GitHub token, SQLite database path, and local workspace directory.
OMGClientHandle omg_client_create(const char* token, const char* db_path, const char* workspace_root);

/// Destroys the core client and cleans up SQLite and thread resources.
void omg_client_destroy(OMGClientHandle handle);

/// Asynchronously fetches all user repositories from GitHub REST API into local SQLite database.
void omg_sync_repos_async(OMGClientHandle handle, OMGAsyncCallback callback, void* user_data);

/// Queries repository list from SQLite joined with local workspace clone status, returned as a JSON string.
char* omg_query_repos_json(OMGClientHandle handle, const char* keyword, const char* language_filter);

/// Asynchronously clones a repository into the workspace root.
void omg_clone_repo_async(OMGClientHandle handle, const char* full_name, OMGAsyncCallback callback, void* user_data);

/// Asynchronously pulls (fast-forwards) a repository in the workspace.
void omg_pull_repo_async(OMGClientHandle handle, const char* full_name, OMGAsyncCallback callback, void* user_data);

/// Frees a heap-allocated string returned by omg_query_repos_json or async callbacks.
void omg_free_string(char* ptr);

#ifdef __cplusplus
}
#endif

#endif // OMG_BRIDGE_H
