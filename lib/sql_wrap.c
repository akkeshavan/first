// SQLite wrapper for lib/Sql.first
// Compile: clang -c lib/sql_wrap.c -o lib/sql_wrap.c.o -lsqlite3
// Link:    firstc main.first --link-obj lib/sql_wrap.c.o --link-lib sqlite3 -o myapp
//
// Row format returned by query functions: pipe-separated columns, newline-separated rows.
// e.g. two rows with two columns: "1|Alice\n2|Bob"
// Empty result: ""
// Params format for parameterized queries: pipe-separated values, e.g. "Alice|30"

#include <sqlite3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>

#define MAX_HANDLES 32

static sqlite3 *handles[MAX_HANDLES];
static char    last_error[MAX_HANDLES][512];

// Open a database file or ":memory:". Returns handle > 0 on success, 0 on failure.
int64_t sqlOpen(const char *path) {
    for (int i = 1; i < MAX_HANDLES; i++) {
        if (!handles[i]) {
            if (sqlite3_open(path, &handles[i]) == SQLITE_OK) {
                last_error[i][0] = '\0';
                return (int64_t)i;
            }
            handles[i] = NULL;
            return 0;
        }
    }
    return 0;
}

void sqlClose(int64_t h) {
    if (h > 0 && h < MAX_HANDLES && handles[h]) {
        sqlite3_close(handles[h]);
        handles[h] = NULL;
    }
}

// Returns the last error message for a handle.
const char *sqlError(int64_t h) {
    if (h > 0 && h < MAX_HANDLES && handles[h])
        return sqlite3_errmsg(handles[h]);
    return "invalid handle";
}

// Execute a statement with no rows returned. Returns 1 on success, 0 on failure.
int64_t sqlExec(int64_t h, const char *sql) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return 0;
    char *errmsg = NULL;
    int rc = sqlite3_exec(handles[h], sql, NULL, NULL, &errmsg);
    if (rc != SQLITE_OK) {
        if (errmsg) {
            snprintf(last_error[h], sizeof(last_error[h]), "%s", errmsg);
            sqlite3_free(errmsg);
        }
        return 0;
    }
    return 1;
}

// Execute a parameterized statement (? placeholders). params: pipe-separated values.
// e.g. sql="INSERT INTO t VALUES (?,?)", params="Alice|30"
int64_t sqlExecP(int64_t h, const char *sql, const char *params) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return 0;
    sqlite3_stmt *stmt;
    if (sqlite3_prepare_v2(handles[h], sql, -1, &stmt, NULL) != SQLITE_OK) return 0;

    // Bind params: split on | and bind each as text
    char *buf = strdup(params);
    char *p = buf;
    int idx = 1;
    while (p) {
        char *sep = strchr(p, '|');
        if (sep) *sep = '\0';
        sqlite3_bind_text(stmt, idx++, p, -1, SQLITE_TRANSIENT);
        p = sep ? sep + 1 : NULL;
    }
    free(buf);

    int rc = sqlite3_step(stmt);
    sqlite3_finalize(stmt);
    return (rc == SQLITE_DONE || rc == SQLITE_ROW) ? 1 : 0;
}

// Row id of the last successful INSERT.
int64_t sqlLastRowId(int64_t h) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return 0;
    return (int64_t)sqlite3_last_insert_rowid(handles[h]);
}

// Parse a decimal string to int. Returns 0 for non-numeric input.
int64_t sqlStrToInt(const char *s) {
    if (!s || !*s) return 0;
    return (int64_t)atol(s);
}

// Internal: execute a prepared statement and collect rows as "col|col\ncol|col".
static char *collect_rows(sqlite3_stmt *stmt) {
    char *out = NULL;
    size_t len = 0;
    FILE *f = open_memstream(&out, &len);
    int first_row = 1;
    while (sqlite3_step(stmt) == SQLITE_ROW) {
        if (!first_row) fputc('\n', f);
        int ncols = sqlite3_column_count(stmt);
        for (int c = 0; c < ncols; c++) {
            if (c > 0) fputc('|', f);
            const char *v = (const char *)sqlite3_column_text(stmt, c);
            fputs(v ? v : "", f);
        }
        first_row = 0;
    }
    fclose(f);
    sqlite3_finalize(stmt);
    return out ? out : strdup("");
}

// Query returning rows. Returns "col|col\ncol|col" (empty string if no rows).
// Caller owns the returned string.
char *sqlQuery(int64_t h, const char *sql) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return strdup("");
    sqlite3_stmt *stmt;
    if (sqlite3_prepare_v2(handles[h], sql, -1, &stmt, NULL) != SQLITE_OK)
        return strdup("");
    return collect_rows(stmt);
}

// Parameterized query. params: pipe-separated values matching ? placeholders.
char *sqlQueryP(int64_t h, const char *sql, const char *params) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return strdup("");
    sqlite3_stmt *stmt;
    if (sqlite3_prepare_v2(handles[h], sql, -1, &stmt, NULL) != SQLITE_OK)
        return strdup("");

    char *buf = strdup(params);
    char *p = buf;
    int idx = 1;
    while (p) {
        char *sep = strchr(p, '|');
        if (sep) *sep = '\0';
        sqlite3_bind_text(stmt, idx++, p, -1, SQLITE_TRANSIENT);
        p = sep ? sep + 1 : NULL;
    }
    free(buf);
    return collect_rows(stmt);
}

// Count rows in a raw result string.
int64_t sqlRowCount(const char *raw) {
    if (!raw || !*raw) return 0;
    int64_t n = 1;
    for (const char *p = raw; *p; p++)
        if (*p == '\n') n++;
    return n;
}

// Get cell at row r, column c from a raw result string.
// Returns a malloc'd string (leaked — wrap in an arena allocator for production).
char *sqlCellAt(const char *raw, int64_t r, int64_t c) {
    if (!raw || !*raw) return strdup("");
    // Advance to row r
    const char *p = raw;
    for (int64_t i = 0; i < r; i++) {
        p = strchr(p, '\n');
        if (!p) return strdup("");
        p++;  // skip the \n
    }
    // Advance to column c
    for (int64_t j = 0; j < c; j++) {
        p = strchr(p, '|');
        if (!p) return strdup("");
        p++;  // skip the |
    }
    // Extract until | or \n or end
    const char *end = p;
    while (*end && *end != '|' && *end != '\n') end++;
    size_t len = (size_t)(end - p);
    char *out = malloc(len + 1);
    memcpy(out, p, len);
    out[len] = '\0';
    return out;
}
