// Minimal SQLite3 wrapper for 09_sqlite.first test.
// Symbols must match the bodyless interaction declarations exactly.
#include <sqlite3.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <stdio.h>

#define MAX_HANDLES 16
static sqlite3* handles[MAX_HANDLES];

int64_t sqliteOpen(const char* path) {
    for (int i = 1; i < MAX_HANDLES; i++) {
        if (!handles[i]) {
            if (sqlite3_open(path, &handles[i]) == SQLITE_OK) return (int64_t)i;
            handles[i] = NULL;
            return 0;
        }
    }
    return 0;
}

void sqliteClose(int64_t h) {
    if (h > 0 && h < MAX_HANDLES && handles[h]) {
        sqlite3_close(handles[h]);
        handles[h] = NULL;
    }
}

int64_t sqliteExec(int64_t h, const char* sql) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return 0;
    return sqlite3_exec(handles[h], sql, NULL, NULL, NULL) == SQLITE_OK ? 1 : 0;
}

// sqliteQuery: returns newline-separated rows, pipe-separated columns.
// Returns a malloc'd string (leaked — test-only).
char* sqliteQuery(int64_t h, const char* sql) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return strdup("");
    sqlite3_stmt* stmt;
    if (sqlite3_prepare_v2(handles[h], sql, -1, &stmt, NULL) != SQLITE_OK) return strdup("");

    char* buf = NULL;
    size_t len = 0;
    FILE* f = open_memstream(&buf, &len);

    int first_row = 1;
    while (sqlite3_step(stmt) == SQLITE_ROW) {
        if (!first_row) fputc('\n', f);
        int ncols = sqlite3_column_count(stmt);
        for (int c = 0; c < ncols; c++) {
            if (c > 0) fputc('|', f);
            const char* v = (const char*)sqlite3_column_text(stmt, c);
            fputs(v ? v : "", f);
        }
        first_row = 0;
    }
    fclose(f);
    sqlite3_finalize(stmt);
    return buf ? buf : strdup("");
}

int64_t sqliteLastRowid(int64_t h) {
    if (h <= 0 || h >= MAX_HANDLES || !handles[h]) return 0;
    return (int64_t)sqlite3_last_insert_rowid(handles[h]);
}
