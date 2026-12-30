#include <stddef.h>
#include <string.h>
#include <strings.h>

static int begins(const char *text, const char *with) { return strncasecmp(text, with, strlen(with)) == 0; }

/* SQLite's authorizer for a statement with a stranger's SQL in it, which may read and do nothing else: the ledger's own tables and JSON. The numbers are SQLite's action codes, and 0 allows it. */
int kushim_authorize(void *context, int action, const char *first, const char *second, const char *database, const char *view) {
  switch (action) {
  case 20: /* SQLITE_READ, of the first's column, the second */
    if (first == NULL) return 1;
    if (begins(first, "kushim_") || strcasecmp(first, "json_each") == 0 || strcasecmp(first, "json_tree") == 0) return 0;
    /* Of a table that no column is read of, as in a count, the first is what the statement calls it, and may be a name of its own. */
    return !(second == NULL || *second == 0) || begins(first, "sqlite_") || begins(first, "pragma_") || strcasecmp(first, "dbstat") == 0;
  case 21: /* SQLITE_SELECT */
  case 33: /* SQLITE_RECURSIVE */
    return 0;
  case 31: /* SQLITE_FUNCTION, the second */
    return second == NULL || strcasecmp(second, "load_extension") == 0 || strcasecmp(second, "fts3_tokenizer") == 0;
  default:
    return 1;
  }
}
