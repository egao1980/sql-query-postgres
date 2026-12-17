# sql-query-postgres

PostgreSQL **dialect backend** for [`sql-query`](https://github.com/egao1980/sql-query) (cl-stack).

**Version:** `0.2.3` (requires `sql-query` ≥ 0.4.0).  
Separate project — same pattern as `sql-protocol` / `sql-backend-*`.

```lisp
(asdf:load-system "sql-query-postgres")

(compile-sql
 (select (columns (sql-query-postgres:jsonb-text :payload "name"))
         (from :events)
         (where (sql-query-postgres:jsonb-contains
                 :payload (sql-query:typed "{\"ok\":true}" :jsonb))))
 :dialect (sql-query-postgres:make-postgres-dialect))
```

Registers dialect `:postgres` (`$n` params), plpgsql procedures, jsonb/array/datetime seeds + helpers, and:

| Constructor / hook | SQL |
|--------------------|-----|
| `on-conflict` | `INSERT … ON CONFLICT … DO NOTHING\|UPDATE` (+ `returning`) |
| `copy-table` | `COPY … FROM/TO … WITH (…)` |
| `create-materialized-view` / `drop-` / `refresh-` | matviews |
| `partition-by` + `create-table-partition-of` | declarative partitions |
| `create-type` `:enum` / `:kind :base` | ENUM + base-type UDTs |
| core `create-trigger` | emits `EXECUTE FUNCTION` |

Also: `for-share` / `for-update :strength` lock strengths.

String literals: `'…'` with `'` doubled; text holding a backslash goes out as `E'…'` with `\` and `'` doubled, which reads the same whether the server's `standard_conforming_strings` is on or off (same rule as psycopg / libpq). Values from users should still go as bound parameters.

A multi-action `alter-table` compiles to one `ALTER TABLE t a1, a2` statement. Procedure bodies are dollar-quoted with a tag (`$$`, else `$sq$`, `$sq1$`, …) that does not occur in the body.

Brief: [sql.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/sql.md).

JSON values: a string is sent as JSON text as is; any other value encodes through `json-protocol` (load a backend such as `json-backend-jzon`). `sql-type-read` decodes JSON text the same way.

## License

MIT — see [LICENSE](LICENSE).
