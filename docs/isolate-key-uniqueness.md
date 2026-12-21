# Isolate key uniqueness (PHYL-107)

Investigation of how PhyloTrace keeps isolate names unique within a database,
and where that guarantee can break. Read-only: no code was changed. Line
numbers refer to `master` at `7a60f38`; pyMLST references are to the pinned
`pymlst==2.2.2` sdist.

## Baseline (re-checked)

- The isolate key is `metadata.isolate`, mirroring `mlst.souche` minus the
  synthetic `ref` strain (`REF_SOUCHE`, `app/logic/db_compat.R:43`).
- No database-level uniqueness exists. `metadata` is created by
  `dbWriteTable()` with no key or index. `mlst` has only pyMLST's non-unique
  `ix_souche` and `ix_souche_gene_seqid`, and many rows per souche by design.
- A read-only audit of all 41 databases in `PhyloTrace_Test_Data` (opened with
  `mode=ro&immutable=1`) found:
  - no duplicate keys
  - no blank keys
  - no keys with leading or trailing whitespace
  - no keys that collide when case is ignored
  - no `ref` row in `metadata`
  - no index on `metadata`
  - `metadata` and the non-`ref` `mlst.souche` values match 1:1 in every
    database
- Every check below compares names exactly: R `%in%`/`setdiff` and SQLite
  `=` with the default `BINARY` collation. So `"ABC"` and `"abc"` are
  different isolates everywhere, and so are `"ABC"` and `"ABC "`.

## (a) Write paths

| Write path | Checks for an existing name before writing? | Where | Case / whitespace |
|---|---|---|---|
| Typing: selection screen | Yes, advisory. Files whose name is already in `mlst` are excluded from the run. | `app/view/typing.R:1493`, `:1991`; `existing_strains()` `app/logic/pymlst.R:1012` | Case-sensitive. The name is the file name minus its extension (`typing.R:1429`) and is not trimmed. Two files in one selection with the same stem (e.g. `X.fasta`, `X.fna`) are not caught before the run. |
| Typing: `wgMLST add` (pyMLST CLI writes `mlst` itself) | Yes. `contains_souche()` runs before the first insert, and the add fails with `StrainAlreadyPresent`. | pyMLST `wg/core.py:594`, inside `database.begin()` (`:578`) | Case-sensitive. `check_name()` (`:113`) rejects only `;`. Whitespace is kept. |
| `sync_metadata_table()`: adds a `metadata` row for each `mlst` souche that has none | Yes, `setdiff(isolates, existing$isolate)`, but the read and the append are not in one transaction. | `app/logic/database_functions.R:318-330`; first creation at `:344` | Exact match. Copies `souche` verbatim. |
| `save_metadata_table()`: updates cells only | Drops edits whose isolate is unknown. Does **not** refuse `column == "isolate"`, so it would rename a key in `metadata` only. The grid locks `isolate` (`app/view/database_browser.R:96`, `:1741`). | `database_functions.R:943-949`, `:960` | n/a |
| `remove_isolates()` | Deletes `mlst`, `metadata` and the isolate-keyed tables in one transaction, and verifies nothing is left. | `database_functions.R:803-856` | Exact match |
| Merge import (`merge_databases()`) | Yes. `.validate_resolutions()` rejects targets of `add`/`rename` that are already local, duplicate targets, and empty names. | `app/logic/db_import.R:251-318`, called at `:918` | Case-sensitive. The UI trims rename input (`app/view/database_import.R:601`). `add` keeps the peer's name verbatim. A rename target of **`ref` is not rejected**: `local_isolates` excludes `ref` (`app/logic/db_compat.R:314`), and the `ref` check at `:265` only covers `ext_isolate`. |
| Merge import: writes | Inserts `mlst` rows for `final_isolate` (`db_import.R:1038`) and appends `metadata` rows (`.write_metadata`, `:520`). Neither re-checks names against the working copy. | as listed | Exact match |
| Profile staging (`stage_profile_set()`) | Yes, against `mlst` and earlier staged sets (`taken_isolate_names()`), before `dbBegin`. Writes only `imported_*` tables, never `mlst` or `metadata`. | `app/logic/db_staging.R:432-443`, `:502-509` | Case-sensitive. Duplicate keys in the metadata file are checked after `trimws` (`:383`). |
| Custom variable import (`UPDATE metadata ... WHERE isolate = ?`) | Updates existing rows only, keyed on trimmed file keys. Never inserts rows. | `app/logic/custom_import.R:298`, `:931`, `:956` | Exact match after trim |
| Export (`export_database()`) | Copies the source's `metadata` rows for the selection. Recreates `metadata` from a column list, and copies indexes for `mlst` only. | `app/logic/db_export.R:419`, `:431`, `:493` | Inherits whatever the source holds |
| Integrity repair (`rebuild()`) | Copies the readable rows, then recreates indexes. An index that fails to build is only logged. | `app/logic/db_integrity.R:256-276` | n/a |
| AMR / classical MLST results | Delete and reinsert per isolate in one transaction. They follow the typed name and do not create isolates. | `app/logic/amr.R:425-480`, `app/logic/pymlst.R:943-947` | Exact match |

## (b) Ways a duplicate or ambiguous key can arise

1. **Two `sync_metadata_table()` calls at once → two `metadata` rows for one
   isolate.**
   - What happens: both calls read `metadata`, both see isolate X missing, and
     both append a row for it (`database_functions.R:318-330`, no transaction).
   - When it can happen: the function runs on every database load
     (`app/main.R:700`), on Reload (`main.R:1017`), after each typing run
     (`typing.R:3384`), and at the start of every merge. So session A
     finishing a typing run while session B loads or reloads the same file is
     enough.
   - Effect: two rows for X in the browser, and an edit to X updates both
     rows.
   - Likelihood: **medium on shared databases**, otherwise nil. The window is
     milliseconds, but nothing guards it.

2. **Two `wgMLST add` runs with the same name at once → both allele sets
   stored under one souche.**
   - What happens: `contains_souche()` sits inside SQLAlchemy's
     `connection.begin()`, but Python's `sqlite3` in legacy mode (which
     SQLAlchemy 1.4's pysqlite dialect uses) issues `BEGIN` only at the first
     DML statement. The check therefore reads outside any transaction. BLAT
     then runs for minutes between the check and the first insert.
   - Reproduced with two stdlib `sqlite3` connections on a scratch copy: both
     "checked" inserts commit. This was not run with pyMLST itself.
   - Effect: `__add_mlst` deduplicates only identical
     `(souche, gene, seqid)` rows, so X ends up with two alleles at many
     loci. `phylo.R` then scores those cells as missing (`phylo.R:104-111`).
   - Likelihood: **low**. It needs two sessions, or a session and the CLI,
     typing the same file name into one database at once.

3. **Merge rename to `ref` → isolate merged into the scheme reference.**
   - What happens: nothing rejects `final_isolate == "ref"` (see the merge row
     in table (a)). The import then inserts the peer's alleles under souche
     `ref` and writes a `metadata` row named `ref`.
   - Effect: the reference profile is corrupted.
   - Likelihood: **low**. A user has to type `ref` by hand, but there is no
     guard and the damage is severe.

4. **Typing or merging a name that is already staged → one profile row in
   distance calculations.**
   - What happens: staging checks names against `mlst`, but typing
     (`existing_strains()`) and merge (`local_isolates`) never check against
     `imported_profiles`. Both sources share one key space in
     `load_allele_profile()` (`phylo.R:68-84`), so X from `mlst` and X from a
     staged set are combined into one profile row.
   - Effect: silently wrong distances.
   - Likelihood: **low to medium**. Re-typing an isolate whose profile
     arrived earlier from a peer is a plausible workflow.

5. **Merge validated against the live file, written into a copy taken later.**
   - What happens: `local_isolates` is read at `db_import.R:916`, and the
     file is copied at `:932`. If another session types X in between, the
     copy holds X, and an `add` of the peer's X inserts a second allele set
     plus a second `metadata` row.
   - The wider effect of this window is the reverse problem: anything written
     to the live file after `:932` is discarded when `.swap_in()` renames the
     working copy over it (`:1249`). That is a lost update, not a duplicate.
   - Likelihood: **low** for the duplicate (a window of seconds), **medium**
     for the lost update on a shared database during a long merge.

6. **Near-duplicates (`ABC` / `abc` / `ABC `).**
   - What happens: no path folds case. Only the merge-rename UI and the
     custom-import key matching trim whitespace. File names and peer names
     are stored verbatim.
   - Likelihood: **low**, but this is the "ambiguous" half of the ticket and
     no current check would catch it. None exist in the test data.

7. **`save_metadata_table()` with `column = "isolate"` → renames `metadata`
   without `mlst`.**
   - What happens: only the UI prevents it.
   - Likelihood: **very low** today. It is a missing guard, not a live bug.

### Orphan rows and crashes

- **`mlst` without `metadata`** is a normal, short-lived state: after a
  pyMLST add and before the next sync. The integrity checker reports it as an
  orphan (`db_integrity.R:177`). It is not a uniqueness issue.
- **`metadata` without `mlst`** can appear only from outside the app, for
  example `wgMLST remove` run from the CLI. `remove_isolates()` and the merge
  overwrite delete both together.
- **A crash part-way through a write** does not create duplicates:
  - pyMLST commits each strain all-or-nothing.
  - RSQLite's append is atomic.
  - Merge writes a working copy and swaps it in. A crash between the two
    renames in `.swap_in()` leaves the live file missing and a backup in
    place. That can be recovered and does not duplicate anything.

## (c) Recommendation

**Add `CREATE UNIQUE INDEX IF NOT EXISTS ux_metadata_isolate ON metadata(isolate)`
(`BINARY` collation), and fix the races and gaps in application code. Do not put
any constraint on `mlst`.**

Why `metadata` only:
- `metadata` is PhyloTrace's own table. pyMLST never reads or migrates it.
- The index makes races 1 and 5 fail loudly (a `UNIQUE constraint failed`
  error on append) instead of leaving a silent second row.
- An `INSERT OR IGNORE`-style append in `sync_metadata_table()` then makes
  race 1 harmless.

Why not `mlst`:
- `mlst` has many rows per souche, so a uniqueness rule would need a trigger
  or a separate key table.
- pyMLST's initial alembic revision (`52ae99cb5f33`) drops **every** index on
  `mlst` and recreates only `ix_gene` and `ix_seqid` whenever it runs against
  a database that is not yet at head. Anything we add there can disappear.
- Race 2 is better closed by re-checking the name, or by serializing typing
  per database file, on the app side.

Why not `COLLATE NOCASE`:
- It would make existing case-only variants (none today) fail the migration.
- It would conflict with pyMLST, which treats `ABC` and `abc` as two strains.
- Case and whitespace ambiguity belongs in a warning at input time:
  - the typing selection
  - merge `add`/`rename`
  - staging

Code changes needed alongside the index:

1. `sync_metadata_table()`:
   - Wrap the read-and-append in `BEGIN IMMEDIATE`, or append with
     `INSERT ... WHERE NOT EXISTS`.
   - Create the index when it creates or migrates the table. It already runs
     on every load, so it is the natural migration point.
2. `.validate_resolutions()`: reject `REF_SOUCHE` as a `final_isolate`.
3. Typing and merge: add staged names to the taken set, using
   `taken_isolate_names()`.
4. `merge_databases()`: re-validate against the working copy after
   `file.copy`.
5. `save_metadata_table()`: refuse `column == "isolate"`.
6. Export (`db_export.R:431`), merge table creation (`db_import.R:460`) and
   repair (`db_integrity.R:271`): carry the index over.
   - Today export and merge rebuild `metadata` from a column list, so the
     index would be lost.
   - Repair only logs a failed `CREATE INDEX`.

Migration risks:

- **Existing user databases that already hold duplicates.** `CREATE UNIQUE
  INDEX` fails on them, so the migration must detect duplicates first.
  - Exact duplicate rows: collapse them automatically.
  - Duplicates whose other columns differ: surface them in the integrity view
    rather than block the load.
  - The test data has none, but race 1 can have produced some in the field.
- **Older PhyloTrace versions** opening a migrated file are unaffected for
  reads. Their unguarded appends would now error instead of duplicating,
  which is the intended behaviour.
- **DDL-fidelity tests.**
  - `helper-phylotrace-db.R` states that R-written tables "carry no keys", and
    `metadata` fixtures are built with `dbWriteTable`. Those fixtures stay
    valid, because the index is added by sync and not assumed.
  - `test-db_export.R:119` asserts the exact `mlst` index set. That test is
    unaffected, because nothing changes on `mlst`.
  - New assertions are needed:
    - export and merge keep `ux_metadata_isolate`
    - a duplicate append fails
    - repair recreates the index
- **pyMLST / `alembic_version`.** No effect.
  - `alembic_version` stays at `a793f8f3fd83`.
  - pyMLST's migrations touch only `sequences`, `mlst` and `mlst_type`, and
    its `check_type` reads only `mlst_type`.
  - A future pyMLST migration that rebuilds tables would not touch
    `metadata`.
