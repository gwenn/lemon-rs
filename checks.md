# Extra consistency checks

- `ALTER TABLE ... RENAME TO ...` when old and new table names are the same => `Stmt::check`
- `ALTER TABLE ... ADD COLUMN ...` with new primary key / unique constraint => `Stmt::check`
- `CREATE TABLE ...`
  - with duplicated column name => `ColumnDefinition::add_column`
  - with STRICT option and invalid or missing column type(s) => `CreateTableBody::check`
  - WITHOUT ROWID and without primary key => `CreateTableBody::check`
- `CREATE VIEW ... (...) ...`
  - when view columns count does not match select columns count => `Stmt::check`
  - with duplicated columns (same name) => `Stmt::check`
- `DELETE FROM ... ORDER BY ...` with ORDER BY but without LIMIT => `Stmt::check`
- `INSERT INTO ... (...) ...` when columns count does not match select columns / values count => `Stmt::check`
- `INSERT INTO ... (...) DEFAULT VALUES` with columns and DEFAULT VALUES => `Stmt::check`
- `SELECT ... EXCEPT|INTERSECT|UNION SELECT ...` when all SELECT does not have the same number of result columns => `SelectBody::push`
- `NATURAL JOIN ...` with ON or USING clause => `FromClause::push`
- `VALUES (...), (...), ...` when all VALUES does not have the same number of terms => `OneSelect::push`
- `WITH ...` with duplicated table name => `CommonTableExpr::add_cte`

## TODO

### wrong error location

```
RUST_LOG=sqlite3Parser=debug cargo run --example sql_cmd "PRAGMA test=?"
[ERROR sqlite3Parser] near "Ok("")": syntax error
Err: near "": syntax error at (1, 14) in PRAGMA test=?
```
vs
```
sqlite> .parameter init
sqlite> .parameter set ?1 1
sqlite> PRAGMA test=?;
Parse error: near "?": syntax error
  PRAGMA test=?;
              ^--- error here
```

### Misc

- [ ] IN(...) element has %d term%s - expected %d
- [ ] %d columns assigned %d values
- [ ] sub-select returns %d columns - expected %d
- [ ] hex literal too big: %s%#T
- [x] unsupported use of NULLS
- [ ] RANGE with offset PRECEDING/FOLLOWING requires one ORDER BY expression
- [ ] unsupported frame specification
- [ ] DISTINCT is not supported for window functions

### `ALTER TABLE`

- [x] table {} may not be altered
- [x] object name reserved for internal use
- [x] Cannot add a PRIMARY KEY column
- [x] Cannot add a UNIQUE column
- [x] there is already another table or index with this name

### `CREATE INDEX`

- [x] object name reserved for internal use:
- [x] table {} may not be indexed

### `CREATE TABLE`

- [x] qualified (different of `temp`) temporary table
- [x] object name reserved for internal use:
- [x] temporary table name must be unqualified
- [x] must have at least one non-generated column
- [x] missing datatype for
- [x] unknown datatype for
- [x] foreign key on {} should reference only one column of table {}
- [x] AUTOINCREMENT is only allowed on an INTEGER PRIMARY KEY
- [x] AUTOINCREMENT not allowed on WITHOUT ROWID tables
- [x] generated columns cannot be part of the PRIMARY KEY
- [x] cannot use DEFAULT on a generated column
- [ ] column constraint(s) checks
- [ ] default value of column {} is not constant
- [ ] number of columns in foreign key does not match the number of
- [ ] expressions prohibited in PRIMARY KEY and
- [ ] conflicting ON CONFLICT clauses specified
- [x] table has more than one primary key
- [ ] table constraint(s) checks

```sql
sqlite> CREATE TABLE test (a, b, FOREIGN KEY (b) REFERENCES test(a,b));
Parse error: number of columns in foreign key does not match the number of columns in the referenced table
```

### `CREATE TRIGGER`

- [x] temporary trigger may not have qualified name
- [x] object name reserved for internal use
- [x] cannot create trigger on system table
- [x] the NOT INDEXED clause is not allowed on UPDATE or DELETE statements within triggers
- [x] cannot use RETURNING in a trigger
- [ ] qualified table names are not allowed on INSERT, UPDATE, and DELETE statements within triggers

### `CREATE VIEW`

- [x] object name reserved for internal use
- [x] temporary table name must be unqualified
- [ ] view {} cannot reference objects in database {}
- [x] expected {} columns for {} but got {}
- [ ] parameters are not allowed in views

### `CREATE VIRTUAL TABLE`

- [ ] virtual tables cannot use computed columns

### `HAVING`

- [ ] HAVING clause on a non-aggregate query

```sql
sqlite> SELECT 1 as i HAVING i > 1;
Parse error: HAVING clause on a non-aggregate query
```

### `SELECT ...`

- [x] DISTINCT aggregates must have exactly one argument
- [ ] no duplicated column name in `selcollist`/`Select::columns`

```sql
sqlite> SELECT 1 as i, 2 as i;
-- no error (idem for postgres)
```

- [x] no tables specified
- [x] GROUP|ORDER BY term out of range - should be between 1 and
- [x] SELECTs to the left and right of {} do not have the same number of result columns
- [x] all VALUES must have the same number of terms

### `SELECT ... ORDER BY ...`

- [ ] ORDER BY term does not match any column in the result set (`Select::order_by`)

```sql
sqlite> SELECT 1 as i ORDER BY j;
Parse error: no such column: j
  SELECT 1 as i ORDER BY j;
                         ^--- error here
```

### `WITH`

- [x] table {} has {} values for {} columns
- [x] duplicate WITH table name
- [ ] no duplicated column name in `CommonTableExpr::IndexedColumn`

### DML

- [x] target object/alias may not appear in FROM clause
- [x] ORDER BY without LIMIT on DELETE|UPDATE
- [x] 0 values for {} columns

```sql
sqlite> UPDATE test SET n = 1, n = 0; -- pgsql KO
sqlite> SELECT * FROM test;
0|1
```
