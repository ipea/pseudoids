# pseudoids

Pseudonymize big tables inside DuckDB, such as parquet files with millions of
rows or anything else DuckDB reads, with what a single line of HMAC SQL leaves to you: identifiers that still join,
a count of invalid values, and a key that stays out of the SQL.

An action table says what to do with each column (keyed hash, removal, reduction
of dates to month and year) and `apply_actions()` applies all of it in one lazy
query, without loading the data into R. CPF, CNPJ (including the alphanumeric
format), CEI, NIS, names and dates are normalized before hashing, so equal values
give equal hashes and tables can still be joined. The HMAC-SHA256 uses only core
DuckDB functions, so no extension is required.

> This is **pseudonymization**, not anonymization: the space of CPFs can be
> enumerated, and the only defense is to keep the key secret.

## Installation

```r
# install.packages("remotes")
remotes::install_github("ipea/pseudoids")
```

Requires DuckDB >= 1.1 and, in practice, R >= 4.4 (for the binary of the `duckdb`
package). `vaultr` is needed only if your secret key is stored in HashiCorp
Vault.

## Example

```r
library(DBI)
library(dplyr)
library(pseudoids)

# input data
pop <- data.frame(
  cpf        = c("123.456.789-09", "98765432100"),
  name       = c("Maria da Silva", "Joana Souza"),
  birth_date = c("03/12/1987", "21/05/1990"),
  sex        = c("female", "female")
)

# create a DuckDB connection (an in-memory database)
con <- dbConnect(duckdb::duckdb())

# write the input data to DuckDB
dbWriteTable(con, "people", pop)

# say what to do with each column
acts <- actions(
  action_hash("cpf", type = "cpf"),
  action_remove("name"),
  action_remove_day("birth_date", format = "%d/%m/%Y")
)

# key to generate the hash
key <- openssl::rand_bytes(32)  # in real use: vault_get_key("v1")

# apply the actions
tbl(con, "people") |>
  apply_actions(acts, key = key) |>
  collect()   # for large tables, write to parquet instead: see vignette("pseudoids")
```

The hash is a 16-byte `BLOB` (use `options(pseudoids.output = "hex")` for
text). Dates stored as text require a `format`: the package never guesses the
order of day and month. Columns not listed in the action table (`sex`) are left
as they are.

## `TIMESTAMPTZ` columns

`TIMESTAMP WITH TIME ZONE` columns used as dates (`type = "date"`, `remove_day`)
need DuckDB's ICU extension. With the R client on Windows, loading it in the
middle of a query can crash R: run `DBI::dbExecute(con, "LOAD icu")` right after
connecting.

## More

`vignette("pseudoids")` goes through the action table, the report of invalid
values, saving to parquet, the normalization rules and the Vault settings. See also `?normalization` and `?hash_format`.
