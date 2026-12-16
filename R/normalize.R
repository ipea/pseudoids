# Normalizers: turn an ID/name/date column into one canonical text form BEFORE
# hashing, so equal real-world values give equal hashes whatever the storage
# type or formatting (BIGINT 1234567890 and "123.456.789-0" are the same CPF).
# Everything is a SQL expression returning VARCHAR (NULL = invalid/empty), so it
# stays lazy inside DuckDB. Rules are frozen by the test vectors: changing one
# changes every hash made with it, so treat any change as a major version.

.norm_types <- c("cpf", "cnpj", "cnpj_base", "cei", "nis", "ident_raiz", "name", "org_name", "date")

.int_sql_types <- c("TINYINT", "SMALLINT", "INTEGER", "BIGINT", "HUGEINT",
                    "UTINYINT", "USMALLINT", "UINTEGER", "UBIGINT")

.is_timestamp <- function(sql_type) grepl("^TIMESTAMP(_S|_MS|_NS)?$", sql_type)
.is_timestamptz <- function(sql_type) sql_type %in% c("TIMESTAMP WITH TIME ZONE", "TIMESTAMPTZ")

# DOUBLE/FLOAT/DECIMAL identifier columns (e.g. a CSV reader that read a PIS as
# decimal). Accepted only for identifier normalizers and plain hashing, and only
# when the value is a whole number below 2^53 (the largest range a DOUBLE holds
# exactly): converted through BIGINT, never through text ("123.0" would hash
# differently from "123"). Fractional, non-finite or >= 2^53 become NULL.
.is_float_type <- function(sql_type) {
  sql_type %in% c("DOUBLE", "FLOAT", "REAL", "FLOAT4", "FLOAT8") || grepl("^DECIMAL", sql_type)
}

.float_to_int_sql <- function(ident, sql_type) {
  lim <- "9007199254740992"  # 2^53
  if (grepl("^DECIMAL", sql_type)) {
    # exact decimal arithmetic: no rounding before the whole-number test
    return(sprintf("CASE WHEN %s = floor(%s) AND abs(%s) < %s THEN CAST(%s AS BIGINT) END",
                   ident, ident, ident, lim, ident))
  }
  d <- sprintf("CAST(%s AS DOUBLE)", ident)
  sprintf("CASE WHEN isfinite(%s) AND %s = floor(%s) AND abs(%s) < %s THEN CAST(%s AS BIGINT) END",
          d, d, d, d, lim, d)
}

# internal: all characters of `x` equal -> TRUE (placeholder IDs like 11111111111)
.all_same_sql <- function(x) {
  sprintf("length(replace(%s, substr(%s, 1, 1), '')) = 0", x, x)
}

# internal: text form of the column for digit-based normalizers
.as_text_sql <- function(ident, sql_type) {
  if (sql_type == "VARCHAR") ident else sprintf("CAST(%s AS VARCHAR)", ident)
}

.norm_cpf_sql <- function(txt) {
  d <- sprintf("regexp_replace(%s, '[^0-9]', '', 'g')", txt)
  p <- sprintf("lpad(%s, 11, '0')", d)
  # '*' = masked value (***.123.456-**): the few digits left are not a CPF
  sprintf("CASE WHEN contains(%s, '*') OR length(%s) = 0 OR length(%s) > 11 OR %s THEN NULL ELSE %s END",
          txt, d, d, .all_same_sql(p), p)
}

# NIS (also PIS/PASEP/NIT when 11 digits): digits only, left-padded to 11 because
# numeric storage drops leading zeros. Empty, masked ('*') or over 11 digits is
# invalid, and so is a single repeated digit (0, 00000000000: placeholders). No
# check-digit test.
.norm_nis_sql <- function(txt) {
  d <- sprintf("regexp_replace(%s, '[^0-9]', '', 'g')", txt)
  p <- sprintf("lpad(%s, 11, '0')", d)
  sprintf("CASE WHEN contains(%s, '*') OR length(%s) = 0 OR length(%s) > 11 OR %s THEN NULL ELSE %s END",
          txt, d, d, .all_same_sql(p), p)
}

# Identifier root (`type = "ident_raiz"`): digits only, the last `digits` characters (the check digits) removed,
# then leading zeros dropped, so the result is the text a BIGINT or an unpadded text code already has. Invalid
# (NULL): masked ('*'), empty, `digits` or fewer digits, or nothing but zeros left. No check-digit test.
.norm_ident_raiz_sql <- function(txt, digits) {
  d <- sprintf("regexp_replace(%s, '[^0-9]', '', 'g')", txt)
  n <- as.integer(digits)
  sprintf("CASE WHEN contains(%s, '*') OR length(%s) <= %d THEN NULL ELSE NULLIF(ltrim(substr(%s, 1, length(%s) - %d), '0'), '') END",
          txt, d, n, d, d, n)
}

# CNPJ root (first 8 characters, the company before its branch number). Same
# rules as .norm_cnpj_sql() with width 8: letters kept upper-cased (alphanumeric
# CNPJ), all-digit values left-padded (roots lose leading zeros in numeric
# storage), all-same-character placeholders are invalid, except 00000000: it is a
# real root (Banco do Brasil, 00.000.000/0001-91).
.norm_cnpj_base_sql <- function(txt) {
  s <- sprintf("upper(regexp_replace(%s, '[^0-9A-Za-z]', '', 'g'))", txt)
  p <- sprintf("CASE WHEN regexp_matches(%s, '^[0-9]+$') THEN lpad(%s, 8, '0') ELSE %s END",
               s, s, s)
  # length is tested BEFORE padding: lpad() silently truncates a longer string
  sprintf("CASE WHEN NOT contains(%s, '*') AND length(%s) <= 8 AND (length(%s) = 8 OR regexp_matches(%s, '^[0-9]+$')) AND length(%s) > 0 AND (NOT (%s) OR %s = '00000000') THEN %s ELSE NULL END",
          txt, s, s, s, s, .all_same_sql(p), p, p)
}

# CEI (12 digits): digits only, left-padded to 12, empty / masked / over 12
# digits / all-same-digit placeholders are invalid. Kept apart from CNPJ, which
# would pad a CEI to 14 and treat it as a company.
.norm_cei_sql <- function(txt) {
  d <- sprintf("regexp_replace(%s, '[^0-9]', '', 'g')", txt)
  p <- sprintf("lpad(%s, 12, '0')", d)
  sprintf("CASE WHEN contains(%s, '*') OR length(%s) = 0 OR length(%s) > 12 OR %s THEN NULL ELSE %s END",
          txt, d, d, .all_same_sql(p), p)
}

# Alphanumeric CNPJ (live since 2026-07) keeps its letters, upper-cased; an
# all-digit CNPJ is left-padded to 14 (leading zeros are lost in numeric
# storage). Anything that is not exactly 14 characters after that is invalid.
.norm_cnpj_sql <- function(txt) {
  s <- sprintf("upper(regexp_replace(%s, '[^0-9A-Za-z]', '', 'g'))", txt)
  p <- sprintf("CASE WHEN regexp_matches(%s, '^[0-9]+$') THEN lpad(%s, 14, '0') ELSE %s END",
               s, s, s)
  # length is tested BEFORE padding: lpad() silently truncates a longer string
  sprintf("CASE WHEN NOT contains(%s, '*') AND length(%s) <= 14 AND (length(%s) = 14 OR regexp_matches(%s, '^[0-9]+$')) AND length(%s) > 0 AND NOT (%s) THEN %s ELSE NULL END",
          txt, s, s, s, s, .all_same_sql(p), p)
}

# Lower-case, accents stripped, hyphen/underscore/slash -> space, everything
# else but a-z dropped, spaces collapsed. Particles (de, da, dos) are kept and
# word order is untouched. No validation of "is this a real name": only a value
# that is empty after cleaning becomes NULL (a text sentinel like "N/A" is the
# user's job to clean first - it can be a real surname).
.norm_name_sql <- function(ident) {
  s <- sprintf("lower(strip_accents(%s))", ident)
  s <- sprintf("regexp_replace(%s, '[-_/]', ' ', 'g')", s)
  s <- sprintf("regexp_replace(%s, '[^a-z ]', '', 'g')", s)
  sprintf("NULLIF(trim(regexp_replace(%s, '[ ]+', ' ', 'g')), '')", s)
}

# Organization name (razao social): lower-case, accents stripped, EVERY character
# that is not a-z/0-9 becomes a space (so "&", ".", "/" all separate words), spaces
# collapsed. Unlike .norm_name_sql() digits are kept: "Loja 1" and "Loja 2" are
# different companies. Legal suffixes (ltda, me, sa) are not stripped.
.norm_org_name_sql <- function(ident) {
  s <- sprintf("regexp_replace(lower(strip_accents(%s)), '[^a-z0-9]', ' ', 'g')", ident)
  sprintf("NULLIF(trim(regexp_replace(%s, '[ ]+', ' ', 'g')), '')", s)
}

# SQL expression of a DATE/TIMESTAMP value for a date-like column, shared by the
# date normalizer ('YYYY-MM-DD') and strip_day() ('YYYY-MM'). DATE/TIMESTAMP
# need no format; text and integer dates REQUIRE an explicit strptime format:
# guessing 05/03/2024 as day/month vs month/day would silently corrupt hashes.
# A value that does not match the format becomes NULL (try_strptime), never an
# error mid-query.
.date_value_sql <- function(ident, sql_type, format, col) {
  if (sql_type == "DATE" || .is_timestamp(sql_type)) return(ident)
  # an instant has no calendar date until a zone is chosen: fix it to UTC rather
  # than the session's time zone, so the result never depends on the machine
  if (.is_timestamptz(sql_type)) return(sprintf("(%s AT TIME ZONE 'UTC')", ident))
  if (!(sql_type == "VARCHAR" || sql_type %in% .int_sql_types)) {
    stop("column `", col, "` has type ", sql_type, ", not supported as a date; ",
         "supported: DATE, TIMESTAMP, TIMESTAMPTZ, VARCHAR and integer columns")
  }
  if (is.null(format) || is.na(format) || !nzchar(format)) {
    stop("column `", col, "` is ", sql_type, " and is used as a date: give its ",
         "date format (e.g. \"%d/%m/%Y\" or \"%Y%m%d\"). The package never guesses ",
         "day/month order.")
  }
  if (!grepl("^[%A-Za-z0-9/.:_ -]+$", format)) {
    stop("column `", col, "`: invalid date format '", format, "'")
  }
  sprintf("try_strptime(trim(%s), '%s')", .as_text_sql(ident, sql_type), format)
}

# SQL text of a date written with `out`, e.g. "%Y-%m"
.date_part_sql <- function(ident, sql_type, format, col, out) {
  sprintf("strftime(%s, '%s')", .date_value_sql(ident, sql_type, format, col), out)
}

# output format of each date-reducing action
.date_outputs <- c(remove_day = "%Y-%m", remove_day_month = "%Y")

.norm_date_sql <- function(ident, sql_type, format, col) {
  .date_part_sql(ident, sql_type, format, col, "%Y-%m-%d")
}

# internal: SQL expression (VARCHAR, NULL when invalid) normalizing one column.
.norm_sql <- function(type, col, sql_type, format = NULL, digits = NULL) {
  ident <- paste0('"', gsub('"', '""', col), '"')
  ok <- switch(type,
    cpf  = , cnpj = , cnpj_base = , cei = , nis = , ident_raiz =
      sql_type %in% c("VARCHAR", .int_sql_types) || .is_float_type(sql_type),
    name = , org_name = sql_type == "VARCHAR",
    date = sql_type %in% c("VARCHAR", "DATE", .int_sql_types) || .is_timestamp(sql_type) ||
      .is_timestamptz(sql_type),
    stop("unknown normalization type '", type, "'; use one of: ",
         paste(.norm_types, collapse = ", ")))
  if (!ok) {
    stop("column `", col, "` has type ", sql_type, ", not supported for type = \"",
         type, "\"")
  }
  if (type == "ident_raiz" && (is.null(digits) || length(digits) != 1 || is.na(digits))) {
    stop("column `", col, "`: type = \"ident_raiz\" needs `digits` (how many check digits to cut)")
  }
  if (.is_float_type(sql_type)) {
    ident <- .float_to_int_sql(ident, sql_type)
    sql_type <- "BIGINT"
  }
  switch(type,
    cpf  = .norm_cpf_sql(.as_text_sql(ident, sql_type)),
    cnpj = .norm_cnpj_sql(.as_text_sql(ident, sql_type)),
    cnpj_base = .norm_cnpj_base_sql(.as_text_sql(ident, sql_type)),
    cei  = .norm_cei_sql(.as_text_sql(ident, sql_type)),
    nis  = .norm_nis_sql(.as_text_sql(ident, sql_type)),
    ident_raiz = .norm_ident_raiz_sql(.as_text_sql(ident, sql_type), digits),
    name = .norm_name_sql(ident),
    org_name = .norm_org_name_sql(ident),
    date = .norm_date_sql(ident, sql_type, format, col))
}

# internal: validate the optional `types`/`formats` named vectors against the
# columns being hashed; returns both as named character vectors (possibly empty).
.check_norm_args <- function(types, formats, cols_chr, digits = NULL) {
  types <- if (is.null(types)) character() else tolower(trimws(types))
  formats <- if (is.null(formats)) character() else formats
  if (length(types) && (is.null(names(types)) || anyNA(names(types)))) {
    stop("`types` must be a named character vector (names = columns)")
  }
  extra <- setdiff(names(types), cols_chr)
  if (length(extra)) {
    stop("`types` names columns that are not being hashed: ", paste(extra, collapse = ", "))
  }
  bad <- setdiff(types, .norm_types)
  if (length(bad)) {
    stop("unknown normalization type(s): ", paste(unique(bad), collapse = ", "),
         "\n  supported: ", paste(.norm_types, collapse = ", "))
  }
  extra_f <- setdiff(names(formats), names(types)[types == "date"])
  if (length(extra_f)) {
    stop("`formats` only applies to columns with type \"date\"; got: ",
         paste(extra_f, collapse = ", "))
  }
  digits <- if (is.null(digits)) integer() else digits
  if (length(digits) && (is.null(names(digits)) || anyNA(names(digits)))) {
    stop("`digits` must be a named integer vector (names = columns)")
  }
  extra_d <- setdiff(names(digits), names(types)[types == "ident_raiz"])
  if (length(extra_d)) {
    stop("`digits` only applies to columns with type \"ident_raiz\"; got: ", paste(extra_d, collapse = ", "))
  }
  need <- setdiff(names(types)[types == "ident_raiz"], names(digits))
  if (length(need)) {
    stop("type \"ident_raiz\" needs `digits` (how many check digits to cut); missing for: ", paste(need, collapse = ", "))
  }
  if (length(digits) && (anyNA(digits) || any(digits < 1) || any(digits != round(digits)))) {
    stop("`digits` must be whole numbers of at least 1")
  }
  list(types = types, formats = formats, digits = digits)
}

#' Normalization rules applied before hashing
#'
#' [apply_actions()], through the `type` of a `hash` row, can normalize a column to one canonical text
#' form **before** hashing, so the same real-world value always gives the same
#' hash, whatever its storage type or formatting. A column with no type is
#' hashed exactly as stored. Normalization runs inside DuckDB, so it stays
#' lazy.
#'
#' The identifier types are Brazilian:
#'
#' | `type` | Portuguese name | Meaning |
#' |---|---|---|
#' | `cpf` | Cadastro de Pessoas Físicas (CPF) | taxpayer number of a person, 11 digits |
#' | `cnpj` | Cadastro Nacional da Pessoa Jurídica (CNPJ) | registry number of a company or other legal entity, 14 characters |
#' | `cnpj_base` | CNPJ root | first 8 characters of a CNPJ: the company, whatever the branch |
#' | `cei` | Cadastro Específico do INSS (CEI) | registry number of employers without a CNPJ and of construction works, at the National Social Security Institute (INSS), 12 digits |
#' | `nis` | Número de Identificação Social (NIS) | social identification number of a person, 11 digits |
#' | `ident_raiz` | identifier root | a numeric code with check digits at the end, without them (e.g. the family code of the CadÚnico, whose last two digits are check digits); the number of digits to cut is the `digits` of the action |
#'
#' | `type` | Column types | Input example | Rule | Output |
#' |---|---|---|---|---|
#' | `cpf` | text, integer | `"123.456.789-09"`, `12345678909` | Keep digits only | `12345678909` |
#' | `cpf` | text, integer | `1234567890` (zero lost) | Left-pad to 11 | `01234567890` |
#' | `cpf` | text | `"***.123.456-**"` (any `*`, i.e. masked) | Invalid | `NULL` |
#' | `cpf` | text, integer | `""`, `00000000000`, `11111111111`, over 11 digits | Invalid | `NULL` |
#' | `cnpj` | text, integer | `"12.345.678/0001-95"` | Keep digits, left-pad to 14 | `12345678000195` |
#' | `cnpj` | text | `"12.ABC.345/01DE-35"` | Upper-case, keep `0-9A-Z`, no padding | `12ABC34501DE35` |
#' | `cnpj` | text, integer | contains `*` (masked), not 14 characters after cleaning, or all the same character | Invalid | `NULL` |
#' | `cnpj_base` | text, integer | `"12.345.678"`, `12345678` | Keep digits, left-pad to 8 | `12345678` |
#' | `cnpj_base` | text, integer | `345678` (zeros lost) | Left-pad to 8 | `00345678` |
#' | `cnpj_base` | text | `"12.abc.345"` (alphanumeric) | Upper-case, keep `0-9A-Z`, no padding | `12ABC345` |
#' | `cnpj_base` | text, integer | `"00.000.000"`, `0` (Banco do Brasil) | Valid, left-pad to 8 | `00000000` |
#' | `cnpj_base` | text, integer | contains `*`, not 8 characters after cleaning, `""`, any other value of one repeated character | Invalid | `NULL` |
#' | `cei` | text, integer | `"12.345.67890/12"`, `123456789012` | Keep digits only | `123456789012` |
#' | `cei` | text, integer | `12345678901` (zero lost) | Left-pad to 12 | `012345678901` |
#' | `cei` | text, integer | `""`, any `*`, over 12 digits, `000000000000`, any value of one repeated digit | Invalid | `NULL` |
#' | `nis` | text, integer | `"123.45678.90-1"`, `12345678901` | Keep digits only | `12345678901` |
#' | `nis` | text, integer | `1234567890` (zero lost) | Left-pad to 11 | `01234567890` |
#' | `nis` | text, integer | `""`, any `*` (masked), over 11 digits, `0`, `00000000000`, any value of one repeated digit | Invalid | `NULL` |
#' | `ident_raiz` | text, integer | `1234567890` with `digits = 2` | Keep digits only, cut the last `digits`, drop leading zeros | `12345678` |
#' | `ident_raiz` | text, integer | `"0012345678"` with `digits = 2` | Leading zeros dropped after the cut, so it hashes like the integer `123456` | `123456` |
#' | `ident_raiz` | text, integer | `""`, any `*` (masked), `digits` digits or fewer, only zeros left after the cut | Invalid | `NULL` |
#' | `name` | text | `"  José d'Ávila-Silva  "` | Strip accents, lower-case, `-` `_` `/` to space, delete other characters, collapse spaces, trim | `jose davila silva` |
#' | `name` | text | `""`, or only symbols and digits | Empty after cleaning | `NULL` |
#' | `org_name` | text | `"Padaria São João Ltda."` | Strip accents, lower-case, every character other than `a-z` `0-9` to space, collapse spaces, trim; digits kept | `padaria sao joao ltda` |
#' | `org_name` | text | `"Loja 1 Ltda"`, `"A&B Comércio ME"` | Digits kept; `&` `.` `/` `-` separate words | `loja 1 ltda`, `a b comercio me` |
#' | `org_name` | text | `""`, or only symbols | Empty after cleaning | `NULL` |
#' | `date` | `DATE` | `2024-03-05` | Format as ISO | `2024-03-05` |
#' | `date` | `TIMESTAMP` | `2024-03-05 14:30:00` | Drop the time | `2024-03-05` |
#' | `date` | `TIMESTAMPTZ` | `2024-03-05 23:30:00-03` | Convert to UTC, then drop the time | `2024-03-06` |
#' | `date` | text, integer | `"05/03/2024"` with `format = "%d/%m/%Y"` | Parse with the given format | `2024-03-05` |
#' | `date` | text, integer | `20240305` with `format = "%Y%m%d"` | Parse with the given format | `2024-03-05` |
#' | `date` | text, integer | no `format` given | Error: the package never guesses day/month order | stops |
#' | `date` | text, integer | does not match the format | Invalid | `NULL` |
#'
#' `DOUBLE`, `FLOAT` and `DECIMAL` columns are accepted by the identifier types
#' (`cpf`, `cnpj`, `cnpj_base`, `cei`, `nis`, `ident_raiz`) and by plain hashing, but only for
#' whole numbers below 2^53 = 9,007,199,254,740,992 (a number of 16 digits):
#' they are converted through `BIGINT` (never through text, which would give
#' `"123.0"`). A fractional, non-finite or larger value is invalid.
#'
#' Invalid values become `NULL` and are not hashed: the output is `NULL` too.
#' In a database join `NULL` matches nothing, so missing or invalid values do
#' not join to each other (a `dplyr` join of collected data frames does match
#' `NA` with `NA`, unless `na_matches = "never"`). Use [normalization_report()]
#' to count them.
#'
#' Because `00000000` is a real CNPJ root, a root of `0` used in a source as a
#' placeholder for "missing" is hashed as that company: clean it before.
#'
#' @section TIMESTAMPTZ and ICU:
#' `TIMESTAMP WITH TIME ZONE` columns are converted to UTC with DuckDB's ICU
#' extension. With the R client on Windows, ICU auto-loading in the middle of the
#' first such query can crash R or fail with a binder error; run
#' `DBI::dbExecute(con, "LOAD icu")` right after connecting.
#'
#' @section What is deliberately not done:
#' - Names are not validated. Text such as `"N/A"` is not treated as missing
#'   (it can be a real surname): clean such sentinels before hashing. Particles
#'   (`de`, `da`, `dos`) are kept and word order is not changed.
#' - `org_name` does not strip legal suffixes (`ltda`, `me`, `sa`) or expand
#'   abbreviations, and does not treat placeholders as missing. Use it for
#'   company names (razão social); `name` deletes digits, so `"Loja 1"` and
#'   `"Loja 2"` would collide.
#' - CPF/CNPJ check digits are not verified. `cnpj_base` and `cei` are distinct
#'   types: a CEI under `type = "cnpj"` is padded to 14 and treated as a company.
#' - Partially masked CPFs/CNPJs (such as `***.123.456-**`, as published in
#'   some open data) become `NULL` under `type = "cpf"`/`"cnpj"`: only a few
#'   digits remain, and padding them would invent a different, wrong CPF. To
#'   hash the masked text itself, leave `type` empty (the masked text is not a
#'   unique identifier, so equal masks join unrelated people).
#' - Sentinel dates such as `1900-01-01` are valid dates and are hashed.
#' - No time-of-day handling: timestamps are cut to the date.
#' - NIS check digits are not verified. PIS/PASEP/NIT have no alias: use
#'   `type = "nis"` for them only when they are 11 digits in the same layout
#'   (an alias would silently make them share hashes). Other identifiers are not
#'   normalized.
#'
#' @section Stability:
#' These rules are part of the hash contract. Changing any of them changes
#' every hash made with it, so a change is a major version.
#'
#' @name normalization
#' @seealso [apply_actions()], [action_table], [normalization_report()], [hash_format]
NULL
