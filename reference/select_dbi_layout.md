# Automatically select appropriate layout for logging to a database

Selects an appropriate Layout for a database table based on a DBI
connection and - if it already exists in the database - the table
itself.

## Usage

``` r
select_dbi_layout(conn, table, ...)
```

## Arguments

- conn:

  a [DBI connection](https://dbi.r-dbi.org/reference/dbConnect.html)

- table:

  a `character` scalar. The name of the table to log to.

- ...:

  passed on to the appropriate `LayoutDbi` subclass constructor.
