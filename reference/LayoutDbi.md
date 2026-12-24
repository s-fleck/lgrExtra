# Format log events for output to databases

LayoutDbi can contain `col_types` that
[AppenderDbi](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md)
can use to create new database tables; however, it is safer and more
flexible to set up the log table up manually with an `SQL CREATE TABLE`
statement instead.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html) and
can used as a Layout by an
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html).

## Details

The LayoutDbi parameters `fmt`, `timestamp_fmt`, `colors` and
`pad_levels` are only applied for for console output via the `$show()`
method and do not influence database inserts in any way. The inserts are
pre-processed by the methods `$format_data()`, `$format_colnames` and
`$format_tablenames`.

It does not format LogEvents directly, but their `data.table`
representations (see
[lgr::as.data.table.LogEvent](https://s-fleck.github.io/lgr/reference/as.data.frame.LogEvent.html)),
as well as column- and table names.

## Database Specific Layouts

Different databases have different data types and features. Currently
the following `LayoutDbi` subclasses exist that deal with specific
databases, but this list is expected to grow as lgrExtra matures:

- `LayoutSqlite`: For SQLite databases

- `LayoutPostgres`: for Postgres databases

- `LayoutMySql`: for MySQL databases

- `LayoutDb2`: for DB2 databases

The utility function
[`select_dbi_layout()`](https://s-fleck.github.io/lgrExtra/reference/select_dbi_layout.md)
tries returns the appropriate Layout for a DBI connection, but this does
not work for odbc and JDBC connections where you have to specify the
layout manually.

For creating custom DB-specific layouts it should usually be enough to
create an [R6::R6](https://r6.r-lib.org/reference/R6Class.html) class
that inherits from `LayoutDbi` and choosing different defaults for
`$format_table_name`, `$format_colnames` and `$format_data`.

## Storing Custom Fields as JSON

`serialized_cols` defines text columns that store several fields of an
event as JSON. It is either

- the name of one column, e.g. `"fields"`, as a shortcut for
  `list(fields = SerializerJson$new())`, or

- a named `list` of
  [Serializer](https://s-fleck.github.io/lgrExtra/reference/Serializer.md)
  objects. The names are the names of the columns. Custom serializers
  must inherit from
  [Serializer](https://s-fleck.github.io/lgrExtra/reference/Serializer.md).

With the shortcut, the column receives `rawMsg` and all atomic custom
fields of the event, also those that have a column of their own, but no
`list` values. The column must exist in the database table, or be part
of `col_types` if the table is created by the appender.

`LayoutPostgres`, `LayoutMySql`, `LayoutRjdbc` and `LayoutRjdbcDb2` do
not have the argument `serialized_cols`.

## Config Files

In config files for `lgr::load_config()` (requires lgr 0.6.0),
`col_types` is a mapping and `serialized_cols` the name of one column:

    appenders:
      db:
        class: lgrExtra::AppenderDbi
        conn: { ref: "mypkg::connect_log_db" }
        table: log
        layout:
          class: lgrExtra::LayoutSqlite
          col_types:
            level: integer
            timestamp: TEXT
            logger: TEXT
            msg: TEXT
            fields: TEXT
          serialized_cols: fields

    loggers:
      root:
        appenders: db

## See also

[`select_dbi_layout()`](https://s-fleck.github.io/lgrExtra/reference/select_dbi_layout.md),
[DBI::DBI](https://dbi.r-dbi.org/reference/DBI-package.html),

Other Layout:
[`LayoutElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/LayoutElasticSearch.md)

## Super classes

[`lgr::Layout`](https://s-fleck.github.io/lgr/reference/Layout.html) -\>
[`lgr::LayoutFormat`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html)
-\> `LayoutDbi`

## Public fields

- `format_table_name`:

  a `function` to format the table name before inserting to the
  database. The function will be applied to the `$table_name` before
  inserting into the database. For example some, databases prefer all
  lowercase names, some uppercase. SQL updates should be case-agnostic,
  but sadly in practice not all DBI backends behave consistently in this
  regard.

- `format_colnames`:

  a `function` to format the column names before inserting to the
  database. The function will be applied to the column names of the data
  frame to be inserted into the database.

- `format_data`:

  a `function` to format the data before inserting into the database.
  The function will be applied to the whole data frame.

## Active bindings

- `col_types`:

  a named `character` vector of column types supported by the target
  database. If not `NULL` this is used by
  [AppenderDbi](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md)
  or similar Appenders to create a new database table on instantiation
  of the Appender. If the target database table already exists,
  `col_types` is not used.

- `serialized_cols`:

  a named `list` of
  [Serializer](https://s-fleck.github.io/lgrExtra/reference/Serializer.md)
  objects. The names are the columns that contain data that has been
  serialized to JSON strings

- `col_names`:

  column names of the target table (the same as `names(lo$col_types)`)

## Methods

### Public methods

- [`LayoutDbi$new()`](#method-LayoutDbi-new)

- [`LayoutDbi$set_col_types()`](#method-LayoutDbi-set_col_types)

- [`LayoutDbi$set_serialized_cols()`](#method-LayoutDbi-set_serialized_cols)

- [`LayoutDbi$sql_create_table()`](#method-LayoutDbi-sql_create_table)

- [`LayoutDbi$toString()`](#method-LayoutDbi-toString)

- [`LayoutDbi$clone()`](#method-LayoutDbi-clone)

Inherited methods

- [`lgr::Layout$set_excluded_fields()`](https://s-fleck.github.io/lgr/reference/Layout.html#method-set_excluded_fields)
- [`lgr::LayoutFormat$format_event()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-format_event)
- [`lgr::LayoutFormat$read()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-read)
- [`lgr::LayoutFormat$set_colors()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-set_colors)
- [`lgr::LayoutFormat$set_fmt()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-set_fmt)
- [`lgr::LayoutFormat$set_pad_levels()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-set_pad_levels)
- [`lgr::LayoutFormat$set_timestamp_fmt()`](https://s-fleck.github.io/lgr/reference/LayoutFormat.html#method-set_timestamp_fmt)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    LayoutDbi$new(
      col_types = c(level = "integer", timestamp = "timestamp", logger = "varchar(256)",
        caller = "varchar(256)", msg = "varchar(2048)", rawMsg = "varchar(2048)"),
      serialized_cols = NULL,
      fmt = "%L [%t] %m  %f",
      timestamp_fmt = "%Y-%m-%d %H:%M:%S",
      colors = getOption("lgr.colors", list()),
      pad_levels = "right",
      format_table_name = identity,
      format_colnames = identity,
      format_data = data.table::as.data.table
    )

------------------------------------------------------------------------

### Method `set_col_types()`

Set the column types

#### Usage

    LayoutDbi$set_col_types(x)

#### Arguments

- `x`:

  a named `character` vector, a named `list` of `character` scalars, or
  `NULL`

------------------------------------------------------------------------

### Method `set_serialized_cols()`

Set the columns that store several fields as JSON

#### Usage

    LayoutDbi$set_serialized_cols(x)

#### Arguments

- `x`:

  the name of one column, a named `list` of
  [Serializer](https://s-fleck.github.io/lgrExtra/reference/Serializer.md)
  objects, or `NULL`. See section *Storing Custom Fields as JSON*.

------------------------------------------------------------------------

### Method `sql_create_table()`

#### Usage

    LayoutDbi$sql_create_table(table)

------------------------------------------------------------------------

### Method [`toString()`](https://rdrr.io/r/base/toString.html)

#### Usage

    LayoutDbi$toString()

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    LayoutDbi$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
