# Log to databases via DBI

Log to a database table with any **DBI** compatible backend. Please be
aware that AppenderDbi does *not* support case sensitive / quoted column
names, and you advised to only use all-lowercase names for custom fields
(see `...` argument of
[lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)).
When appending to a database table all LogEvent values for which a
column exists in the target table will be appended, all others are
ignored.

**NOTE**: AppenderDbi works reliable for most databases, but is still
considered **experimental**, especially because the configuration is
excessively complicated. Expect **breaking changes** to AppenderDbi in
the future.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## Buffered Logging

By default, AppenderDbi writes each LogEvent directly to the target
database which can be relatively slow. To improve performance it is
possible to tell AppenderDbi to buffer db writes by setting
`buffer_size` to something greater than `0`. This buffer is written to
the database whenever it is full (`buffer_size`), whenever a LogEvent
with a level of `fatal` or `error` is encountered (`flush_threshold`),
or when the Appender is garbage collected (`flush_on_exit`), i.e. when
you close the R session or shortly after you remove the Appender object
via [`rm()`](https://rdrr.io/r/base/rm.html).

## Creating a New Appender

An AppenderDbi is linked to a database table via its `table` argument.
If the table does not exist it is created either when the Appender is
first instantiated or (more likely) when the first LogEvent would be
written to that table. Rather than to rely on this feature, it is
recommended that you create the target table first using an
`SQL CREATE TABLE` statement as this is safer and more flexible. See
also
[LayoutDbi](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md).

## Choosing the correct DBI Layout

Layouts for relational database tables are tricky as they have very
strict column types and further restrictions. On top of that
implementation details vary between database backends.

To make setting up `AppenderDbi` as painless as possible, the helper
function
[`select_dbi_layout()`](https://s-fleck.github.io/lgrExtra/reference/select_dbi_layout.md)
tries to automatically determine sensible
[LayoutDbi](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)
settings based on `conn` and - if it exists in the database already -
`table`. If `table` does not exist in the database and you start
logging, a new table will be created with the `col_types` from `layout`.

## Config Files

In config files for `lgr::load_config()` (requires lgr 0.6.0), `conn` is
the name of a function that returns the connection:

    appenders:
      db:
        class: lgrExtra::AppenderDbi
        conn: { ref: "mypkg::connect_log_db" }
        table: log

    loggers:
      root:
        appenders: db

The function is called once, without arguments, when the Appender is
created. It should return a new connection on each call, because the
Appender closes the connection when it is removed, for example when
another config is loaded. If the function returns a connection that is
also used elsewhere, set `close_on_exit: false`.

`load_config()` creates all appenders of a config, also those that no
logger uses. If the database cannot be reached, it fails and no logger
is modified. Set `enabled: false` for the appender to prevent this.
`lgr::validate_config()` does not connect to the database.

## See also

Other Appenders:
[`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md),
[`AppenderDynatrace`](https://s-fleck.github.io/lgrExtra/reference/AppenderDynatrace.md),
[`AppenderElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/AppenderElasticSearch.md),
[`AppenderGmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderGmail.md),
[`AppenderPool`](https://s-fleck.github.io/lgrExtra/reference/AppenderPool.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md),
[`AppenderSyslog`](https://s-fleck.github.io/lgrExtra/reference/AppenderSyslog.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\> `AppenderDbi`

## Active bindings

- `conn`:

  a [DBI connection](https://dbi.r-dbi.org/reference/dbConnect.html)

- `close_on_exit`:

  `TRUE` or `FALSE`. Close the Database connection when the Logger is
  removed?

- `col_types`:

  a named `character` vector providing information about the column
  types in the database. How the column types are reported depends on
  the database driver. For example, SQLite returns human readable data
  types (character, double, ...) while IBM DB2 returns numeric codes
  representing the data type.

- `table`:

  a `character` scalar or a
  [DBI::Id](https://dbi.r-dbi.org/reference/Id.html) specifying the
  target database table

- `table_name`:

  `character` scalar. Like `$table`, but always returns a `character`
  scalar

- `table_id`:

  [`DBI::Id`](https://dbi.r-dbi.org/reference/Id.html). Like `$table`,
  but always returns a
  [DBI::Id](https://dbi.r-dbi.org/reference/Id.html)

## Methods

### Public methods

- [`AppenderDbi$new()`](#method-AppenderDbi-new)

- [`AppenderDbi$set_close_on_exit()`](#method-AppenderDbi-set_close_on_exit)

- [`AppenderDbi$set_conn()`](#method-AppenderDbi-set_conn)

- [`AppenderDbi$show()`](#method-AppenderDbi-show)

- [`AppenderDbi$flush()`](#method-AppenderDbi-flush)

Inherited methods

- [`lgr::Filterable$add_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-add_filter)
- [`lgr::Filterable$filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-filter)
- [`lgr::Filterable$remove_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-remove_filter)
- [`lgr::Filterable$set_filters()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-set_filters)
- [`lgr::Appender$set_layout()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_layout)
- [`lgr::Appender$set_threshold()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_threshold)
- [`lgr::AppenderMemory$append()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-append)
- [`lgr::AppenderMemory$clear()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-clear)
- [`lgr::AppenderMemory$format()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-format)
- [`lgr::AppenderMemory$set_buffer_size()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_buffer_size)
- [`lgr::AppenderMemory$set_flush_on_exit()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_on_exit)
- [`lgr::AppenderMemory$set_flush_on_rotate()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_on_rotate)
- [`lgr::AppenderMemory$set_flush_threshold()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_threshold)
- [`lgr::AppenderMemory$set_should_flush()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_should_flush)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    AppenderDbi$new(
      conn,
      table,
      threshold = NA_integer_,
      layout = select_dbi_layout(conn, table),
      close_on_exit = TRUE,
      buffer_size = 0,
      flush_threshold = "error",
      flush_on_exit = TRUE,
      flush_on_rotate = TRUE,
      should_flush = NULL,
      filters = NULL
    )

#### Arguments

- `conn`:

  a [DBI connection](https://dbi.r-dbi.org/reference/dbConnect.html), or
  a `function` without arguments that returns one. See section *Config
  Files*.

- `table`:

  see section *Fields*

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)

- `close_on_exit`:

  `TRUE` or `FALSE`. Close the database connection when the Appender is
  removed? Use `FALSE` if the connection is also used elsewhere.

------------------------------------------------------------------------

### Method `set_close_on_exit()`

#### Usage

    AppenderDbi$set_close_on_exit(x)

------------------------------------------------------------------------

### Method `set_conn()`

#### Usage

    AppenderDbi$set_conn(conn)

------------------------------------------------------------------------

### Method `show()`

#### Usage

    AppenderDbi$show(threshold = NA_integer_, n = 20)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderDbi$flush()

## Examples

``` r
if (requireNamespace("RSQLite")){
  app <- AppenderDbi$new(
    conn = DBI::dbConnect(RSQLite::SQLite(), dbname = ":memory:"),
    table = "log"
   )

  lg <- lgr::get_logger("test/dbi")$
    add_appender(app, "db")$
    set_propagate(FALSE)
  lg$info("test")
  print(lg$appenders[[1]]$data)

  invisible(lg$config(NULL))  # cleanup
}
#> Loading required namespace: RSQLite
#> creating 'log' with columns: level integer, timestamp TEXT, logger TEXT, caller TEXT, msg TEXT
#>   level           timestamp   logger caller  msg
#> 1   400 2026-12-24 08:25:55 test/dbi   eval test
```
