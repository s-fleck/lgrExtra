# Log to databases via pool

Log to a database table using a connection pool from the **pool**
package. This provides better performance and connection management
compared to direct DBI connections, especially for applications with
concurrent users. Like AppenderDbi, it does *not* support case sensitive
/ quoted column names, and you are advised to only use all-lowercase
names for custom fields (see `...` argument of
[lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)).

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## Benefits of Pooled Connections

Using connection pools instead of direct DBI connections provides
several advantages:

- Connections are reused rather than created for each query

- Connection management is automated (creation, validation, destruction)

- Better handles concurrent requests in multi-user applications

- Improves overall performance by reducing connection overhead

## Buffered Logging

Like AppenderDbi, AppenderPool supports buffered logging by setting
`buffer_size` to something greater than `0`. This buffer is written to
the database whenever it is full (`buffer_size`), whenever a LogEvent
with a level of `fatal` or `error` is encountered (`flush_threshold`),
or when the Appender is garbage collected (`flush_on_exit`).

## Creating a New Appender

An AppenderPool is linked to a database table via its `table` argument.
If the table does not exist it is created either when the Appender is
first instantiated or when the first LogEvent would be written to that
table. It is recommended to create the target table first using an
`SQL CREATE TABLE` statement for more control and safety.

## Config Files

In config files for `lgr::load_config()` (requires lgr 0.6.0), `pool` is
the name of a function that returns the pool:

    appenders:
      db:
        class: lgrExtra::AppenderPool
        pool: { ref: "mypkg::get_pool" }
        table: log

    loggers:
      root:
        appenders: db

The function is called once, without arguments, when the Appender is
created. It may return a pool that is also used elsewhere, because the
Appender does not close it by default. If the function creates a pool
that only this Appender uses, set `close_on_exit: true`, so that the
pool is closed when the Appender is removed or cannot be created.

`load_config()` creates all appenders of a config, also those that no
logger uses. If the database cannot be reached, it fails and no logger
is modified. Set `enabled: false` for the appender to prevent this.
`lgr::validate_config()` does not connect to the database.

## See also

Other Appenders:
[`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md),
[`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md),
[`AppenderDynatrace`](https://s-fleck.github.io/lgrExtra/reference/AppenderDynatrace.md),
[`AppenderElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/AppenderElasticSearch.md),
[`AppenderGmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderGmail.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md),
[`AppenderSyslog`](https://s-fleck.github.io/lgrExtra/reference/AppenderSyslog.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\> `AppenderPool`

## Active bindings

- `pool`:

  a [pool connection](http://rstudio.github.io/pool/reference/dbPool.md)

- `close_on_exit`:

  `TRUE` or `FALSE`. Close the pool connection when the Logger is
  removed? Usually not necessary as pools manage their own lifecycle.

- `col_types`:

  a named `character` vector providing information about the column
  types in the database.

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

- [`AppenderPool$new()`](#method-AppenderPool-new)

- [`AppenderPool$set_close_on_exit()`](#method-AppenderPool-set_close_on_exit)

- [`AppenderPool$set_pool()`](#method-AppenderPool-set_pool)

- [`AppenderPool$show()`](#method-AppenderPool-show)

- [`AppenderPool$flush()`](#method-AppenderPool-flush)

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

    AppenderPool$new(
      pool,
      table,
      threshold = NA_integer_,
      layout = select_pool_layout(pool, table),
      close_on_exit = FALSE,
      buffer_size = 0,
      flush_threshold = "error",
      flush_on_exit = TRUE,
      flush_on_rotate = TRUE,
      should_flush = NULL,
      filters = NULL
    )

#### Arguments

- `pool`:

  a [pool](http://rstudio.github.io/pool/reference/dbPool.md), or a
  `function` without arguments that returns one. See section *Config
  Files*.

- `table`:

  see section *Fields*

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)

- `close_on_exit`:

  `TRUE` or `FALSE`. Close the pool when the Appender is removed? Only
  use `TRUE` if the pool is not used elsewhere.

------------------------------------------------------------------------

### Method `set_close_on_exit()`

#### Usage

    AppenderPool$set_close_on_exit(x)

------------------------------------------------------------------------

### Method `set_pool()`

#### Usage

    AppenderPool$set_pool(pool)

------------------------------------------------------------------------

### Method `show()`

#### Usage

    AppenderPool$show(threshold = NA_integer_, n = 20)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderPool$flush()

## Examples

``` r
if (requireNamespace("RSQLite") && requireNamespace("pool")){
  pool <- pool::dbPool(
    drv = RSQLite::SQLite(),
    dbname = ":memory:"
  )

  app <- AppenderPool$new(
    pool = pool,
    table = "log"
  )

  lg <- lgr::get_logger("test/pool")$
    add_appender(app, "db")$
    set_propagate(FALSE)
  lg$info("test")
  print(lg$appenders[[1]]$data)

  invisible(lg$config(NULL)) # cleanup
  pool::poolClose(pool)
}
#> Loading required namespace: pool
#> creating 'log' with columns: level integer, timestamp TEXT, logger TEXT, caller TEXT, msg TEXT
#>   level           timestamp    logger caller  msg
#> 1   400 2026-12-24 08:44:32 test/pool   eval test
```
