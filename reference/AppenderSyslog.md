# Log to the POSIX system log

An Appender that writes to the syslog on supported POSIX platforms.
Requires the rsyslog package.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## See also

[lgr::LayoutFormat](https://s-fleck.github.io/lgr/reference/LayoutFormat.html),
[lgr::LayoutGlue](https://s-fleck.github.io/lgr/reference/LayoutGlue.html)

Other Appenders:
[`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md),
[`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md),
[`AppenderDynatrace`](https://s-fleck.github.io/lgrExtra/reference/AppenderDynatrace.md),
[`AppenderElasticSearch`](https://s-fleck.github.io/lgrExtra/reference/AppenderElasticSearch.md),
[`AppenderGmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderGmail.md),
[`AppenderPool`](https://s-fleck.github.io/lgrExtra/reference/AppenderPool.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\> `AppenderSyslog`

## Public fields

- `syslog_levels.`:

  Either a named `character` vector or a `function` mapping lgr
  [lgr::log_levels](https://s-fleck.github.io/lgr/reference/get_log_levels.html)
  to rsyslog log levels. See `$set_syslog_levels()`.

## Active bindings

- `identifier`:

  `character` scalar. A string identifying the process; if `NULL`
  defaults to the logger name

- `syslog_levels.`:

  Either a named `character` vector or a `function` mapping lgr
  [lgr::log_levels](https://s-fleck.github.io/lgr/reference/get_log_levels.html)
  to rsyslog log levels. See `$set_syslog_levels()`.

## Methods

### Public methods

- [`AppenderSyslog$new()`](#method-AppenderSyslog-new)

- [`AppenderSyslog$append()`](#method-AppenderSyslog-append)

- [`AppenderSyslog$set_syslog_levels()`](#method-AppenderSyslog-set_syslog_levels)

- [`AppenderSyslog$set_identifier()`](#method-AppenderSyslog-set_identifier)

Inherited methods

- [`lgr::Filterable$add_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-add_filter)
- [`lgr::Filterable$filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-filter)
- [`lgr::Filterable$remove_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-remove_filter)
- [`lgr::Filterable$set_filters()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-set_filters)
- [`lgr::Appender$format()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-format)
- [`lgr::Appender$set_layout()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_layout)
- [`lgr::Appender$set_threshold()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_threshold)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    AppenderSyslog$new(
      identifier = NULL,
      threshold = NA_integer_,
      layout = LayoutFormat$new("%m"),
      filters = NULL,
      syslog_levels = c(CRITICAL = "fatal", ERR = "error", WARNING = "warn", INFO = "info",
        DEBUG = "debug", DEBUG = "trace")
    )

------------------------------------------------------------------------

### Method [`append()`](https://rdrr.io/r/base/append.html)

#### Usage

    AppenderSyslog$append(event)

------------------------------------------------------------------------

### Method `set_syslog_levels()`

Define conversion between lgr and syslog log levels

#### Usage

    AppenderSyslog$set_syslog_levels(x)

#### Arguments

- `x`:

  - a named `character` vector mapping whose names are log levels as
    understood by
    [`rsyslog::syslog()`](https://rdrr.io/pkg/rsyslog/man/syslog.html)
    and whose values are [lgr log
    levels](https://s-fleck.github.io/lgr/reference/get_log_levels.html)
    (either `character` or `numeric`)

  - a `function` that takes a vector of lgr log levels as input and
    returns a `character` vector of log levels for
    [`rsyslog::syslog()`](https://rdrr.io/pkg/rsyslog/man/syslog.html).

------------------------------------------------------------------------

### Method `set_identifier()`

Set a string to identify the process.

#### Usage

    AppenderSyslog$set_identifier(x)

## Examples

``` r
if (requireNamespace("rsyslog", quietly = TRUE) && Sys.info()[["sysname"]] == "Linux") {
  lg <- lgr::get_logger("rsyslog/test")
  lg$add_appender(AppenderSyslog$new(), "syslog")
  lg$info("A test message")
  print(system("journalctl -t 'rsyslog/test'"))

  invisible(lg$config(NULL))  # cleanup
}
#> INFO  [07:38:49.122] A test message
#> [1] 0
```
