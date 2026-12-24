# Log to ElasticSearch

**NOTE**: **Maturing**; not yet fully documented but well tested in a
production scenario

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## Config Files

In config files for `lgr::load_config()` (requires lgr 0.6.0), `conn` is
the name of a function that returns the connection:

    appenders:
      elastic:
        class: lgrExtra::AppenderElasticSearch
        conn: { ref: "mypkg::connect_elastic" }
        index: my-app-log

    loggers:
      root:
        appenders: elastic

The function is called once, without arguments, when the Appender is
created.

`load_config()` creates all appenders of a config, also those that no
logger uses. If Elasticsearch cannot be reached, it fails and no logger
is modified. Set `enabled: false` for the appender to prevent this.
`lgr::validate_config()` does not connect to Elasticsearch.

## See also

Other Appenders:
[`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md),
[`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md),
[`AppenderDynatrace`](https://s-fleck.github.io/lgrExtra/reference/AppenderDynatrace.md),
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
-\> `AppenderElasticSearch`

## Active bindings

- `conn`:

  a [ElasticSearch
  connection](https://rfhb.github.io/elastic/reference/connect.html)

- `index`:

  target ElasticSearch index. May either be:

  - a `character` scalar, or

  - a `function` returning a `character` scalar

- `index_create_body`:

  - `character` scalar json string (or `NULL`).

  - a `function` returning a `character` scalar json string (or `NULL`)
    Optional settings, mappings, aliases, etc... in case the target
    index has to be created by the logger. See
    <https://www.elastic.co/docs/api/doc/elasticsearch/operation/operation-indices-create>

## Methods

### Public methods

- [`AppenderElasticSearch$new()`](#method-AppenderElasticSearch-new)

- [`AppenderElasticSearch$set_conn()`](#method-AppenderElasticSearch-set_conn)

- [`AppenderElasticSearch$get_data()`](#method-AppenderElasticSearch-get_data)

- [`AppenderElasticSearch$show()`](#method-AppenderElasticSearch-show)

- [`AppenderElasticSearch$flush()`](#method-AppenderElasticSearch-flush)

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

    AppenderElasticSearch$new(
      conn,
      index,
      threshold = NA_integer_,
      layout = ElasticSearchLayout,
      index_create_body = NULL,
      buffer_size = 0,
      flush_threshold = "error",
      flush_on_exit = TRUE,
      flush_on_rotate = TRUE,
      should_flush = NULL,
      filters = NULL
    )

#### Arguments

- `conn`:

  an [ElasticSearch
  connection](https://rfhb.github.io/elastic/reference/connect.html), or
  a `function` without arguments that returns one. See section *Config
  Files*.

- `index`:

  see section *Fields*

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)
  A data `data.frame`. content of index

------------------------------------------------------------------------

### Method `set_conn()`

#### Usage

    AppenderElasticSearch$set_conn(conn)

------------------------------------------------------------------------

### Method `get_data()`

#### Usage

    AppenderElasticSearch$get_data(
      n = 20L,
      threshold = NA,
      result_type = "data.frame"
    )

#### Arguments

- `n`:

  `integer` scalar. Retrieve only the last `n` log entries that match
  `threshold`

- `threshold`:

  `character` or `integer` scalar. The minimum log level that should be
  displayed

- `result_type`:

  `character` scalar. Any of:

  - `data.frame`

  - `data.table` (shortcut: `dt`)

  - `list` (unprocessed list with ElasticSearch metadata)

  - `json` (raw ElasticSearch JSON)

#### Returns

see `result_type`

------------------------------------------------------------------------

### Method `show()`

#### Usage

    AppenderElasticSearch$show(threshold = NA_integer_, n = 20)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderElasticSearch$flush()
