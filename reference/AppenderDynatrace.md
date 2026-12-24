# Log to Dynatrace via HTTP

Log to Dynatrace via the Dynatrace log ingestion API.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## See also

<https://docs.dynatrace.com/docs/analyze-explore-automate/logs/lma-log-ingestion/lma-log-ingestion-via-api>

Other Appenders:
[`AppenderAWSCloudWatchLog`](https://s-fleck.github.io/lgrExtra/reference/AppenderAWSCloudWatchLog.md),
[`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md),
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
-\> `AppenderDynatrace`

## Active bindings

- `url`:

  a `string` url

- `api_key`:

  a `string` api_key. Also referred to as "Api Token"

- `httr2_req_callback`:

  a `function` or `NULL`. See `$set_httr2_req_callback()`

## Methods

### Public methods

- [`AppenderDynatrace$new()`](#method-AppenderDynatrace-new)

- [`AppenderDynatrace$set_url()`](#method-AppenderDynatrace-set_url)

- [`AppenderDynatrace$set_api_key()`](#method-AppenderDynatrace-set_api_key)

- [`AppenderDynatrace$set_httr2_req_callback()`](#method-AppenderDynatrace-set_httr2_req_callback)

- [`AppenderDynatrace$get_data()`](#method-AppenderDynatrace-get_data)

- [`AppenderDynatrace$show()`](#method-AppenderDynatrace-show)

- [`AppenderDynatrace$flush()`](#method-AppenderDynatrace-flush)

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

    AppenderDynatrace$new(
      url,
      api_key,
      threshold = NA_integer_,
      layout = DynatraceLayout,
      buffer_size = 0,
      flush_threshold = "error",
      flush_on_exit = TRUE,
      flush_on_rotate = TRUE,
      should_flush = NULL,
      filters = NULL,
      httr2_req_callback = NULL
    )

#### Arguments

- `url`:

  see section *Fields*

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)

- `httr2_req_callback`:

  `NULL` or a `function` that takes an httr2 request as its only
  argument and returns the modified request.

------------------------------------------------------------------------

### Method `set_url()`

#### Usage

    AppenderDynatrace$set_url(url)

------------------------------------------------------------------------

### Method `set_api_key()`

#### Usage

    AppenderDynatrace$set_api_key(api_key)

------------------------------------------------------------------------

### Method `set_httr2_req_callback()`

Set a callback `function` that modifies the httr2 request before it is
sent, for example to configure retries, timeouts or a proxy.

The callback is called once per flush, not once per log event or retry.
Please note that:

- The request contains the API token, so be careful when printing or
  storing it.

- The callback must not log to a logger that uses this appender, as this
  can lead to infinite recursion.

- Retries block the R session. With the default `buffer_size = 0` this
  can delay individual log calls.

#### Usage

    AppenderDynatrace$set_httr2_req_callback(httr2_req_callback)

#### Examples

    if (requireNamespace("httr2", quietly = TRUE)) {
      app <- AppenderDynatrace$new(
        url = "https://example.com/api/v2/logs/ingest",
        api_key = "my-api-token"
      )

      # Add a timeout and retry on transient errors
      app$set_httr2_req_callback(function(req) {
        req <- httr2::req_timeout(req, seconds = 10)
        httr2::req_retry(req, max_tries = 2)
      })
    }

------------------------------------------------------------------------

### Method `get_data()`

Get log as data.frame: Not supported for Dynatrace

#### Usage

    AppenderDynatrace$get_data(n = 20L, threshold = NA, result_type = "data.frame")

------------------------------------------------------------------------

### Method `show()`

Show log in console: Not supported for Dynatrace

#### Usage

    AppenderDynatrace$show(threshold = NA_integer_, n = 20)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderDynatrace$flush()

## Examples

``` r

## ------------------------------------------------
## Method `AppenderDynatrace$set_httr2_req_callback`
## ------------------------------------------------

if (requireNamespace("httr2", quietly = TRUE)) {
  app <- AppenderDynatrace$new(
    url = "https://example.com/api/v2/logs/ingest",
    api_key = "my-api-token"
  )

  # Add a timeout and retry on transient errors
  app$set_httr2_req_callback(function(req) {
    req <- httr2::req_timeout(req, seconds = 10)
    httr2::req_retry(req, max_tries = 2)
  })
}
```
