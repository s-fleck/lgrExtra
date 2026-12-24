# Log to AWS CloudWatch Logs

Log to [AWS CloudWatch
Logs](https://docs.aws.amazon.com/AmazonCloudWatch/latest/logs/WhatIsCloudWatchLogs.html).

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## Buffered Logging

By default, `AppenderAWSCloudWatchLog` writes each LogEvent which can be
relatively slow. To improve performance it is possible to tell
AppenderAWSCloudWatchLog to buffer db writes by setting `buffer_size` to
something greater than `0`. This buffer is written to AWS CloudWatch
whenever it is full (`buffer_size`), whenever a LogEvent with a level of
`fatal` or `error` is encountered (`flush_threshold`), or when the
Appender is garbage collected (`flush_on_exit`), i.e. when you close the
R session or shortly after you remove the Appender object via
[`rm()`](https://rdrr.io/r/base/rm.html).

## Creating a New Appender

An `AppenderAWSCloudWatchLog` is linked to an AWS Account using the
[paws sdk package](https://www.paws-r-sdk.com/). If the log group does
not exist it is created either when the Appender is first instantiated
or (more likely) when the first LogEvent would be written to that table.

## See also

Other Appenders:
[`AppenderDbi`](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md),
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
-\> `AppenderAWSCloudWatchLog`

## Active bindings

- `client`:

  a [paws.management cloudwatchlogs
  client](https://rdrr.io/pkg/paws.management/man/cloudwatchlogs.html)

- `log_group_name`:

  The name of the AWS CloudWatch log group.

- `log_stream_name`:

  The name of the log stream within the `log_group_name`.

## Methods

### Public methods

- [`AppenderAWSCloudWatchLog$new()`](#method-AppenderAWSCloudWatchLog-new)

- [`AppenderAWSCloudWatchLog$set_client()`](#method-AppenderAWSCloudWatchLog-set_client)

- [`AppenderAWSCloudWatchLog$set_log_group_name()`](#method-AppenderAWSCloudWatchLog-set_log_group_name)

- [`AppenderAWSCloudWatchLog$set_log_stream_name()`](#method-AppenderAWSCloudWatchLog-set_log_stream_name)

- [`AppenderAWSCloudWatchLog$set_log_group_retention_days()`](#method-AppenderAWSCloudWatchLog-set_log_group_retention_days)

- [`AppenderAWSCloudWatchLog$flush()`](#method-AppenderAWSCloudWatchLog-flush)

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
- [`lgr::AppenderMemory$show()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-show)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    AppenderAWSCloudWatchLog$new(
      log_group_name,
      log_stream_name = paste(log_group_name, Sys.Date(), sep = "/"),
      log_group_retention_days = NULL,
      paws_config = list(),
      threshold = NA_integer_,
      layout = LayoutFormat$new(fmt = "%L: %m", colors = list()),
      buffer_size = 0,
      flush_threshold = "error",
      flush_on_exit = TRUE,
      flush_on_rotate = TRUE,
      should_flush = NULL,
      filters = NULL
    )

#### Arguments

- `log_group_name`:

  The name of the AWS CloudWatch log group.

- `log_stream_name`:

  The name of the log stream within the `log_group_name`.

- `log_group_retention_days`:

  The number of days to retain the log events in the specified log
  group. [AWS API
  Documentation](https://docs.aws.amazon.com/AmazonCloudWatchLogs/latest/APIReference/API_PutRetentionPolicy.html)

- `paws_config`:

  list of paws config. Please see section
  <https://www.paws-r-sdk.com/docs/set_service_parameter/>

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)

------------------------------------------------------------------------

### Method `set_client()`

set `paws.management` `cloudwatchlogs` client

#### Usage

    AppenderAWSCloudWatchLog$set_client(client)

#### Arguments

- `client`:

  ([`paws.management::cloudwatchlogs`](https://rdrr.io/pkg/paws.management/man/cloudwatchlogs.html))
  client. [AWS
  CloudWatch](https://docs.aws.amazon.com/AmazonCloudWatch/latest/logs/Working-with-log-groups-and-streams.html)

------------------------------------------------------------------------

### Method `set_log_group_name()`

set log group name for AWS CloudWatch

#### Usage

    AppenderAWSCloudWatchLog$set_log_group_name(log_group_name)

#### Arguments

- `log_group_name`:

  (character) name of AWS CloudWatch

------------------------------------------------------------------------

### Method `set_log_stream_name()`

set log stream name within AWS CloudWatch log group

#### Usage

    AppenderAWSCloudWatchLog$set_log_stream_name(log_stream_name)

#### Arguments

- `log_stream_name`:

  (character) log stream name with AWS CloudWatch log group

------------------------------------------------------------------------

### Method `set_log_group_retention_days()`

set log group retention days for AWS CloudWatch Log Group.

#### Usage

    AppenderAWSCloudWatchLog$set_log_group_retention_days(log_group_retention_days)

#### Arguments

- `log_group_retention_days`:

  The number of days to retain the log events in the specified log
  group. [AWS API
  Documentation](https://docs.aws.amazon.com/AmazonCloudWatchLogs/latest/APIReference/API_PutRetentionPolicy.html)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderAWSCloudWatchLog$flush()

## Examples

``` r
if (FALSE) { # \dontrun{
  library(lgrExtra)
  app <- AppenderAWSCloudWatchLog$new(log_group_name = "lgrExtra")
  lg <- lgr::get_logger("lgrExtra")$add_appender(app)$set_propagate(FALSE)
  lg$info("test")
  print(lg$appenders[[1]]$data)

  invisible(lg$config(NULL))  # cleanup
} # }
```
