# Send push-notifications via RPushbullet

Send push notifications via [Pushbullet](https://www.pushbullet.com/).
This Appender keeps an in-memory buffer like
[lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html).
If the buffer is flushed, usually because an event of specified
magnitude is encountered, all buffered events are concatenated to a
single message that is sent to
[`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html).
The default behavior is to push the last 7 log events in case a `fatal`
event is encountered.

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
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md),
[`AppenderSyslog`](https://s-fleck.github.io/lgrExtra/reference/AppenderSyslog.md)

Other Digest Appenders:
[`AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md),
[`AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\>
[`lgrExtra::AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md)
-\> `AppenderPushbullet`

## Active bindings

- `apikey`:

  see
  [`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

- `recipients`:

  see
  [`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

- `email`:

  see
  [`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

- `channel`:

  see
  [`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

- `devices`:

  see
  [`RPushbullet::pbPost()`](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

## Methods

### Public methods

- [`AppenderPushbullet$new()`](#method-AppenderPushbullet-new)

- [`AppenderPushbullet$flush()`](#method-AppenderPushbullet-flush)

- [`AppenderPushbullet$set_apikey()`](#method-AppenderPushbullet-set_apikey)

- [`AppenderPushbullet$set_recipients()`](#method-AppenderPushbullet-set_recipients)

- [`AppenderPushbullet$set_email()`](#method-AppenderPushbullet-set_email)

- [`AppenderPushbullet$set_channel()`](#method-AppenderPushbullet-set_channel)

- [`AppenderPushbullet$set_devices()`](#method-AppenderPushbullet-set_devices)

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
- [`lgrExtra::AppenderDigest$set_subject_layout()`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.html#method-set_subject_layout)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    AppenderPushbullet$new(
      threshold = NA_integer_,
      flush_threshold = "fatal",
      layout = LayoutFormat$new(fmt = "%K  %t> %m %f", timestamp_fmt = "%H:%M:%S"),
      subject_layout = LayoutFormat$new(fmt = "[LGR] %L: %m"),
      buffer_size = 6,
      recipients = NULL,
      email = NULL,
      channel = NULL,
      devices = NULL,
      apikey = getOption("rpushbullet.key"),
      filters = NULL
    )

#### Arguments

- `threshold, flush_threshold, layout, buffer_size`:

  see
  [lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html)

- `subject_layout`:

  A [lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html),
  or a format string for
  [lgr::LayoutFormat](https://s-fleck.github.io/lgr/reference/LayoutFormat.html),
  e.g. `"[myapp] %L: %m"`. The string is a format, not the name of a
  layout in a config file.

- `recipients, email, channel, devices, apikey`:

  see
  [RPushbullet::pbPost](https://rdrr.io/pkg/RPushbullet/man/pbPost.html)

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderPushbullet$flush()

------------------------------------------------------------------------

### Method `set_apikey()`

#### Usage

    AppenderPushbullet$set_apikey(x)

------------------------------------------------------------------------

### Method `set_recipients()`

#### Usage

    AppenderPushbullet$set_recipients(x)

------------------------------------------------------------------------

### Method `set_email()`

#### Usage

    AppenderPushbullet$set_email(x)

------------------------------------------------------------------------

### Method `set_channel()`

#### Usage

    AppenderPushbullet$set_channel(x)

------------------------------------------------------------------------

### Method `set_devices()`

#### Usage

    AppenderPushbullet$set_devices(x)

## Examples

``` r
if (requireNamespace("RPushbullet") && !is.null(getOption("rpushbullet.key")) ){
  app <- AppenderPushbullet$new()

  lg <- lgr::get_logger("test/dbi")$
    add_appender(app, "pb")$
    set_propagate(FALSE)

  lg$fatal("info")
  lg$fatal("test")

 invisible(lg$config(NULL))
}
```
