# Send emails via sendmailR

Send mails via
[`sendmailR::sendmail()`](https://rdrr.io/pkg/sendmailR/man/sendmail.html),
which requires that you have access to an SMTP server that does not
require authentication. This Appender keeps an in-memory buffer like
[lgr::AppenderBuffer](https://s-fleck.github.io/lgr/reference/AppenderBuffer.html).
If the buffer is flushed, usually because an event of specified
magnitude is encountered, all buffered events are concatenated to a
single message. The default behavior is to push the last 30 log events
in case a `fatal` event is encountered.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html)
and can be uses as an appender by a
[lgr::Logger](https://s-fleck.github.io/lgr/reference/Logger.html).

## Note

The default Layout's `fmt` indents each log entry with 3 blanks. This is
a workaround so that Microsoft Outlook does not mess up the line breaks.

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
[`AppenderSyslog`](https://s-fleck.github.io/lgrExtra/reference/AppenderSyslog.md)

Other Digest Appenders:
[`AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md),
[`AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\>
[`lgrExtra::AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md)
-\>
[`lgrExtra::AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md)
-\> `AppenderSendmail`

## Active bindings

- `control`:

  see
  [`sendmailR::sendmail()`](https://rdrr.io/pkg/sendmailR/man/sendmail.html)

- `headers`:

  see
  [`sendmailR::sendmail()`](https://rdrr.io/pkg/sendmailR/man/sendmail.html)

## Methods

### Public methods

- [`AppenderSendmail$new()`](#method-AppenderSendmail-new)

- [`AppenderSendmail$flush()`](#method-AppenderSendmail-flush)

- [`AppenderSendmail$set_control()`](#method-AppenderSendmail-set_control)

- [`AppenderSendmail$set_headers()`](#method-AppenderSendmail-set_headers)

Inherited methods

- [`lgr::Filterable$add_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-add_filter)
- [`lgr::Filterable$filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-filter)
- [`lgr::Filterable$remove_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-remove_filter)
- [`lgr::Filterable$set_filters()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-set_filters)
- [`lgr::Appender$set_layout()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_layout)
- [`lgr::Appender$set_threshold()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_threshold)
- [`lgr::AppenderMemory$append()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-append)
- [`lgr::AppenderMemory$clear()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-clear)
- [`lgr::AppenderMemory$set_buffer_size()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_buffer_size)
- [`lgr::AppenderMemory$set_flush_on_exit()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_on_exit)
- [`lgr::AppenderMemory$set_flush_on_rotate()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_on_rotate)
- [`lgr::AppenderMemory$set_flush_threshold()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_flush_threshold)
- [`lgr::AppenderMemory$set_should_flush()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-set_should_flush)
- [`lgr::AppenderMemory$show()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-show)
- [`lgrExtra::AppenderDigest$set_subject_layout()`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.html#method-set_subject_layout)
- [`lgrExtra::AppenderMail$format()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-format)
- [`lgrExtra::AppenderMail$set_bcc()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-set_bcc)
- [`lgrExtra::AppenderMail$set_cc()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-set_cc)
- [`lgrExtra::AppenderMail$set_from()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-set_from)
- [`lgrExtra::AppenderMail$set_html()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-set_md)
- [`lgrExtra::AppenderMail$set_to()`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.html#method-set_to)

------------------------------------------------------------------------

### Method `new()`

see
[AppenderMail](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md)
for details

#### Usage

    AppenderSendmail$new(
      to,
      control,
      threshold = NA_integer_,
      flush_threshold = "fatal",
      layout = LayoutFormat$new(fmt = "   %L [%t] %m %f", timestamp_fmt = "%H:%M:%S"),
      subject_layout = LayoutFormat$new(fmt = "[LGR] %L: %m"),
      buffer_size = 29,
      from = get_user(),
      cc = NULL,
      bcc = NULL,
      html = FALSE,
      headers = NULL,
      filters = NULL
    )

#### Arguments

- `subject_layout`:

  A [lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html),
  or a format string for
  [lgr::LayoutFormat](https://s-fleck.github.io/lgr/reference/LayoutFormat.html),
  e.g. `"[myapp] %L: %m"`. The string is a format, not the name of a
  layout in a config file.

------------------------------------------------------------------------

### Method [`flush()`](https://rdrr.io/r/base/connections.html)

#### Usage

    AppenderSendmail$flush()

------------------------------------------------------------------------

### Method `set_control()`

#### Usage

    AppenderSendmail$set_control(x)

------------------------------------------------------------------------

### Method `set_headers()`

#### Usage

    AppenderSendmail$set_headers(x)

## Examples

``` r
if (FALSE) { # \dontrun{
lgr::AppenderSendmail$new(
  to = "user@ecorp.com",
  control = list(smtpServer = "mail.ecorp.com"),
  from = "lgr_user@yourmail.com"
)
} # }

if (requireNamespace("sendmailR")){
# requires that you have access to an SMTP server

  lg <- lgr::get_logger("lgrExtra/test/mail")$
    set_propagate(FALSE)$
    add_appender(AppenderSendmail$new(
      from = "ceo@ecorp.com",
      to = "some.guy@ecorp.com",
    control = list(smtpServer = "mail.somesmptserver.com")
  ))
  # cleanup
  invisible(lg$config(NULL))
}
```
