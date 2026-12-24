# Abstract class for email Appenders

**Abstract classes**, only exported for package developers.

## Value

Abstract classes cannot be instantiated with `$new()` and therefore do
not return anything. They are solely for developers that want to write
their own extension to **lgr**.

## See also

Other abstract classes:
[`AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md)

Other Digest Appenders:
[`AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\>
[`lgrExtra::AppenderDigest`](https://s-fleck.github.io/lgrExtra/reference/AppenderDigest.md)
-\> `AppenderMail`

## Active bindings

- `to`:

  `character` vector. The email addresses of the recipient

- `from`:

  `character` vector. The email address of the sender

- `cc`:

  `character` vector. The email addresses of the cc-recipients (carbon
  copy)

- `bcc`:

  `character` vector. The email addresses of bcc-recipients (blind
  carbon copy)

- `html`:

  `logical` scalar. Send a html email message? This does currently only
  format the log contents as monospace verbatim text.

## Methods

### Public methods

- [`AppenderMail$new()`](#method-AppenderMail-new)

- [`AppenderMail$set_to()`](#method-AppenderMail-set_to)

- [`AppenderMail$set_from()`](#method-AppenderMail-set_from)

- [`AppenderMail$set_cc()`](#method-AppenderMail-set_cc)

- [`AppenderMail$set_bcc()`](#method-AppenderMail-set_bcc)

- [`AppenderMail$set_html()`](#method-AppenderMail-set_html)

- [`AppenderMail$format()`](#method-AppenderMail-format)

Inherited methods

- [`lgr::Filterable$add_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-add_filter)
- [`lgr::Filterable$filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-filter)
- [`lgr::Filterable$remove_filter()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-remove_filter)
- [`lgr::Filterable$set_filters()`](https://s-fleck.github.io/lgr/reference/Filterable.html#method-set_filters)
- [`lgr::Appender$set_layout()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_layout)
- [`lgr::Appender$set_threshold()`](https://s-fleck.github.io/lgr/reference/Appender.html#method-set_threshold)
- [`lgr::AppenderMemory$append()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-append)
- [`lgr::AppenderMemory$clear()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-clear)
- [`lgr::AppenderMemory$flush()`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html#method-flush)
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

    AppenderMail$new(...)

------------------------------------------------------------------------

### Method `set_to()`

#### Usage

    AppenderMail$set_to(x)

------------------------------------------------------------------------

### Method `set_from()`

#### Usage

    AppenderMail$set_from(x)

------------------------------------------------------------------------

### Method `set_cc()`

#### Usage

    AppenderMail$set_cc(x)

------------------------------------------------------------------------

### Method `set_bcc()`

#### Usage

    AppenderMail$set_bcc(x)

------------------------------------------------------------------------

### Method `set_html()`

#### Usage

    AppenderMail$set_html(x)

------------------------------------------------------------------------

### Method [`format()`](https://rdrr.io/r/base/format.html)

#### Usage

    AppenderMail$format(color = FALSE, ...)
