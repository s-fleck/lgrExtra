# Abstract class for digests (multi-log message notifications)

Digests is an abstract class for report-like output that contain several
log messages and a title; e.g. an E-mail containing the last 10 log
messages before an error was encountered or a push notification.

**Abstract classes**, only exported for package developers.

## Value

Abstract classes cannot be instantiated with `$new()` and therefore do
not return anything. They are solely for developers that want to write
their own extension to **lgr**.

## See also

[lgr::LayoutFormat](https://s-fleck.github.io/lgr/reference/LayoutFormat.html),
[lgr::LayoutGlue](https://s-fleck.github.io/lgr/reference/LayoutGlue.html)

Other abstract classes:
[`AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md)

Other Digest Appenders:
[`AppenderMail`](https://s-fleck.github.io/lgrExtra/reference/AppenderMail.md),
[`AppenderPushbullet`](https://s-fleck.github.io/lgrExtra/reference/AppenderPushbullet.md),
[`AppenderSendmail`](https://s-fleck.github.io/lgrExtra/reference/AppenderSendmail.md)

## Super classes

[`lgr::Filterable`](https://s-fleck.github.io/lgr/reference/Filterable.html)
-\>
[`lgr::Appender`](https://s-fleck.github.io/lgr/reference/Appender.html)
-\>
[`lgr::AppenderMemory`](https://s-fleck.github.io/lgr/reference/AppenderMemory.html)
-\> `AppenderDigest`

## Active bindings

- `subject_layout`:

  A [lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html)
  used to format the last
  [lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)
  in this Appenders buffer when it is flushed. The result will be used
  as the subject of the digest (for example, the E-mail subject).

## Methods

### Public methods

- [`AppenderDigest$new()`](#method-AppenderDigest-new)

- [`AppenderDigest$set_subject_layout()`](#method-AppenderDigest-set_subject_layout)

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

    AppenderDigest$new(...)

------------------------------------------------------------------------

### Method `set_subject_layout()`

Set the layout for the subject

#### Usage

    AppenderDigest$set_subject_layout(layout)

#### Arguments

- `layout`:

  a [lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html),
  or a `character` scalar `x` as a shortcut for
  `LayoutFormat$new(fmt = x)`. In config files, only a string is
  possible, e.g. `subject_layout: "[myapp] %L: %m"`. The string is a
  format, not the name of an entry of the section `layouts`.
