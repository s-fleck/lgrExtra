# Format log events for output to ElasticSearch

Similar to
[lgr::LayoutJson](https://s-fleck.github.io/lgr/reference/LayoutJson.html),
but with some modifications to prepare data for ElasticSearch.

## Value

The `$new()` method returns an
[R6::R6](https://r6.r-lib.org/reference/R6Class.html) that inherits from
[lgr::Layout](https://s-fleck.github.io/lgr/reference/Layout.html) and
can used as a Layout by an
[lgr::Appender](https://s-fleck.github.io/lgr/reference/Appender.html).

## See also

Other Layout:
[`LayoutDbi`](https://s-fleck.github.io/lgrExtra/reference/LayoutDbi.md)

## Super class

[`lgr::Layout`](https://s-fleck.github.io/lgr/reference/Layout.html) -\>
`LayoutElasticSearch`

## Active bindings

- `toJSON_args`:

  a list of values passed on to
  [`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)

- `transform_event`:

  a `function` with a single argument `event` that takes a
  [lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)
  and returns a `list`.

## Methods

### Public methods

- [`LayoutElasticSearch$new()`](#method-LayoutElasticSearch-new)

- [`LayoutElasticSearch$format_event()`](#method-LayoutElasticSearch-format_event)

- [`LayoutElasticSearch$set_toJSON_args()`](#method-LayoutElasticSearch-set_toJSON_args)

- [`LayoutElasticSearch$set_transform_event()`](#method-LayoutElasticSearch-set_transform_event)

- [`LayoutElasticSearch$clone()`](#method-LayoutElasticSearch-clone)

Inherited methods

- [`lgr::Layout$set_excluded_fields()`](https://s-fleck.github.io/lgr/reference/Layout.html#method-set_excluded_fields)
- [`lgr::Layout$toString()`](https://s-fleck.github.io/lgr/reference/Layout.html#method-toString)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    LayoutElasticSearch$new(
      toJSON_args = list(auto_unbox = TRUE),
      transform_event = function(event) get("values", event)
    )

------------------------------------------------------------------------

### Method `format_event()`

#### Usage

    LayoutElasticSearch$format_event(event)

------------------------------------------------------------------------

### Method `set_toJSON_args()`

#### Usage

    LayoutElasticSearch$set_toJSON_args(x)

------------------------------------------------------------------------

### Method `set_transform_event()`

#### Usage

    LayoutElasticSearch$set_transform_event(x)

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    LayoutElasticSearch$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.
