# Serializers

Serializers are used by
[AppenderDbi](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md)
to store multiple values in a single text column in a Database table.
Usually you just want to use the default `SerializerJson`. Please not
that `AppenderDbi` as well as `Serializers` are still **experimental**.

## Value

a `Serializer` [R6::R6](https://r6.r-lib.org/reference/R6Class.html)
object for
[AppenderDbi](https://s-fleck.github.io/lgrExtra/reference/AppenderDbi.md).

## Methods

### Public methods

- [`Serializer$clone()`](#method-Serializer-clone)

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    Serializer$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Super class

`lgrExtra::Serializer` -\> `SerializerJson`

## Methods

### Public methods

- [`SerializerJson$new()`](#method-SerializerJson-new)

- [`SerializerJson$serialize()`](#method-SerializerJson-serialize)

- [`SerializerJson$clone()`](#method-SerializerJson-clone)

------------------------------------------------------------------------

### Method `new()`

#### Usage

    SerializerJson$new(
      cols = "*",
      cols_exclude = c("level", "timestamp", "logger", "caller", "msg"),
      col_filter = is.atomic,
      max_nchar = Inf,
      auto_unbox = TRUE
    )

#### Arguments

- `cols`:

  currently not used

- `cols_exclude`:

  `character` vector. Names of fields that are not serialized.

- `col_filter`:

  a `function` that returns `TRUE` for the values that should be
  serialized.

- `max_nchar`:

  `numeric` scalar. Maximum number of characters of the JSON string,
  e.g. the size of the database column. If the JSON is longer, the
  largest fields are dropped with a warning until it fits. The default
  is no limit.

- `auto_unbox`:

  passed on to
  [`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html).

------------------------------------------------------------------------

### Method [`serialize()`](https://rdrr.io/r/base/serialize.html)

Serialize the fields of an event

#### Usage

    SerializerJson$serialize(event)

#### Arguments

- `event`:

  a
  [lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html).

#### Returns

a JSON string, or `NA` if there are no fields to serialize or none fits
within `max_nchar`.

------------------------------------------------------------------------

### Method `clone()`

The objects of this class are cloneable with this method.

#### Usage

    SerializerJson$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
# The defaul Serializer for 'custom fields' columns
SerializerJson$new()
#> <SerializerJson>
#>   Inherits from: <Serializer>
#>   Public:
#>     auto_unbox: TRUE
#>     clone: function (deep = FALSE) 
#>     col_filter: function (x) 
#>     cols: *
#>     cols_exclude: level timestamp logger caller msg
#>     initialize: function (cols = "*", cols_exclude = c("level", "timestamp", 
#>     max_nchar: Inf
#>     serialize: function (event) 
```
