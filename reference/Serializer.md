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
      max_nchar = 2048L,
      auto_unbox = TRUE
    )

------------------------------------------------------------------------

### Method [`serialize()`](https://rdrr.io/r/base/serialize.html)

#### Usage

    SerializerJson$serialize(event)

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
#>     max_nchar: function (x, type = "chars", allowNA = FALSE, keepNA = NA) 
#>     serialize: function (event) 
```
