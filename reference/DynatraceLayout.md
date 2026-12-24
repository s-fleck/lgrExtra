# A json layout for Dynatrace ingestion

Transforms a
[lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)
object into a list suitable for Dynatrace ingestion.

## Usage

``` r
transform_event_dynatrace(event)

DynatraceLayout
```

## Format

An object of class `LayoutJson` (inherits from `Layout`, `R6`) of length
17.

## Arguments

- event:

  A
  [lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)
  object.

## Value

A `list` of key-value pairs ready to be serialized to JSON for
Dynatrace.

## See also

<https://docs.dynatrace.com/docs/discover-dynatrace/references/semantic-dictionary/fields#service>
