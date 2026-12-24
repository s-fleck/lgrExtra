# A json layout for Elasticsearch ingestion

Transforms a
[lgr::LogEvent](https://s-fleck.github.io/lgr/reference/LogEvent.html)
object into a list suitable for ElasticSearch ingestion.

## Usage

``` r
transform_event_elasticsearch(event)

ElasticSearchLayout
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
ElasticSearch

## See also

<https://www.elastic.co/docs/reference/ecs>
