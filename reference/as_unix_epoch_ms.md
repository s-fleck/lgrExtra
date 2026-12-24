# Convert POSIXct to Unix Epoch milliseconds

Useful for log targets that expect timestamps as unix epoch
milliseconds, such as Dynatrace and Elasticsearch.

## Usage

``` r
as_unix_epoch_ms(x, digits = 0)
```

## Arguments

- x:

  a `POSIXct` vector

- digits:

  an `integer` scalar. Number of decimal places to round to.
