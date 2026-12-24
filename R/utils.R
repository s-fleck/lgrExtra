# combat with R < 3.6.0
errorCondition <- function(message, ..., class, call = NULL) {
  structure(
    class = c(class, "error", "condition"),
    list(message = as.character(message), call = call, ...)
  )
}


parse_timestamp_smart <- function(x){
  if (is.character(x) && !grepl("-", x[[1]])){
    x <- as.numeric(x)
  }

  if (is.character(x)){
    as.POSIXct(x)
  } else {
    # If x is > year 5000, we assume the data is milliseconds since 1970,
    # not seconds since 1970 what R expects
    if (max(x) > 95617580400){
      x <- x/1e3
    }

    as.POSIXct(x, origin = c("1970-01-01 00:00:00"))
  }
}


# resolve `conn` and `pool` arguments that are given as a function
resolve_connection <- function(x, class, arg){
  if (!is.function(x)){
    return(x)
  }

  res <- x()
  assert(
    inherits(res, class),
    "If `", arg, "` is a function it must return a <", class, "> object, not ",
    class_fmt(res)
  )
  res
}


is_fully_named <- function(x){
  identical(length(names(x)), length(x)) && !anyNA(names(x)) && all(nzchar(names(x)))
}


# Mappings in config files are read as named lists. Elements with several values
# result in repeated names.
named_list_to_vector <- function(x, arg){
  assert(
    length(x) > 0 && is_fully_named(x),
    "If `", arg, "` is a list, all its elements must be named"
  )
  setNames(unlist(x, use.names = FALSE), rep(names(x), lengths(x)))
}


uppercase_first_letter <- function(x) {
  substr(x, 1, 1) <- toupper(substr(x, 1, 1))
  x
}
