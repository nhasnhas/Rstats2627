doing_n_times <- function(n, what) {
  list(action = "repeat", n = n, what = what)
}

exactly_ntimes_exactly_what <- function(what, n) {
  list(type = "exact", what = what, n = n)
}

at_least_ntimes_equal_to_what <- function(what, n) {
  list(type = "at_least", what = what, n = n)
}

less_than_or_equal_ntimes_equal_to_what <- function(n, what) {
  list(type = "less_equal", what = what, n = n)
}
