# Helpers to find groups and statistics by name in the output of tidy_stats()

find_group <- function(x, name) {
  names <- vapply(x$groups, function(group) group$name, character(1))
  x$groups[[match(name, names)]]
}

find_value <- function(x, name) {
  names <- vapply(x$statistics, function(stat) stat$name, character(1))
  if (!name %in% names) {
    return(NULL)
  }
  as.numeric(x$statistics[[match(name, names)]]$value)
}

group_names_of <- function(x) {
  vapply(x$groups, function(group) group$name, character(1))
}

# Check a group of correlations against a correlation matrix. Each pair of the
# matrix should be in there exactly once.
expect_correlations <- function(x, m) {
  expect_gt(nrow(m), 1)
  expect_length(x$groups, nrow(m) * (nrow(m) - 1) / 2)

  pairs <- vapply(x$groups, function(group) {
    pair <- c(group$names[[1]]$name, group$names[[2]]$name)
    expect_equal(find_value(group, "correlation"), m[pair[1], pair[2]])
    paste(sort(pair), collapse = " ")
  }, character(1))

  expect_false(anyDuplicated(pairs) > 0)
}
