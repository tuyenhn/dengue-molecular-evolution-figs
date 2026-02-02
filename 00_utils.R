normalise <- function(x = numeric(), mult = 1) {
  normed <- ((x - min(x)) / (max(x) - min(x))) * mult

  structure(
    list(
      vec = normed,
      orig_min = min(x),
      orig_max = max(x),
      mult = mult
    ),
    class = "normalised"
  )
}

.assert_normalised <- function(x) {
  if (!inherits(x, "normalised")) {
    stop("A `normalised` object is required")
  }
}

unnormalise <- function(x, new_vec = NULL) {
  .assert_normalised(x)
  .lvs <- unclass(x)
  .vec <- if (is.null(new_vec)) {
    .lvs$vec
  } else {
    new_vec
  }
  ((.vec / .lvs$mult) * (.lvs$orig_max - .lvs$orig_min)) + .lvs$orig_min
}


print.normalised <- function(x) {
  print(x$vec)
}
