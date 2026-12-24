# With ggplot2 attached, as it is here, a forgotten import goes unnoticed. It
# fails for anyone who writes `ggfunction::geom_ecdf()` without `library()`.
test_that("everything taken from ggplot2 is imported", {
  skip_if_not_installed("codetools")
  ns <- asNamespace("ggfunction")
  own <- mget(ls(ns, all.names = TRUE), envir = ns)
  protos <- Filter(function(x) inherits(x, "ggproto"), own)

  # The methods this package defines, not the ones they inherit.
  methods <- unlist(lapply(protos, function(proto) {
    Filter(is.function, mget(setdiff(ls(proto), "super"), envir = proto))
  }), recursive = FALSE)
  methods <- Filter(function(f) identical(environment(f), ns), methods)
  # ggproto() looks its parent up by name whenever the object is used.
  parents <- lapply(protos, function(proto) {
    all.vars(environment(proto$super)$`_inherit`)
  })

  names_used <- unique(unlist(c(
    lapply(Filter(is.function, own), codetools::findGlobals),
    lapply(methods, codetools::findGlobals),
    parents
  )))
  from_ggplot2 <- intersect(names_used, getNamespaceExports("ggplot2"))
  reachable <- c(ls(ns, all.names = TRUE), ls(parent.env(ns), all.names = TRUE),
                 ls(baseenv(), all.names = TRUE))

  expect_true("GeomSegment" %in% from_ggplot2)
  expect_identical(setdiff(from_ggplot2, reachable), character())
})
