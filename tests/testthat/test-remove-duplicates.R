context("Duplicate features: every way of combining them that the utility page offers")

mm <- function(f) get(f, envir = asNamespace("MetaboAnalystR"))

test_that("a merged feature of duplicated rows follows every option the page offers", {
  rd <- mm("RemoveDuplicates")
  m <- matrix(c(20, 10, 60, 1, 2, 3), ncol = 2, dimnames = list(c("a", "a", "a"), c("s1", "s2")))
  m <- rbind(m, b = c(7, 8))
  for (o in c("mean", "median", "max", "min", "sum", "1stQU", "3rdQU")) {
    r <- rd(m, o, quiet = TRUE)
    want <- c(mean = 30, median = 20, max = 60, min = 10, sum = 90, "1stQU" = 15, "3rdQU" = 40)[[o]]
    expect_equal(unname(r["a", "s1"]), want, info = paste("duplicate features merged by", o, "(the page offers it)"))
    expect_equal(nrow(r), 2)
  }
})
