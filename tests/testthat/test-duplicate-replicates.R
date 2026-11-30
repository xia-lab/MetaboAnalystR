context("Technical replicates utility: merge the runs of a sample (Other Utility, Dealing with duplicate records)")

# The utility is the web server's: the table is read into the session's mSetObj (a global) by Read.duplicatesDataTable and
# performDuplicateEstimation(NA, format, method, smoothed) merges it, writing MetaboAnalyst_deduplicated_data.csv in the working
# directory. The option values are those of the page (mean, median, min, max, sum, 1stQU, 3rdQU).
mm <- function(f) get(f, envir = asNamespace("MetaboAnalystR"))

# merge `tab` (a data frame, the table as read) as the server does; returns the merged table and the groups file
dup.merge <- function(tab, format = "col", method = "mean", smoothed = FALSE) {
  testthat::local_mocked_bindings(.on.public.web = TRUE, .package = "MetaboAnalystR")
  work <- tempfile("dup_"); dir.create(work)
  old.wd <- setwd(work); on.exit(setwd(old.wd), add = TRUE)
  old.set <- get0("mSetObj", envir = globalenv(), inherits = FALSE)
  assign("mSetObj", list(dataSet = list(dataTable = tab)), envir = globalenv())
  on.exit(if (is.null(old.set)) rm("mSetObj", envir = globalenv()) else assign("mSetObj", old.set, envir = globalenv()), add = TRUE)
  code <- mm("performDuplicateEstimation")(NA, format, method, smoothed)
  out <- if (file.exists("MetaboAnalyst_deduplicated_data.csv")) read.csv("MetaboAnalyst_deduplicated_data.csv", check.names = FALSE, stringsAsFactors = FALSE) else NULL
  grp <- if (file.exists("MetaboAnalyst_replicate_groups.csv")) read.csv("MetaboAnalyst_replicate_groups.csv", check.names = FALSE, stringsAsFactors = FALSE) else NULL
  list(code = code, table = out, groups = grp)
}

# two features, two samples of three runs each, in the page's naming (SampleA_1 ...)
tab3 <- data.frame(feature = c("f1", "f2"),
                   A_1 = c(10, 100), A_2 = c(20, 200), A_3 = c(60, 500),
                   B_1 = c(5, 8), B_2 = c(7, 8), B_3 = c(9, 20),
                   check.names = FALSE)

test_that("every estimation method the page offers merges the runs, whatever the capitals of the spelling", {
  # the runs of A for f1 are 10, 20, 60
  expected <- c(mean = 30, median = 20, min = 10, max = 60, sum = 90, "1stQU" = 15, "3rdQU" = 40, "1stQu" = 15, "3rdQu" = 40, auto = 20)
  for (m in names(expected)) {
    r <- dup.merge(tab3, "col", m)
    expect_equal(r$code, 1, info = paste("the method", m, "must merge; the page sends it as written"))
    expect_equal(colnames(r$table), c("feature", "A", "B"), info = m)
    expect_equal(r$table$A[1], expected[[m]], info = paste("sample A, feature f1, method", m))
  }
})

test_that("the automated default is the median, which keeps a sample's value when one of its runs failed", {
  failed <- tab3; failed$A_1[1] <- 30; failed$A_2[1] <- 0; failed$A_3[1] <- 40   # one run read 0 (not measured)
  expect_equal(dup.merge(failed, "col", "auto")$table$A[1], 30, info = "the median of 30, 0 and 40; the mean would be 23.3")
})

test_that("an unknown method is refused with a reason, not turned into an error inside R", {
  r <- dup.merge(tab3, "col", "geometric")
  expect_equal(r$code, 0)
  expect_null(r$table)
})

test_that("smoothing gives statistics of the smoothed distribution; the minimum, maximum and sum stay those of the runs", {
  skewed <- data.frame(feature = "f1", A_1 = 1, A_2 = 2, A_3 = 9, check.names = FALSE)
  v <- function(m) dup.merge(skewed, "col", m, TRUE)$table$A
  # density(x)$x is the grid the density is drawn on, which runs from about 3 bandwidths below the lowest run to above the highest
  expect_equal(v("max"), 9, info = "the maximum of the runs, not of the grid the density is drawn on")
  expect_equal(v("min"), 1, info = "the minimum of the runs")
  expect_equal(v("sum"), 12)
  expect_equal(v("mean"), 4, info = "a Gaussian kernel density has the mean of the runs")
  expect_equal(v("median"), 2, tolerance = 0.05, info = "the median of the smoothed distribution lies at the middle run, not at the middle of the grid (5)")
  q1 <- v("1stQU"); q3 <- v("3rdQU")
  expect_gt(q1, 1); expect_lt(q1, 2)
  expect_gt(q3, 2); expect_lt(q3, 9)
  for (m in c("median", "1stQU", "3rdQU", "mean")) {
    x <- v(m)
    expect_true(x >= 1 && x <= 9, info = paste("the smoothed", m, "lies within the range of the runs"))
  }
  # fewer than 3 runs: nothing to smooth
  two <- data.frame(feature = "f1", A_1 = 4, A_2 = 8, check.names = FALSE)
  expect_equal(dup.merge(two, "col", "median", TRUE)$table$A, 6)
})

test_that("runs are told from the names: a first run with no suffix belongs to the sample whose other runs carry one", {
  g <- mm(".dupRunGroups")
  prot <- c("Liver_EarlyIns_Fasted_Bio1", "Liver_EarlyIns_Fasted_Bio1_R2", "Liver_EarlyIns_Fasted_Bio1_R3",
            "Liver_EarlyIns_Fasted_Bio2", "Liver_EarlyIns_Fasted_Bio2_R2", "Liver_EarlyIns_Fasted_Bio2_R3")
  expect_equal(g(prot), rep(c("Liver_EarlyIns_Fasted_Bio1", "Liver_EarlyIns_Fasted_Bio2"), each = 3),
               info = "cutting every name at its last underscore called the first runs 'Liver_EarlyIns_Fasted', one sample made of Bio1 and Bio2")
  expect_equal(g(c("S1_1", "S1_2", "S1_3", "QC_1", "QC_2")), c("S1", "S1", "S1", "QC", "QC"), info = "the page's own naming, underscore and integer")
  expect_equal(g(c("A_rep1", "A_rep2", "B_run1", "B_run2", "C-r1", "C-r2", "D.tech1", "D.tech2")), rep(c("A", "B", "C", "D"), each = 2))
})

test_that("a name is merged only when other names show it is a run of the same sample", {
  g <- mm(".dupRunGroups")
  # a name nothing else shares stays as it is, with its suffix: it is not the run of a sample we can see
  expect_equal(g(c("A_1", "A_2", "Pool", "Ctrl_R2", "Blank")), c("A", "A", "Pool", "Ctrl_R2", "Blank"))
  # a letter or a time is not a run index
  expect_equal(g(c("S1_a", "S1_b", "S2_T0", "S2_T1")), c("S1_a", "S1_b", "S2_T0", "S2_T1"))
  # a running number (Sample_1 ... Sample_14) is a list of samples, not 14 runs of one
  run.no <- paste0("Sample_", 1:14)
  expect_equal(g(run.no), run.no)
  # but 12 runs of one sample are runs
  expect_equal(unique(g(paste0("Sample_", 1:12))), "Sample")
  # two different samples are never made one: S1_1 and S10_1 share no base
  expect_equal(g(c("S1_1", "S1_2", "S10_1", "S10_2")), c("S1", "S1", "S10", "S10"))
})

test_that("the first run with no suffix is merged with its other runs, end to end, and the groups are said", {
  prot <- data.frame(feature = c("p1", "p2"),
                     B1 = c(10, 1), B1_R2 = c(20, 2), B1_R3 = c(30, 3),
                     B2 = c(100, 7), B2_R2 = c(200, 8), B2_R3 = c(300, 9),
                     Pool = c(5, 5), check.names = FALSE)
  r <- dup.merge(prot, "col", "mean")
  expect_equal(colnames(r$table), c("feature", "B1", "B2", "Pool"))
  expect_equal(r$table$B1, c(20, 2))
  expect_equal(r$table$B2, c(200, 8))
  expect_equal(r$table$Pool, c(5, 5), info = "a sample measured once is kept as it is")
  expect_equal(r$groups$Sample, c("B1", "B2"))
  expect_equal(r$groups$Runs, c(3, 3))
  expect_equal(r$groups$Names, c("B1; B1_R2; B1_R3", "B2; B2_R2; B2_R3"))
})

test_that("no name that shows a run means nothing is merged, and it is said", {
  none <- data.frame(feature = "f", Ctrl = 1, Trt = 2, Ref = 3, check.names = FALSE)
  r <- dup.merge(none, "col", "mean")
  expect_equal(r$code, 0)
  expect_null(r$table)
})

test_that("samples in rows are merged the same way and keep their layout", {
  rows <- data.frame(sample = c("A_1", "A_2", "A_3", "B_1", "B_2", "B_3"),
                     f1 = c(10, 20, 60, 5, 7, 9), f2 = c(100, 200, 500, 8, 8, 20), check.names = FALSE)
  r <- dup.merge(rows, "row", "median")
  expect_equal(colnames(r$table), c("sample", "f1", "f2"))
  expect_equal(r$table$sample, c("A", "B"))
  expect_equal(r$table$f1, c(20, 7))
  expect_equal(r$table$f2, c(200, 8))
})

test_that("values the merge has no reason to change are not changed: negative values and small ones survive, a sample with one run of 0 does not stop the merge", {
  logged <- data.frame(feature = c("f1", "f2"), A_1 = c(-2, 0.00002), A_2 = c(-4, 0.00004), A_3 = c(-6, 0.00006), check.names = FALSE)
  r <- dup.merge(logged, "col", "mean")
  expect_equal(r$table$A, c(-4, 0.00004), tolerance = 1e-6,
               info = "a merged value below 0.0001 (a log ratio, a concentration in mol/L) was set to 0")
  once <- data.frame(feature = c("f1", "f2"), A_1 = c(0, 5), A_2 = c(1, 6), A_3 = c(2, 7), Pool = c(0, 3), check.names = FALSE)
  r1 <- dup.merge(once, "col", "mean")
  expect_equal(r1$code, 1, info = "a single run that reads 0 made the correction test ask if NaN >= 1")
  expect_equal(r1$table$Pool, c(0, 3))
  many <- data.frame(feature = "f1", A_1 = 0, A_2 = 0, A_3 = 0, A_4 = 0, A_5 = 0, check.names = FALSE)
  expect_equal(dup.merge(many, "col", "mean")$code, 1, info = "five runs that are all 0 are a feature that was not seen, not an error")
})
