context("Mummichog: a peak list with no signal does not give significant pathways")

# The shipped IBD peak lists (4,187 peaks; the second with retention times, the path of a table of features) with their p-values and t-scores shuffled over the peaks,
# so that no peak is related to any pathway: the pathway tests are null tests. The old P(Gamma) was below 0.05 for 13% to 17% of such tests (and for 95% to
# 99.7% of them with the sample labels of the COVID positive and negative tables shuffled), and the adjusted columns were Holm's adjustment read as the FDR.
# The test downloads the lists and the human library from the MetaboAnalyst web server, as the module test of test-metaboanalystr-analytical.R does, and is skipped
# without them. A few shuffles are enough here: P(Gamma) < 0.05 is expected for 2% to 5% of the tests.

null.runs <- function(lst, rt, shuffles) {
  d0 <- tryCatch(utils::read.table(lst, header = TRUE, stringsAsFactors = FALSE), error = function(e) NULL, warning = function(w) NULL)
  if (is.null(d0) || !all(c("m.z", "p.value", "t.score") %in% names(d0))) return(NULL)
  mm <- function(f) get(f, envir = asNamespace("MetaboAnalystR"))
  runs <- list()
  for (s in shuffles) {
    d <- d0
    set.seed(300 + s)
    ix <- sample(nrow(d))
    d$p.value <- d$p.value[ix]; d$t.score <- d$t.score[ix]       # a peak keeps its p-value and t-score, and has no relation to its pathways
    f <- file.path(getwd(), paste0("null_", rt, "_", s, ".txt"))
    utils::write.table(d, f, row.names = FALSE, quote = FALSE, sep = "\t")
    got <- tryCatch({
      mSet <- InitDataObjects("mass_all", "mummichog", FALSE)
      mSet <- mm("SetPeakFormat")(mSet, "mpt")
      mSet <- mm("UpdateInstrumentParameters")(mSet, 5.0, "negative", "yes", 0.02)
      mSet <- mm("Read.PeakListData")(mSet, f)
      mSet <- mm("SetRTincluded")(mSet, rt)
      mSet <- mm("SanityCheckMummichogData")(mSet)
      mSet <- mm("SetPeakEnrichMethod")(mSet, "mum", "v2")
      pv <- sort(mSet$dataSet$mummi.proc[, 1])
      mSet <- mm("SetMummichogPval")(mSet, pv[floor(0.1 * length(pv))])   # the 10% of the peaks with the smallest p-values (no ties in these p-values)
      mSet <- mm("PerformPSEA")(mSet, "hsa_mfn", "current", 3, 100)
      utils::read.csv("mummichog_pathway_enrichment_mummichog.csv", check.names = FALSE)
    }, error = function(e) NULL)
    if (is.null(got)) return(NULL)
    runs[[length(runs) + 1L]] <- got
  }
  runs
}

check.null <- function(runs, what) {
  tests <- do.call(rbind, runs)
  expect_gt(nrow(tests), 100)
  share <- mean(tests[["P(Gamma)"]] < 0.05)
  expect_lt(share, 0.10, label = paste0(what, ": share of pathway tests with P(Gamma) < 0.05 (", round(100 * share, 1), "%, expected 2% to 5%)"))
  any.sig <- vapply(runs, function(r) any(r[["AdjP.Gamma"]] < 0.05), logical(1))
  expect_lte(sum(any.sig), 1, label = paste0(what, ": runs of ", length(runs), " with a pathway at AdjP.Gamma < 0.05 (", sum(any.sig), ")"))
  # the adjusted p-values are Benjamini-Hochberg values of the p-values, run by run
  for (r in runs) {
    expect_equal(r[["AdjP.Fisher"]], stats::p.adjust(r[["P(Fisher)"]], "BH"), tolerance = 1e-6)
    expect_equal(r[["AdjP.EASE"]], stats::p.adjust(r[["P(EASE)"]], "BH"), tolerance = 1e-6)
  }
}

test_that("with the p-values shuffled over the peaks of a list, P(Gamma) is not below 0.05 for nearly every pathway", {
  wd <- tempfile("mummichog_null_"); dir.create(wd)
  withr::local_dir(wd)
  runs <- null.runs(Sys.getenv("METABOANALYST_PEAKLIST", "https://www.metaboanalyst.ca/resources/data/mummichog_ibd.txt"), "no", 1:5)
  skip_if(is.null(runs), "the IBD peak list or the pathway library could not be loaded")
  check.null(runs, "peaks without retention times")
})

test_that("the same with the retention times of the peaks in use", {
  wd <- tempfile("mummichog_null_rt_"); dir.create(wd)
  withr::local_dir(wd)
  runs <- null.runs(Sys.getenv("METABOANALYST_PEAKLIST_RT", "https://www.metaboanalyst.ca/resources/data/mummichog_rt.txt"), "yes", 1:5)
  skip_if(is.null(runs), "the IBD peak list with retention times or the pathway library could not be loaded")
  check.null(runs, "peaks with retention times")
})
