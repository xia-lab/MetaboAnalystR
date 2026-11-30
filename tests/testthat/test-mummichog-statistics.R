context("Mummichog pathway statistics: P(Gamma), the adjusted columns, the combined p-value and the peak cutoff")

# The functions under test are the package's internal ones.
mm <- function(f) get(f, envir = asNamespace("MetaboAnalystR"))

test_that("P(Gamma) is the share of the tests in which a random list hit the pathway whose p-value is at most the pathway's", {
  gamma.p <- mm(".mummichog.gamma.p")
  # three permutations of four pathways: 1 = the random list did not hit the pathway (not a test)
  perm <- list(matrix(c(0.01, 1, 0.5, 1), ncol = 1), matrix(c(0.02, 1, 1, 1), ncol = 1), matrix(c(1, 1, 0.5, 0.2), ncol = 1))
  # tests with a hit: 0.01 0.02 0.5 0.5 0.2 -> five
  expect_equal(gamma.p(perm, c(0.015, 0.4, 0.001)), c((1 + 1) / 6, (1 + 3) / 6, (1 + 0) / 6))
  expect_equal(gamma.p(perm, 1), 1, info = "a pathway no peak hit is not tested")
  expect_true(all(is.na(gamma.p(list(matrix(c(1, 1), ncol = 1)), c(0.01, 0.5)))), info = "no permutation hit any pathway")
  # never 0, and never above 1
  expect_gt(gamma.p(perm, 1e-9), 0)
  expect_lte(max(gamma.p(perm, c(0.4, 0.9, 0.99999))), 1)
})

test_that("a null of mostly 1s does not make every pathway significant (P(Gamma) was below 0.05 for 94% to 99% of the tests of data with shuffled labels)", {
  gamma.p <- mm(".mummichog.gamma.p")
  set.seed(1)
  # 150 pathways, 100 permutations: a pathway is hit in 35% of the tests and then has a p-value that is uniform on (0, 1)
  perm <- lapply(1:100, function(i) matrix(ifelse(runif(150) < 0.35, runif(150), 1), ncol = 1))
  # the real list hits every pathway and, under no signal, has p-values of the same kind
  obs <- runif(150)
  expect_lt(mean(gamma.p(perm, obs) < 0.05), 0.12)
  expect_gt(median(gamma.p(perm, obs)), 0.3)
})

test_that("a permutation's p-values are computed as the real list's are: Fisher's exact test on total - set size compounds outside the pathway, and the EASE score", {
  perm.p <- mm("ComputeMummichogPermPvals")
  all.cpds <- paste0("C", 1:40)
  pathways <- list(cpds = list(paste0("C", 1:8), c("C5", "C9", "C10", "C11", "C12"), paste0("C", 30:40)), name = c("A", "B", "Z"))
  query <- c("C1", "C2", "C3", "C9", "C20")            # five compounds, hitting pathway A three times and B once
  mz <- stats::setNames(as.list(101:140), all.cpds)    # one m/z per compound
  out <- perm.p(query, all.cpds, pathways, NULL, as.numeric(unlist(mz[query])), mz)
  expect_length(out, 3)
  hits <- as.integer(out[[2]])
  expect_equal(hits, c(3L, 1L, 0L))
  total <- 40; k <- length(query); m <- c(8, 5, 11)
  # the real list's formulas (.compute.mummichogSigPvals)
  fet <- stats::phyper(hits - 1, m, total - m, k, lower.tail = FALSE)
  expect_equal(as.numeric(out[[1]]), fet)
  ease <- vapply(1:3, function(i) if (hits[i] == 0) 1 else stats::fisher.test(matrix(c(hits[i] - 1, m[i] - hits[i] + 1, k - hits[i], total + hits[i] - m[i] - k), nrow = 2), alternative = "greater")$p.value, numeric(1))
  expect_equal(as.numeric(out[[3]]), ease)
})

test_that("the adjusted columns of the table are Benjamini-Hochberg values across the pathways, not Holm's", {
  skip_if_not(exists("fast.write.csv", envir = asNamespace("MetaboAnalystR")), "fast.write.csv is not in this build")
  save.tab <- mm(".save.mummichog.restable")
  p <- c(0.001, 0.004, 0.02, 0.03, 0.2, 0.5)
  # the columns of the table of .compute.mummichogSigPvals (res.mat[, 1:11]); the function drops Total and Sig (7 and 8)
  tab <- cbind("Pathway total" = 20, Hits.total = 10, Hits.sig = 3, Expected = 1, FET = p, EASE = pmin(1, 2 * p), Total = 10, Sig = 3,
               Gamma = pmin(1, 3 * p), Emp.Hits = 1, Empirical = 0.01)
  rownames(tab) <- paste0("path", 1:6)
  f <- tempfile(fileext = ".csv")
  save.tab(tab, paste0("C0", 1:6), f)
  out <- utils::read.csv(f, check.names = FALSE)
  expect_equal(out$AdjP.Fisher, stats::p.adjust(p, "BH"))
  expect_equal(out$AdjP.EASE, stats::p.adjust(pmin(1, 2 * p), "BH"))
  expect_equal(out$AdjP.Gamma, stats::p.adjust(pmin(1, 3 * p), "BH"))
  expect_false(isTRUE(all.equal(out$AdjP.Fisher, stats::p.adjust(p, "holm"))), info = "the columns were Holm-adjusted and read as the FDR")
})

test_that("the mummichog and GSEA p-values of a pathway are combined by Simes' method, which keeps its level for the correlated tests of one analysis", {
  comb <- mm(".combine.dependent.pvals")
  expect_equal(comb(c(0.01, 0.3, 0.01, 0.9), c(0.2, 0.4, 0.01, 1)), c(0.02, 0.4, 0.01, 1))
  expect_equal(comb(0.2, 0.01), comb(0.01, 0.2))
  # two one-sided z tests of the same data, correlation 0.5 (the p-values of mummichog and GSEA of shuffled data have a rank correlation of 0.3)
  set.seed(3)
  n <- 100000; rho <- 0.5
  z1 <- rnorm(n); z2 <- rho * z1 + sqrt(1 - rho^2) * rnorm(n)
  p1 <- 1 - pnorm(z1); p2 <- 1 - pnorm(z2)
  fisher <- pchisq(-2 * (log(p1) + log(p2)), 4, lower.tail = FALSE)
  expect_gt(mean(fisher < 0.05), 0.07)             # Fisher's method assumes independent tests: 8% here
  expect_lt(mean(comb(p1, p2) < 0.05), 0.0525)      # Simes keeps its level
})

test_that("a share of the peaks is taken by rank: exactly that many, a tie in the p-value broken by the larger |t|", {
  set.seed(5)
  n <- 1000
  # the Benjamini-Hochberg values of a table tie in long runs: 50 distinct small values, a run of 200 at 0.25, the rest at 0.9
  p <- c(seq(1e-6, 5e-5, length.out = 50), rep(0.25, 200), rep(0.9, n - 250))
  tsc <- c(rep(5, 50), seq(4, 1, length.out = 200)[sample(200)], rep(0.5, n - 250))
  mz <- as.character(100 + seq_len(n) / 10)
  mSet <- list(paramSet = list(mumDataContainsPval = 1, peakFormat = "mpt"),
               dataSet = list(mummi.proc = data.frame(p.value = p, m.z = mz, t.score = tsc, stringsAsFactors = FALSE)))
  out <- SetMummichogPvalFromPercent(mSet, 0.1)
  expect_false(is.numeric(out) && length(out) == 1 && out == 0, info = "the peaks of a run of ties are enough: the call must not stop")
  expect_equal(out$dataSet$N, 100)
  # the 50 peaks below the run, then the 50 peaks of the run with the largest |t|
  tie.rows <- 50 + order(-abs(tsc[51:250]))[1:50]
  expect_equal(sort(out$dataSet$input_mzlist), sort(mz[c(1:50, tie.rows)]))
  # the cutoff of the old call, p <= the p-value of the last peak, takes the whole run
  expect_equal(out$dataSet$cutoff, 0.25)
  all.of.run <- SetMummichogPval(mSet, 0.25)
  expect_equal(all.of.run$dataSet$N, 250)
})

test_that("a list whose peaks barely differ is ranked and cut like any other (the old default stopped with 'No significant features')", {
  set.seed(8)
  n <- 600
  p <- sort(runif(n, 0.8, 1))
  mSet <- list(paramSet = list(mumDataContainsPval = 1, peakFormat = "mpt"),
               dataSet = list(mummi.proc = data.frame(p.value = p, m.z = as.character(100 + seq_len(n) / 10), t.score = rnorm(n), stringsAsFactors = FALSE)))
  out <- SetMummichogPvalFromPercent(mSet, 0.1)
  expect_equal(out$dataSet$N, 60)
  expect_equal(sort(out$dataSet$input_mzlist), sort(mSet$dataSet$mummi.proc$m.z[1:60]))
})

test_that("the default cutoff is the p-value of the last peak of the share, in as few digits as take exactly that peak", {
  cut.for <- mm(".mummichog.cutoff.for.count")
  p <- sort(c(0.0031, 0.0094, 0.012, 0.0149, 0.0152, 0.08, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9))
  expect_equal(cut.for(p, 4), 0.015)             # 0.0149 -> 0.015, which is below the next peak, 0.0152
  expect_equal(cut.for(p, 5), 0.02)              # the shortest number from 0.0152 up that stays below the next peak, 0.08
  expect_equal(sum(p <= cut.for(p, 6)), 6)
  # a run of ties holds the n-th peak: whichever of the run or the peaks before it is nearer the count wanted
  q <- sort(c(1:30 / 1e5, rep(0.25, 40), rep(0.9, 130)))
  expect_equal(sum(q <= cut.for(q, 40)), 30)      # 30 before the run, 70 with it: 30 is nearer to 40 than 70
  expect_equal(sum(q <= cut.for(q, 60)), 70)      # 70 is nearer to 60 than 30
  # a run that holds the n-th peak and is more than twice n, with fewer than 11 peaks before it, cannot be cut: no cutoff (it used to be 1e-5, which also took nothing)
  expect_equal(cut.for(rep(0.93, 50), 5), 0)
  # a long run after some distinct peaks: the peaks before it
  r <- sort(c(1:40 / 1e4, rep(0.93, 960)))
  expect_equal(sum(r <= cut.for(r, 100)), 40)
})
