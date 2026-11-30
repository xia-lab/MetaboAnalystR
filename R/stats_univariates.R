#'Fold change analysis, unpaired
#'@description Perform fold change analysis, method can be mean or median
#'@usage FC.Anal(mSetObj, fc.thresh=2, cmp.type = 0, paired=FALSE)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param fc.thresh Fold-change threshold, numeric input
#'@param cmp.type Comparison type, 0 for group 1 minus group 2, and 1 for group 
#'1 minus group 2
#'@param paired Logical, TRUE or FALSE
#'@param fc.method Character, the method to compute fold change: "classical" (default, mean/median ratio) or "limma" (log2 fold change via limma moderated model).
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
# ---------------------------------------------------------------------------
# Pairwise comparison selection (for data sets with more than two groups)
# ---------------------------------------------------------------------------
# t-test, fold-change and volcano analyses compare exactly TWO groups. When the
# data has >2 groups the user picks which pair via SetCurrentComparison(); the
# choice is stored on mSetObj$dataSet$comp.groups and honoured by every path
# (classical, Welch, Wilcoxon, limma and the fast C++ univariate tests). When no
# pair is set the first two class levels are used, preserving prior behaviour.

# Return the validated pair of group names to compare (length-2 character vector,
# ordered so grps[1] is the NUMERATOR: with cmp.type=0 the fold change is
# grps[1]/grps[2], so a feature higher in grps[1] has a positive log2 FC and sits on
# the right of the volcano.
.getComparisonGroups <- function(mSetObj){
  cls  <- mSetObj$dataSet$cls;
  lvls <- levels(cls);
  grps <- mSetObj$dataSet$comp.groups;
  if(is.null(grps) || length(grps) != 2 || !all(grps %in% lvls) || grps[1] == grps[2]){
    grps <- lvls[1:2];
  }
  grps;
}

# Restrict a samples-in-rows matrix + its class factor to the comparison pair.
# Returns a 2-level factor ordered (grpA, grpB) so downstream level[1]/level[2]
# logic and limma contrasts point at the requested groups. Used by the paths
# that consume all groups at once (limma, fast univariate F/t tests).
.getComparisonSubset <- function(data, cls, grps){
  keep <- as.character(cls) %in% grps;
  list(data = data[keep, , drop = FALSE],
       cls  = factor(as.character(cls[keep]), levels = grps),
       keep = keep);
}

#'Set the comparison pair for t-test / fold-change / volcano analysis
#'@description For data sets with more than two groups, choose which two groups
#'are compared (GroupA vs GroupB). Call this before \code{Ttests.Anal},
#'\code{FC.Anal} or \code{Volcano.Anal}. Pass \code{grpA=NULL} (or "") to reset
#'to the default (first two class levels). \code{grpA} is the numerator: with
#'\code{cmpType=0} the fold change is GroupA/GroupB, so a feature higher in GroupA
#'has a positive log2 fold change and sits on the right of the volcano.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param grpA Character, first (reference) group name
#'@param grpB Character, second group name
#'@export
SetCurrentComparison <- function(mSetObj=NA, grpA=NULL, grpB=NULL){
  mSetObj <- .get.mSet(mSetObj);
  lvls <- levels(mSetObj$dataSet$cls);
  if(is.null(grpA) || is.null(grpB) || grpA == "" || grpB == ""){
    mSetObj$dataSet$comp.groups <- NULL;   # reset to default (first two levels)
    return(.set.mSet(mSetObj));
  }
  if(!all(c(grpA, grpB) %in% lvls)){
    AddErrMsg(paste0("Invalid comparison group(s). Available groups: ",
                     paste(lvls, collapse = ", ")));
    return(.set.mSet(mSetObj));
  }
  if(grpA == grpB){
    AddErrMsg("The two comparison groups must be different.");
    return(.set.mSet(mSetObj));
  }
  mSetObj$dataSet$comp.groups <- c(grpA, grpB);
  return(.set.mSet(mSetObj));
}

#'Get available group names for pairwise comparison
#'@description Returns the class labels available for selecting a comparison
#'pair in the t-test / fold-change / volcano pages.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetComparisonGroupNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  levels(mSetObj$dataSet$cls);
}

FC.Anal <- function(mSetObj=NA, fc.thresh=2, cmp.type = 0, paired=FALSE, fc.method="classical"){

  mSetObj <- .get.mSet(mSetObj);

  # make sure threshold is above 1
  fc.thresh = ifelse(fc.thresh>1, fc.thresh, 1/fc.thresh);
  max.thresh = fc.thresh;
  min.thresh = 1/fc.thresh;

  if (fc.method == "limma" && !paired) {
    # Limma-based logFC - use row_norm (same source as classical GetFC)
    row.data <- ov_qs_read("row_norm.qs");
    # restrict to the selected comparison pair (limma uses the full design matrix)
    grps <- .getComparisonGroups(mSetObj);
    sub <- .getComparisonSubset(row.data, mSetObj$dataSet$cls, grps);
    row.mat <- as.matrix(sub$data);
    # limma logFC is a DIFFERENCE of group means, i.e. a log2 fold change only when
    # the input is on a log2 scale. Log2-transform linear data, but leave data that
    # is already log/VSN ('glog2') untouched -- re-logging it would double-log and
    # collapse the fold change (same guard as classical GetFC).
    if(.isLogScale(row.mat)){
      row.log2 <- row.mat;
    }else{
      row.log2 <- log2(row.mat);
      row.log2[!is.finite(row.log2)] <- 0;
    }
    limma.res <- GetLimmaFCandP(row.log2, sub$cls);
    # Limma coef=2 gives level[2]-level[1], but classical does level[1]/level[2]
    # Negate to match classical direction
    fc.log <- signif(-limma.res$logFC, 5);
    names(fc.log) <- rownames(limma.res);
    # Reorder to match norm columns
    fc.log <- fc.log[colnames(mSetObj$dataSet$norm)];
    if (cmp.type == 1) fc.log <- -fc.log;
    fc.all <- signif(2^abs(fc.log), 5);
    fc.all[fc.log < 0] <- signif(1/fc.all[fc.log < 0], 5);
  } else {
    res <- GetFC(mSetObj, paired, cmp.type);
    fc.all <- res$fc.all;
    fc.log <- res$fc.log;
  }
  
  inx.up <- fc.all > max.thresh;
  inx.down <- fc.all < min.thresh;
  names(inx.up) <- names(inx.down) <- names(fc.all);
  imp.inx <- inx.up | inx.down;
  sig.mat <- cbind(fc.all[imp.inx, drop=F], fc.log[imp.inx, drop=F]);
  colnames(sig.mat) <- c("Fold Change", "log2(FC)");
  
  # order by absolute log value (since symmetrical in pos and neg)
  inx.ord <- order(abs(sig.mat[,2]), decreasing=T);
  sig.mat <- sig.mat[inx.ord,,drop=F];
  
  fileName <- "fold_change.csv";
  fast.write.csv(sig.mat,file=fileName);
  # Arrow export for zero-copy Java access
  ExportResultMatArrow(sig.mat, "fc_sig_mat");

  # create a list object to store fc
  mSetObj$analSet$fc<-list (
    paired = FALSE,
    fc.method = fc.method,
    raw.thresh = fc.thresh,
    max.thresh = max.thresh,
    min.thresh = min.thresh,
    fc.all = fc.all, # note a vector
    fc.log = fc.log,
    inx.up = inx.up,
    inx.down = inx.down,
    inx.imp = imp.inx,
    sig.mat = sig.mat
  );
  return(.set.mSet(mSetObj));
}


#'Plot fold change 
#'@description Plot fold change analysis
#'@usage PlotFC(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param interactive Logical, if TRUE returns an interactive plotly figure instead of a static image. Default is FALSE.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotFC <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, interactive=F){
  mSetObj <- .get.mSet(mSetObj);
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");

  mSetObj$imgSet$fc <- imgName;

  fc = mSetObj$analSet$fc;

  fc_data <- data.frame(
    x = 1:length(fc$fc.log),
    y = fc$fc.log,
    Significance = ifelse(fc$inx.imp, "Significant", "Unsignificant"),
    label = names(fc$inx.imp)
  )

  # The plot data is what DrawFC reads: the fold-change table, nothing of the session.
  pd <- list(fc_data = fc_data);
  fig <- DrawFC(pd, img.base, format, dpi, width, interactive);
  if(interactive){
    return(fig);
  }
  .ov_plot_data(imgName, pd, "DrawFC", list(imgName = img.base, format = format, dpi = dpi, width = width), export = list(fc = fc_data));
  return(.set.mSet(mSetObj));
}

# Draws the fold-change plot from its plot data alone (pd$fc_data: x, y, Significance, label).
DrawFC <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, interactive=F){
  library(scales);
  library(ggplot2);
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width)){
    w <- 8;
  }else if(width == 0){
    w <- 7;
  }else{
    w <- width;
  }
  h <- w*6/8;

  fc_data <- pd$fc_data;

  # Assign colors based on significance and fold change
  fc_data$ColorValue <- ifelse(fc_data$Significance == "Significant", fc_data$y, NA)
  fc_data$ColorValue <- as.numeric(fc_data$ColorValue) # Ensure this is numeric
  
  sig_fc_range <- range(fc_data$ColorValue, na.rm = TRUE)
  
  fc_data$tooltip <- paste0("Label: ", fc_data$label,
                            "\nLog2FC: ", round(fc_data$y, 2)
  )
  
  # Plot
  
  p <- ggplot(fc_data, aes(x = x, y = y, label = label, text = tooltip)) +
    geom_point(aes( size = abs(y), color =ColorValue, fill=ColorValue) , shape = 21, stroke = 0.5) +  # Adjust stroke as needed
    
    scale_color_gradient2(
      low = "blue", mid = "grey", high = "red", 
      midpoint = 0, limits = sig_fc_range, 
      space = "Lab", na.value = "darkgrey", 
      guide = "colourbar", name="Log2FC"
    ) +
    scale_fill_gradient2(
      low = "blue", mid = "grey", high = "red", 
      midpoint = 0, limits = sig_fc_range, 
      space = "Lab", na.value = "darkgrey", name="Log2FC"
    ) +
    scale_size(range = c(1.5, 4), guide = "none") +
    labs(x = "Identifier", y = "Log2 Fold Change") +
    theme_bw() +
    theme(legend.position = "right") +
    geom_hline(yintercept = 0, linewidth = 1)
  
  
  if(interactive){
    ###check out this tutorial --> modify plotly object directly
    ###https://plotly.com/ggplot2/getting-started/#modify-with-build
    library(plotly);
    ggp_build <- layout(ggplotly(p, tooltip = "text"), autosize = FALSE, width = 900, height = 600)
    fig <- plotly_build(ggp_build)
    vec <- rep("rgba(22,22,22,1)", nrow(fc_data))
    attr(vec, "apiSrc") <- TRUE
    fig$x[[1]][[1]]$marker$line$color <- vec;
    fig$x[[1]][[1]]$marker$line$size <- 1;
    return(fig);
  }else{
    # Order by absolute fold change and label top 5 features
    fc_data <- fc_data[order(-abs(fc_data$y)), ]
    fc_data$top_label <- ifelse(seq_along(fc_data$y) <= 5, fc_data$label, NA)
    Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
    p <- p + ggrepel::geom_text_repel(aes(label = top_label), data = subset(fc_data, !is.na(top_label)))
    print(p);
    dev.off();
    return(invisible(NULL));
  }
}


#'Used by higher functions to calculate fold change 
#'@description Utility method to calculate FC, used in higher function
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param paired Logical, true of false
#'@param cmpType Numeric, 0 or 1
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'

# Heuristic scale detector: decide whether a data matrix is already on a
# log / variance-stabilized scale. Two tells separate the cases, both robust to
# the absolute magnitude of the data:
#   1. Linear abundance (peak areas, concentrations) is never negative; a log /
#      VSN ('glog2') transform routinely produces negative values.
#   2. A log transform COMPRESSES the dynamic range: linear MS/NMR data spans
#      orders of magnitude between low- and high-abundance features (99th/1st
#      percentile ratio typically >> 20), while logged data is compressed to a
#      small factor. Requiring BOTH a compressed range AND small magnitude
#      avoids misfiring on small-but-linear data (targeted concentration panels,
#      sum-normalized NMR bins), which are small yet still span a wide range.
# Returns TRUE when the data looks already-logged.
.isLogScale <- function(data){
  x <- as.numeric(as.matrix(data));
  x <- x[is.finite(x)];
  if(length(x) < 2){ return(FALSE); }
  if(any(x < 0)){ return(TRUE); }                 # linear abundance is never < 0
  pos <- x[x > 0];
  if(length(pos) < 2){ return(FALSE); }
  qx <- as.numeric(quantile(pos, c(0.01, 0.99), na.rm = TRUE));
  dyn.range <- if(qx[1] > 0){ qx[2] / qx[1] } else { Inf };
  (dyn.range < 20) && (qx[2] < 100);              # compressed range AND small magnitude
}

GetFC <- function(mSetObj=NA, paired=FALSE, cmpType){

  mSetObj <- .get.mSet(mSetObj);

  row.norm <- ov_qs_read("row_norm.qs");

  # groups to compare (selected pair for >2-group data; else first two levels).
  # row.norm holds all samples, so we pick the two groups by index and ignore the
  # rest — no row subsetting needed here.
  grps <- .getComparisonGroups(mSetObj);

  # --- Fold-change scale guard -------------------------------------------------
  # row_norm.qs is saved BEFORE the log/VSN transform step, so in the normal
  # raw-data flow it is on the linear abundance scale and classical fold change
  # (a ratio of group means) is valid. But when the user supplies data that is
  # ALREADY on a log / variance-stabilized scale (VSN 'glog2' output, a log2
  # matrix, etc.), the values here are already logged: a ratio of two similar
  # means is ~1 for every feature, so log2(ratio) collapses to ~0 and the volcano
  # plot shows a vertical stalk of significant-but-zero-FC points. On a log2-like
  # scale the correct log2 fold change is simply the DIFFERENCE of group means.
  is.log.scale <- .isLogScale(row.norm);

  if(paired){
    # compute the average of paired FC (unit is pair)
    # only log-transform when the data is still on the linear scale; if it is
    # already logged (e.g. VSN), re-logging would double-log and again collapse FC
    data <- if(is.log.scale) as.matrix(row.norm) else log2(as.matrix(row.norm));

    G1 <- data[which(mSetObj$dataSet$cls==grps[1]), ]
    G2 <- data[which(mSetObj$dataSet$cls==grps[2]), ]

    if(cmpType == 0){
      fc.mat <- G1-G2;
    }else{
      fc.mat <- G2-G1;
    }
    fc.log <- colMeans(fc.mat);
    fc.all <- signif(2^fc.log, 5);
  }else{
    # compute the FC of two group means (unit is group)

    data <- row.norm;
    m1 <- colMeans(data[which(mSetObj$dataSet$cls==grps[1]), ]);
    m2 <- colMeans(data[which(mSetObj$dataSet$cls==grps[2]), ]);

    if(is.log.scale){
      # data already on a log2-like scale: log2 FC = difference of group means
      d <- if(cmpType == 0){ m1 - m2 }else{ m2 - m1 };
      fc.log <- signif(d, 5);
      fc.all <- signif(2^fc.log, 5);
    }else{
      # original linear scale: classical ratio of group means
      # create a named matrix of sig vars for display
      if(cmpType == 0){
        ratio <- m1/m2;
      }else{
        ratio <- m2/m1;
      }
      fc.all <- signif(ratio, 5);
      ratio[ratio < 0] <- 0;
      fc.log <- signif(log2(ratio), 5);
      fc.log[is.infinite(fc.log) & fc.log < 0] <- -99;
      fc.log[is.infinite(fc.log) & fc.log > 0] <- 99;
    }
  }
  names(fc.all) <- names(fc.log) <- colnames(row.norm);
  return(list(fc.all = fc.all, fc.log = fc.log));
}


#'Perform t-test analysis
#'@description This function is used to perform t-test analysis.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param nonpar Logical, use a non-parametric test, T or F. False is default. 
#'@param threshp Numeric, enter the adjusted p-value (FDR) cutoff
#'@param paired Logical, is data paired (T) or not (F).
#'@param equal.var Logical, evaluates if the group variance is equal (T) or not (F).
#'@param pvalType pvalType, can be "fdr" etc.
#'@param all_results Logical, if TRUE, returns T-Test analysis results
#'for all compounds. 
#'@param tt.method Character, the t-test method to use: "classical" (default), "welch", "student", "wilcox" (non-parametric), or "limma" (moderated t-test).
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
Ttests.Anal <- function(mSetObj=NA, nonpar=F, threshp=0.05, paired=FALSE,
                        equal.var=TRUE, pvalType="fdr", all_results=FALSE, tt.method="limma"){

  mSetObj <- .get.mSet(mSetObj);

  # Map method names to internal parameters
  if (tt.method == "welch") {
    equal.var <- FALSE
    tt.method <- "classical"
  } else if (tt.method == "student") {
    equal.var <- TRUE
    tt.method <- "classical"
  } else if (tt.method == "wilcox") {
    nonpar <- TRUE
    tt.method <- "classical"
  }

  # groups to compare (selected pair for >2-group data; else first two levels).
  # Paths that consume ALL groups at once (limma design matrix, fast C++ F/t
  # tests) need the data + class factor restricted to the two groups; the
  # classical GetTtestRes path picks the two groups by index internally.
  grps <- .getComparisonGroups(mSetObj);
  sub  <- .getComparisonSubset(mSetObj$dataSet$norm, mSetObj$dataSet$cls, grps);
  sub.norm <- sub$data;
  sub.cls  <- sub$cls;

  if (tt.method == "limma" && !nonpar) {
    # Limma moderated t-test
    require(limma)
    # Optional covariate adjustment. Only applied when covariates are assigned and usable, so
    # an unadjusted design builds exactly the model it did before. exists() keeps the package
    # working standalone, where the metadata helpers are not loaded.
    cov.df <- NULL
    if (exists("ov_meta_covariate_frame")) {
      cov.df <- try(ov_meta_covariate_frame(rownames(sub.norm),
                                            mSetObj$dataSet$meta.info), silent = TRUE)
      if (inherits(cov.df, "try-error") || is.null(cov.df) || ncol(cov.df) == 0L) cov.df <- NULL
    }
    cov.nms <- if (is.null(cov.df)) character(0) else colnames(cov.df)
    cov.trm <- if (length(cov.nms)) paste0(" + `", cov.nms, "`", collapse = "") else ""
    if (paired) {
      # Paired design: block on the SUBJECT (pair id) so the group effect is
      # estimated WITHIN subject — the moderated-t analogue of a paired t-test.
      # Previously the limma branch excluded paired data, so paired+limma fell
      # through to the classical paired t-test (GetTtestRes) and produced results
      # identical to the "Classical" option while being labelled "Limma".
      pr <- as.numeric(mSetObj$dataSet$pairs)[sub$keep];
      subject <- factor(abs(pr));
      # sub.cls stays LAST so cond.coef below still selects the group coefficient.
      dd <- data.frame(subject = subject, sub.cls = sub.cls);
      if (length(cov.nms)) dd <- cbind(dd, cov.df);
      design <- model.matrix(as.formula(paste0("~ subject", cov.trm, " + sub.cls")), data = dd);
      if (length(cov.nms) && qr(design)$rank < ncol(design)) {
        warning("Ttests.Anal: covariates make the paired design rank-deficient; running unadjusted.");
        design <- model.matrix(~ subject + sub.cls);
      }
      fit <- lmFit(t(as.matrix(sub.norm)), design);
      fit <- eBayes(fit);
      cond.coef <- tail(colnames(design), 1L);   # the group (sub.cls) coefficient
      tt.res <- topTable(fit, coef = cond.coef, number = Inf, sort.by = "none");
    } else {
      # sub.cls stays FIRST so coef = 2 still selects the group coefficient.
      dd <- data.frame(sub.cls = sub.cls);
      if (length(cov.nms)) dd <- cbind(dd, cov.df);
      design <- model.matrix(as.formula(paste0("~ sub.cls", cov.trm)), data = dd)
      if (length(cov.nms) && qr(design)$rank < ncol(design)) {
        warning("Ttests.Anal: covariates make the design rank-deficient; running unadjusted.");
        design <- model.matrix(~ sub.cls)
      }
      fit <- lmFit(t(as.matrix(sub.norm)), design)
      fit <- eBayes(fit)
      tt.res <- topTable(fit, coef = 2, number = Inf, sort.by = "none")
    }
    # The group coefficient is level[2]-level[1], while the fold change, the classical
    # t-test and the fast t-test are all level[1]-level[2]. Negate for the same reason
    # FC.Anal negates limma's logFC, so a feature's t and its fold change agree in sign
    # and the t.score ranking that feeds pathway analysis points the same way.
    t.stat <- -tt.res$t
    p.value <- tt.res$P.Value
    names(t.stat) <- names(p.value) <- rownames(tt.res)
    # Reorder to match norm columns
    t.stat <- t.stat[colnames(mSetObj$dataSet$norm)]
    p.value <- p.value[colnames(mSetObj$dataSet$norm)]
  } else if(.on.public.web & !nonpar & !paired & RequireFastUnivTests(mSetObj)){
    res <- PerformFastUnivTests(sub.norm, sub.cls, var.equal=equal.var);
    t.stat <- res[,1];
    p.value <- res[,2];
    names(t.stat) <- names(p.value) <- colnames(mSetObj$dataSet$norm);
  } else {
    res <- GetTtestRes(mSetObj, paired, equal.var, nonpar);
    t.stat <- res[,1];
    p.value <- res[,2];
    names(t.stat) <- names(p.value) <- colnames(mSetObj$dataSet$norm);
  }
  
  p.log <- -log10(p.value);
  fdr.p <- p.adjust(p.value, "fdr");
  
  if(all_results==TRUE){
    
    all.mat <- data.frame(signif(t.stat,5), signif(p.value,5), signif(p.log,5), signif(fdr.p,5));
    
    if(nonpar){
      tt.nm = "Wilcoxon Rank Test";  
      file.nm <- "wilcox_rank_all.csv"
      colnames(all.mat) <- c("V", "p.value", "-log10(p)", "FDR");
    }else{
      tt.nm = "T-Tests";
      file.nm <- "t_test_all.csv";
      colnames(all.mat) <- c("t.stat", "p.value", "-log10(p)", "FDR");
    }
    fast.write.csv(all.mat, file=file.nm);
    # Arrow export for zero-copy Java access (all results)
    ExportResultMatArrow(all.mat, "tt_all_mat");
  }

  if(pvalType=="fdr"){
    inx.imp <- fdr.p <= threshp;
  }else{
    inx.imp <- p.value <= threshp;
  }
  
  sig.num <- sum(inx.imp, na.rm = TRUE);
  AddMsg(paste("A total of", sig.num, "significant features were found."));
  
  if(sig.num > 0){
    sig.t <- t.stat[inx.imp];
    sig.p <- p.value[inx.imp];
    lod<- -log10(sig.p);
    sig.q <-fdr.p[inx.imp];
    
    sig.mat <- cbind(sig.t, sig.p, lod, sig.q);
    colnames(sig.mat) <- c("t.stat", "p.value", "-log10(p)", "FDR");
    ord.inx <- order(sig.p);
    sig.mat <- sig.mat[ord.inx,,drop=F];
    sig.mat <- signif(sig.mat, 5);
    
    if(nonpar){
      tt.nm = "Wilcoxon Rank Test";
      file.nm <- "wilcox_rank.csv"
      colnames(sig.mat) <- c("V", "p.value", "-log10(p)", "FDR");
    } else if(tt.method == "limma") {
      tt.nm = "Moderated T-test (Limma)";
      file.nm <- "t_test.csv";
      colnames(sig.mat) <- c("t.stat", "p.value", "-log10(p)", "FDR");
    } else {
      tt.nm = ifelse(equal.var, "Student's T-test", "Welch's T-test");
      file.nm <- "t_test.csv";
      colnames(sig.mat) <- c("t.stat", "p.value", "-log10(p)", "FDR");
    }
    fast.write.csv(sig.mat, file=file.nm);
    # Arrow export for zero-copy Java access (significant results)
    ExportResultMatArrow(sig.mat, "tt_sig_mat");

    tt <- list (
      tt.nm = tt.nm,
      tt.method = tt.method,
      sig.nm = file.nm,
      sig.num = sig.num,
      paired = paired,
      pval.type = pvalType,
      raw.thresh = threshp,
      t.score = t.stat,
      p.value = p.value,
      p.log = p.log,
      inx.imp = inx.imp,
      sig.mat = sig.mat,
      fdr.p = fdr.p,
      adjust.method = pvalType
    );
  }else{
    if(nonpar){
      tt.nm = "Wilcoxon Rank Test";
    } else if(tt.method == "limma") {
      tt.nm = "Moderated T-test (Limma)";
    } else {
      tt.nm = ifelse(equal.var, "Student's T-test", "Welch's T-test");
    }
    tt <- list (
      tt.nm = tt.nm,
      tt.method = tt.method,
      sig.num = sig.num,
      paired = paired,
      pval.type = pvalType,
      raw.thresh = threshp,
      t.score = t.stat,
      p.value = p.value,
      p.log = p.log,
      inx.imp = inx.imp,
      fdr.p = fdr.p,
      adjust.method = pvalType
    );
  }
  
  mSetObj$analSet$tt <- tt;
  
  if(.on.public.web){
    .set.mSet(mSetObj);
    return(as.numeric(sig.num));
  }
  return(.set.mSet(mSetObj));
}

#'Plot t-test 
#'@description Plot t-test
#'@usage PlotTT(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.   
#'@param interactive Logical, if TRUE returns an interactive plotly figure instead of a static image. Default is FALSE.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotTT <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, interactive=F){
  mSetObj <- .get.mSet(mSetObj);
  
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  mSetObj$imgSet$tt <- imgName;
  
  tt_data <- data.frame(
    p_log = mSetObj$analSet$tt$p.log,
    fdr_log = -log10(mSetObj$analSet$tt$fdr.p),
    label = names(mSetObj$analSet$tt$p.log),
    seq = seq_along(mSetObj$analSet$tt$p.log),
    Status = factor(ifelse(mSetObj$analSet$tt$inx.imp, "Significant", "Unsignificant")),
    P.Value = mSetObj$analSet$tt$p.value,
    FDR = mSetObj$analSet$tt$fdr.p
  )

  # The plot data is what DrawTT reads: the per-feature table, the threshold, the adjustment method and the axis label.
  pd <- list(tt_data = tt_data,
             p.thresh = mSetObj$analSet$tt$raw.thresh,
             adjust.method = mSetObj$analSet$tt$adjust.method,
             xlab = GetVariableLabel(mSetObj$dataSet$type));
  fig <- DrawTT(pd, img.base, format, dpi, width, interactive);
  if(interactive){
    return(fig);
  }
  .ov_plot_data(imgName, pd, "DrawTT", list(imgName = img.base, format = format, dpi = dpi, width = width), export = list(tt = tt_data));
  return(.set.mSet(mSetObj));
}

# Draws the t-test plot from its plot data alone (pd: tt_data, p.thresh, adjust.method, xlab).
DrawTT <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, interactive=F){
  library(ggplot2)
  library(scales);
  
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width)){
    w <- 8;
  }else if(width == 0){
    w <- 7;
  }else{
    w <- width;
  }
  h <- w * 6 / 8;

  tt_data <- pd$tt_data;
  p.thresh <- pd$p.thresh
  adjust.method <- pd$adjust.method
  # Assuming your data frame is set up correctly as tt_data
  tt_data$p_log_rescaled <- rescale(tt_data$p_log)  # Rescale p_log for sizing
  # Create a copy of p_log to use for coloring significant points
  tt_data$color_value <- ifelse(tt_data$Status == "Significant", tt_data$p_log, NA)
  if (all(is.na(tt_data$color_value))) {
     tt_data$color_value <- 1;
     low.fill <- high.fill <- "darkgrey";
   }else{
     low.fill <- "yellow";
     high.fill <- "red";
   }
  # Now create the ggplot
  if(adjust.method == "fdr"){
  # plot based on raw p for gradient, even cutoff is based on fdr # cannot plot cutoff line
  # p <- ggplot(tt_data, aes(x=seq, y=p_log, label=label, FDR=FDR, P.Value=P.Value)) +
    p <- ggplot(tt_data, aes(x=seq, y=fdr_log, label=label, FDR=FDR, P.Value=P.Value)) +
    theme_bw() +
    geom_point(aes(size = p_log, color =color_value, fill=color_value), shape = 21, stroke = 0.5) +
    scale_color_gradient(low = "black", high = "black", na.value = "black", guide="none") +
    scale_fill_gradient(low = low.fill, high = high.fill, na.value = "darkgrey", guide = "colourbar", name="-log(FDR.p)") +
    scale_size_continuous(range = c(1, 4), guide="none") + # Adjust size range as needed
    labs(x = pd$xlab, y = "-log10(FDR.p)") +
    geom_hline(yintercept = -log10(p.thresh), linetype = "dashed", color = "blue", size=0.5) # Add horizontal line at p-value threshold

  }else{
  p <- ggplot(tt_data, aes(x=seq, y=p_log, label=label, FDR=FDR, P.Value=P.Value)) +
    theme_bw() +
    geom_point(aes(size = p_log, color =color_value, fill=color_value), shape = 21, stroke = 0.5) +
    scale_color_gradient(low = "black", high = "black", na.value = "black", guide="none") +
    scale_fill_gradient(low = low.fill, high = high.fill, na.value = "darkgrey", guide = "colourbar", name="-log(raw.p)") +
    scale_size_continuous(range = c(1, 4), guide="none") + # Adjust size range as needed
    labs(x = pd$xlab, y = "-log10(raw.p)") +
    geom_hline(yintercept = -log10(p.thresh), linetype = "dashed", color = "blue", size=0.5) # Add horizontal line at p-value threshold
  }
  
  if (interactive) {
    library(plotly);
    ggp_build <- layout(ggplotly(p, tooltip = c("label", "FDR", "P.Value")), autosize = FALSE, width = 900, height = 600)
    fig <- plotly_build(ggp_build)
    vec <- rep("rgba(22,22,22,1)", nrow(tt_data))
    attr(vec, "apiSrc") <- TRUE
    fig$x[[1]][[1]]$marker$line$color <- vec;
    fig$x[[1]][[1]]$marker$line$size <- 1;
    return(fig);
  } else {
    tt_data <- tt_data[order(-tt_data$fdr_log), ]
    tt_data$top_label <- ifelse(seq_along(tt_data$fdr_log) <= 5, tt_data$label, NA)
    Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
    p <- p + ggrepel::geom_text_repel(aes(label = top_label), data = subset(tt_data, !is.na(top_label)))
    print(p);
    dev.off();
    return(invisible(NULL));
  }
}

#'Perform Volcano Analysis
#'@description Perform volcano analysis
#'@usage Volcano.Anal(mSetObj=NA, paired=FALSE, fcthresh, 
#'cmpType, nonpar=F, threshp, equal.var=TRUE, pval.type="raw")
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param paired Logical, T if data is paired, F if data is not.
#'@param fcthresh Numeric, input the fold change threshold
#'@param cmpType Comparison type, 0 indicates group 1 vs group 2, and 1 indicates group 2 vs group 1
#'@param nonpar Logical, indicate if a non-parametric test should be used (T or F)
#'@param threshp Numeric, indicate the p-value threshold
#'@param equal.var Logical, indicates if the group variance is equal (T) or unequal (F)
#'@param pval.type To indicate raw p-values, use "raw". To indicate FDR-adjusted p-values, use "fdr".  
#'@param fc.method Character, the fold change method: "classical" (default) or "limma". When "limma" is used, moderated t-statistics are also applied.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
Volcano.Anal <- function(mSetObj=NA, paired=FALSE, fcthresh,
                         cmpType, nonpar=F, threshp, equal.var=TRUE, pval.type="raw", fc.method="classical", tt.method=NULL){

  mSetObj <- .get.mSet(mSetObj);

  # Note, volcano is based on t-tests and fold change analysis.
  # The p-values come from the test named by tt.method ("limma", "student", "welch" or "wilcox").
  # When it is not given, the mode decides as the page documents it: "limma" (moderated) takes
  # limma's moderated t-test; "classical" takes Student's t-test, Welch's when equal.var is FALSE,
  # or the Wilcoxon rank test when nonpar is TRUE. It used to take Ttests.Anal's default (limma),
  # so a Classical volcano reported limma p-values while the page said Student's t-test.
  if (is.null(tt.method) || !nzchar(tt.method)) {
    tt.method <- if (identical(fc.method, "limma")) "limma"
                 else if (isTRUE(nonpar)) "wilcox"
                 else if (isTRUE(equal.var)) "student" else "welch"
  }
  if(.on.public.web){ Ttests.Anal(NA, nonpar, threshp, paired, equal.var, pval.type, tt.method=tt.method) } else { mSetObj <- Ttests.Anal(mSetObj, nonpar, threshp, paired, equal.var, pval.type, tt.method=tt.method) };
  mSetObj <- .get.mSet(mSetObj);
  p.value <- mSetObj$analSet$tt$p.value;

  if(pval.type == "fdr"){
    p.value <- p.adjust(p.value, "fdr");
  }

  inx.p <- p.value <= threshp;
  p.log <- -log10(p.value);

  #### fc analysis
  if(.on.public.web){ FC.Anal(NA, fcthresh, cmpType, paired, fc.method) } else { mSetObj <- FC.Anal(mSetObj, fcthresh, cmpType, paired, fc.method) };
  mSetObj <- .get.mSet(mSetObj);
  
  fcthresh = ifelse(fcthresh>1, fcthresh, 1/fcthresh);
  max.xthresh <- log2(fcthresh);
  min.xthresh <- log2(1/fcthresh);
  
  fc.log <- mSetObj$analSet$fc$fc.log;
  fc.all <- mSetObj$analSet$fc$fc.all;
  
  inx.up <- mSetObj$analSet$fc$inx.up;
  inx.down <- mSetObj$analSet$fc$inx.down;
  
  # each fold change's p-value is found by its feature's name: the t-tests run on the normalized table, the fold
  # changes on the row-normalized one, which can hold fewer features (the ratio features of a ratio normalization
  # are only in the former; a feature with no positive value is dropped from the latter)
  p.value <- p.value[names(fc.all)]
  inx.p <- inx.p[names(fc.all)]
  p.log <- p.log[names(fc.all)]
  
  # create named sig table for display
  inx.imp <- (inx.up | inx.down) & inx.p;
  sig.var <- cbind(fc.all[inx.imp,drop=F], fc.log[inx.imp,drop=F], p.value[inx.imp,drop=F], p.log[inx.imp,drop=F]);
  
  if(pval.type == "fdr"){
    colnames(sig.var) <- c("FC", "log2(FC)", "p.adjusted", "-log10(p.adjusted)");
  }else{
    colnames(sig.var) <- c("FC", "log2(FC)", "raw.pval", "-log10(p)");
  }
  
  # first order by log(p), then by log(FC)
  ord.inx <- order(sig.var[,4], abs(sig.var[,2]), decreasing=T);
  sig.var <- sig.var[ord.inx,,drop=F];
  sig.var <- signif(sig.var,5);
  
  fileName <- "volcano.csv";
  fast.write.csv(signif(sig.var,5), file=fileName);
  # Arrow export for zero-copy Java access
  ExportResultMatArrow(sig.var, "volcano_sig_mat");

# Create all features table
all.var <- cbind(fc.all, fc.log, p.value, p.log);

if(pval.type == "fdr"){
    colnames(all.var) <- c("FC", "log2(FC)", "p.adjusted", "-log10(p)");
}else{
    colnames(all.var) <- c("FC", "log2(FC)", "raw.pval", "-log10(p)");
}

# Order all features: first by -log10(p), then by |log2(FC)|
ord.all <- order(all.var[,4], abs(all.var[,2]), decreasing=TRUE);  # Column 4 = -log10(p), Column 2 = log2(FC)
all.var <- all.var[ord.all, , drop=F];

# Save all results
fast.write.csv(signif(all.var, 5), file="volcano_all.mat");

  volcano <- list (
    fc.method = fc.method,
    tt.method = tt.method,   # the test the p-values come from
    tt.nm = mSetObj$analSet$tt$tt.nm,
    pval.type = pval.type,
    raw.threshx = fcthresh,
    raw.threshy = threshp,
    paired = paired,
    max.xthresh = max.xthresh,
    min.xthresh = min.xthresh,
    thresh.y = -log10(threshp),
    fc.all = fc.all,
    fc.log = fc.log,
    inx.up = inx.up,
    inx.down = inx.down,
    p.log = p.log,
    inx.p = inx.p,
    sig.mat = sig.var,
    all.mat = signif(all.var, 5),
    p.value = p.value

  );
  mSetObj$analSet$volcano <- volcano;
  return(.set.mSet(mSetObj));
}

#'Create volcano plot
#'@description For labelling interesting points, it is defined by the following rules:
#'need to be signficant (sig.inx) and or 2. top 5 p, or 2. top 5 left, or 3. top 5 right. 
#'@usage PlotVolcano(mSetObj=NA, imgName, plotLbl, plotTheme, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param plotLbl Logical, plot labels, 1 for yes and 0 for no.
#'@param plotTheme plotTheme, numeric, canbe 0, 1 or 2
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.   
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'

PlotVolcano <- function(mSetObj=NA, imgName, plotLbl, plotTheme, format="png", dpi=default.dpi, width=NA, labelNum=5, interactive=F){
    .load.scripts.on.demand("util_volcano.Rc");
    return(my.plot.volcano(mSetObj, imgName, plotLbl, plotTheme, format, dpi,  width, labelNum, interactive));
}

#'ANOVA
#'@description Perform anova and only return p values and MSres (for Fisher's LSD)
#'@param x Input the data to perform ANOVA
#'@param cls Input class labels
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
aof <- function(x, cls) {
  aov(x ~ cls);
}


#'Kruskal-Wallis
#'@description Perform  Kruskal-Wallis Test
#'@param x Input data to perform Kruskal-Wallis
#'@param cls Input class labels
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
kwtest <- function(x, cls) {
  kruskal.test(x ~ cls);
}

#'Fisher for ANOVA
#'@description Perform  Fisher LSD for ANOVA, used in higher function 
#'@param aov.obj Input the anova object
#'@param thresh Numeric, input the alpha threshold 
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
FisherLSD <- function(aov.obj, thresh){
  return(my.lsd.test(aov.obj,"cls", alpha=thresh));
}

#'Return only the signicant comparison names
#'@description Return only the signicant comparison names, used in higher function 
#'@param tukey Input tukey output
#'@param cut.off Input numeric cut-off
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
parseTukey <- function(tukey, cut.off){
  inx <- tukey$cls[,"p adj"] <= cut.off;
  .posthocPairs(rownames(tukey$cls)[inx], tukey$cls[inx, "p adj"]);
}

# "A - B (p=0.0012); A - C (p=0.031)": each significant pair with the p-value it was
# judged on. The names alone told the reader which pairs differ but not how strongly,
# and the p-values were computed and then dropped. LSD p-values are rounded to 6
# decimals upstream, so an exact 0 is shown as its bound.
.posthocPairs <- function(nms, pvals){
  if(length(nms) == 0) return("");
  ptxt <- ifelse(pvals == 0, "p<1e-06", paste0("p=", signif(pvals, 3)));
  paste0(nms, " (", ptxt, ")", collapse="; ");
}

#'Return only the signicant comparison names
#'@description Return only the signicant comparison names, used in higher function 
#'@param fisher Input fisher object 
#'@param cut.off Numeric, set cut-off
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
parseFisher <- function(fisher, cut.off){
  inx <- fisher[,"pvalue"] <= cut.off;
  .posthocPairs(rownames(fisher)[inx], fisher[inx, "pvalue"]);
}

#' Perform ANOVA analysis
#' @description ANOVA analysis
#' @usage ANOVA.Anal(mSetObj=NA, nonpar=FALSE, thresh=0.05, all_results=FALSE)
#' @param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#' @param nonpar Logical, use a non-parametric test (T) or not (F)
#' @param thresh Numeric, from 0 to 1, indicate the p-value threshold
#' @param all_results Logical, if TRUE, it will output the ANOVA results for all compounds 
#' @author Jeff Xia\email{jeff.xia@mcgill.ca}
#' McGill University, Canada
#' License: MIT
#' @export
#'
ANOVA.Anal<-function(mSetObj=NA, nonpar=FALSE, thresh=0.05, all_results=FALSE) {
  
  mSetObj <- .get.mSet(mSetObj);
  if(!nonpar){
    aov.nm <- "One-way ANOVA";
  }else{
    aov.nm <- "Kruskal Wallis Test";
  }
  
  sig.num <- 0;
  aov.res <- sig.mat <- NULL;
  
  data <- as.matrix(mSetObj$dataSet$norm);
  cls <- mSetObj$dataSet$cls;
  if(.on.public.web & !nonpar & RequireFastUnivTests(mSetObj)){
    res <- PerformFastUnivTests(data, cls);
  } else {
    my.res <- GetFtestRes(mSetObj, nonpar);
    aov.res <- my.res$aov.res;
    res <- my.res$f.res;
  }
  
  fstat <- res[,1];
  p.value <- res[,2];
  names(fstat) <- names(p.value) <- colnames(data);
  fdr.p <- p.adjust(p.value, "fdr");
  
  #if(all_results==TRUE){
    all.mat <- data.frame(signif(fstat,5), signif(p.value,5), signif(-log10(p.value),5), signif(fdr.p,5));
    rownames(all.mat) <- names(p.value);
    colnames(all.mat) <- c("F.stat", "p.value", "-log10(p)", "FDR");
    ord.inx <- order(p.value);
    ord.mat <- all.mat[ord.inx,];
    fast.write.csv(ord.mat, "anova_all_results.csv")
  #}
  
  inx.imp <- fdr.p <= thresh;
  sig.num <- sum(inx.imp, na.rm = TRUE);
  AddMsg(paste(c("A total of", sig.num, "significant features were found."), collapse=" "));
  
  res <- 0;
  sig.f <- sig.p <- sig.fdr <- 1;
  
  if(sig.num > 0){
    res <- 1;
    sig.f <- fstat[inx.imp];
    sig.p <- p.value[inx.imp];
    sig.fdr <- fdr.p[inx.imp];
    if(exists("aov.res")){
      ov_qs_save(aov.res[inx.imp], file="aov_res_imp.qs");
    }
    sig.mat <- all.mat[inx.imp,];
    ord.inx <- order(sig.mat$p.value);
    sig.mat <- sig.mat[ord.inx,];
  }else{
    # sig.mat contain top 10 (sig or not does not matter) for report;
    sig.mat <- ord.mat[1:10,];
    # the fits of an earlier run's significant features must not be read as this run's
    if(file.exists("aov_res_imp.qs")){
      file.remove("aov_res_imp.qs");
    }
  }

  aov<-list (
    aov.nm = aov.nm,
    nonpar = nonpar,
    sig.num = sig.num,
    raw.thresh = thresh,
    thresh = -log10(thresh), # only used for plot threshold line
    p.value = p.value,
    p.log = -log10(p.value),
    fdr.p = fdr.p,
    inx.imp = inx.imp,
    sig.f = sig.f,
    sig.p = sig.p,
    sig.fdr = sig.fdr,
    sig.mat = sig.mat
  );
  
  mSetObj$analSet$aov <- aov;
  
  if(.on.public.web){
    .set.mSet(mSetObj);
    return(res);
  }else{
    return(.set.mSet(mSetObj));
  }
}

# Do posthoc tests on significant features from ANOVA tests
Calculate.ANOVA.posthoc <- function(mSetObj=NA, post.hoc="fisher", thresh=0.05, max.sig=1000){
  
  mSetObj <- .get.mSet(mSetObj);
  sig.num <- mSetObj$analSet$aov$sig.num;
  inx.imp <- mSetObj$analSet$aov$inx.imp;
  sig.f <- mSetObj$analSet$aov$sig.f;
  sig.p <- mSetObj$analSet$aov$sig.p;
  sig.fdr <- mSetObj$analSet$aov$sig.fdr;
  nonpar <- mSetObj$analSet$aov$nonpar;
  cmp.res <- NULL;
  post.nm <- NULL;
  refit <- FALSE;

  # No feature passed the threshold. Report the lowest-p features rather than nothing,
  # the same fallback ANOVA.Anal applies to its own table. Without this the code below
  # builds a 4-column frame from the scalar placeholders and assigns 5 column names.
  if(sig.num == 0){
    top <- mSetObj$analSet$aov$sig.mat;   # ANOVA.Anal already holds the 10 lowest-p features
    if(is.null(top) || nrow(top) == 0){
      return(.set.mSet(mSetObj));
    }
    nms <- rownames(top);
    sig.f   <- stats::setNames(as.numeric(top[,1]), nms);
    sig.p   <- stats::setNames(as.numeric(top[,2]), nms);
    sig.fdr <- stats::setNames(as.numeric(top[,4]), nms);
    all.nms <- names(mSetObj$analSet$aov$p.value);
    inx.imp <- stats::setNames(all.nms %in% nms, all.nms);
    sig.num <- length(nms);
    refit <- TRUE;   # aov_res_imp.qs holds only features that passed the threshold, never these
  }

  if(nonpar){
    sig.mat <- data.frame(signif(sig.f,5), signif(sig.p,5), signif(-log10(sig.p),5), signif(sig.fdr,5), 'NA');
    colnames(sig.mat) <- c("chi.squared", "p.value", "-log10(p)", "FDR", "Post-Hoc");
    fileName <- "kw_posthoc.csv";
  }else{     
    fileName <- "anova_posthoc.csv";    
    
    # do post-hoc only for signficant entries
    # note aov obj is not avaible using fast version
    # need to recompute using slower version for the sig ones
    # aov_res_imp.qs is written by ANOVA.Anal only when something passed the threshold,
    # so the fallback above has no cached fits to read and recomputes them.
    if(refit || (.on.public.web & RequireFastUnivTests(mSetObj)) || !file.exists("aov_res_imp.qs")){
      data <- as.matrix(mSetObj$dataSet$norm);
      cls <- mSetObj$dataSet$cls;
      aov.imp <- apply(data[,inx.imp,drop=FALSE], 2, aof, cls);
    }else{
      aov.imp <- ov_qs_read("aov_res_imp.qs");
    }
    
    # note this is only for post-hoc analysis. max 1000 in case too large
    if(sig.num > max.sig){
      # update inx.imp   
      my.ranks <- rank(sig.p);
      inx.imp <- my.ranks <= max.sig;
      aov.imp <- aov.imp[inx.imp];
    }
    
    # Every pairwise comparison, one row each, to anova_posthoc_pairs.csv: the table's
    # post-hoc column names only the significant pairs, and a reader who asks about a
    # pair that did not pass has nowhere else to find its p-value.
    pair.rows <- function(nm, tab, dcol, pcol){
      data.frame(Feature = nm, Comparison = rownames(tab), Difference = signif(tab[, dcol], 5),
                 p.value = signif(tab[, pcol], 5), stringsAsFactors = FALSE, row.names = NULL);
    }
    if(post.hoc=="tukey"){
      tukey.res<-lapply(aov.imp, TukeyHSD, conf.level=1-thresh);
      my.cmp.res <- unlist(lapply(tukey.res, parseTukey, cut.off=thresh));
      post.nm = "Tukey's HSD";
      pairs.df <- do.call(rbind, lapply(names(tukey.res), function(nm) pair.rows(nm, tukey.res[[nm]]$cls, "diff", "p adj")));
    }else{
      fisher.res<-lapply(aov.imp, FisherLSD, thresh);
      my.cmp.res <- unlist(lapply(fisher.res, parseFisher, cut.off=thresh));
      post.nm = "Fisher's LSD";
      pairs.df <- do.call(rbind, lapply(names(fisher.res), function(nm) pair.rows(nm, fisher.res[[nm]], "Difference", "pvalue")));
    }
    if(!is.null(pairs.df) && nrow(pairs.df) > 0){
      pairs.df <- pairs.df[order(match(pairs.df$Feature, names(sort(sig.p))), pairs.df$p.value), , drop=FALSE];
      fast.write.csv(pairs.df, file="anova_posthoc_pairs.csv", row.names=FALSE);
    }
    # each feature's post-hoc result is found by its name: the fits are in data column order, while sig.p is in
    # p-value order in the fallback above; a feature not tested (beyond the top max.sig) gets NA
    cmp.res <- unname(my.cmp.res[names(sig.p)]);
    # post hoc only top 1000;
    
    if(sig.num > max.sig){
      post.nm <- paste0(post.nm, " (top ", max.sig, ")");
    }
    # create the result dataframe,
    # note, the last column is string, not double
    sig.mat <- data.frame(signif(sig.f,5), signif(sig.p,5), signif(-log10(sig.p),5), signif(sig.fdr,5), cmp.res);
    colnames(sig.mat) <- c("f.value", "p.value", "-log10(p)", "FDR", post.nm);
  }
  
  rownames(sig.mat) <- names(sig.p);
  # order the result simultaneously
  ord.inx <- order(sig.p, decreasing = FALSE);
  sig.mat <- sig.mat[ord.inx,,drop=F];
  
  # note only display max for web (save all to the file)
  fast.write.csv(sig.mat,file=fileName);
  # Arrow export for zero-copy Java access
  ExportResultMatArrow(sig.mat, "aov_sig_mat");
  if(sig.num > max.sig){
    sig.mat <- sig.mat[1:max.sig,];
  }
  
  aov <- mSetObj$analSet$aov; 
  # add to the list, don't use append, as it does not overwrite
  aov$sig.nm <- fileName;
  aov$post.hoc <- post.hoc;
  aov$sig.mat <- sig.mat;
  
  mSetObj$analSet$aov <- aov;
  return(.set.mSet(mSetObj));  
}

#'Plot ANOVA 
#'@description Plot ANOVA 
#'@usage PlotANOVA(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.   
#'@param interactive Logical, if TRUE returns an interactive plotly figure instead of a static image. Default is FALSE.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotANOVA <- function(mSetObj=NA, imgName="", format="png", dpi=default.dpi, width=NA,interactive=F){
  mSetObj <- .get.mSet(mSetObj)
  
  img.base <- imgName;
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep = "")
  
  mSetObj$imgSet$anova <- imgName
  
  aov <- mSetObj$analSet$aov;
  
  df <- data.frame(
    seq = seq_along(aov$p.value),
    label = names(aov$p.value),
    p.log = aov$p.log,
    p.value = aov$p.value,
    inx.imp = aov$inx.imp,
    fdr.p = aov$fdr.p
  )
  
  # The plot data is what DrawANOVA reads: the per-feature table and the axis label.
  pd <- list(df = df, xlab = GetVariableLabel(mSetObj$dataSet$type));
  fig <- DrawANOVA(pd, img.base, format, dpi, width, interactive);
  if(interactive){
    return(fig);
  }
  .ov_plot_data(imgName, pd, "DrawANOVA", list(imgName = img.base, format = format, dpi = dpi, width = width));
  return(.set.mSet(mSetObj));
}

# Draws the ANOVA plot from its plot data alone (pd: df (seq, label, p.log, p.value, inx.imp, fdr.p), xlab).
DrawANOVA <- function(pd, imgName="", format="png", dpi=default.dpi, width=NA, interactive=F){
  library(plotly)
  library(ggplot2)
  
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep = "")
  
  if (is.na(width)) {
    w <- 9
  } else if (width == 0) {
    w <- 7
  } else {
    w <- width
  }
  h <- w * 6 / 9
  
  df <- pd$df;
  df$p.log <- as.numeric(df$p.log)
  df$color_value <- ifelse(df$inx.imp == 1, df$p.log, NA)
  
  
  # Create a ggplot object
  p <- ggplot(df, aes(x = seq, y = p.log, text = paste("Label: ", label, "<br>p-value: ", signif(p.value,4), "<br>FDR: ", signif(fdr.p,4)))) +
    geom_point(aes(color = color_value, size = p.log)) + # Use color_value for color scale
    scale_color_gradient(low = "yellow", high = "red", na.value = "darkgrey", name="-log10(raw-p)") + # Gradient from light blue to dark grey
    labs(
      x = pd$xlab,
      y = "-log10(raw-p)",
    ) +
    theme_minimal()+
    theme(
      panel.grid.major = element_blank(),  # Remove major gridlines
      panel.grid.minor = element_blank(),  # Remove minor gridlines
      axis.line = element_line(color = "black")  # Add axis lines
    )

  if(interactive){
    # Convert the ggplot object to a plotly object
    plotly_obj <- ggplotly(p, tooltip = "text")

    # Export the plotly object
    return(plotly_obj);
  }else{
    # Order by p.log (descending) and label top 5 features
    df <- df[order(-df$p.log), ]
    df$top_label <- ifelse(seq_along(df$p.log) <= 5, df$label, NA)
    Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
    p <- p + ggrepel::geom_text_repel(aes(label = top_label), data = subset(df, !is.na(top_label)))
    print(p)
    dev.off();
  }
  return(invisible(NULL));
}

#'Plot Compound View 
#'@description Plots a bar-graph of selected compound over groups 
#'@usage PlotCmpdView(mSetObj=NA, cmpdNm, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param cmpdNm Input a name for the compound 
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.   
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

PlotCmpdView <- function(mSetObj=NA, cmpdNm, format="png", dpi=default.dpi, width=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  
  if(.on.public.web){
    load_ggplot()
  }
  
  if(mSetObj$dataSet$type.cls.lbl=="integer"){
    cls <- as.factor(as.numeric(levels(mSetObj$dataSet$cls))[mSetObj$dataSet$cls]);
  }else{
    cls <- mSetObj$dataSet$cls;
  }
  
  imgName <- mSetObj$dataSet$url.var.nms[cmpdNm];
  imgName <- paste(imgName, "_dpi", dpi, ".", format, sep="");
  
  my.width <- 200;
  adj.width <- 90*length(levels(cls))+20;
  if(adj.width > my.width){
    my.width <- adj.width;
  }
  
  x <- mSetObj$dataSet$norm[, cmpdNm]
  y <- cls
  df <- data.frame(conc = x, class = y)
  col <- unique(GetColorSchema(y))
  
  w <- my.width/72
  h <- 325/72
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="transparent");
  
  p <- ggplot2::ggplot(df, aes(x=class, y=conc, fill=class)) + geom_boxplot(notch=FALSE, outlier.shape = NA, outlier.colour=NA) + theme_bw() + geom_jitter(size=1)
  p <- p + theme(axis.title.x = element_blank(), axis.title.y = element_blank(), legend.position = "none")
  p <- p + stat_summary(fun.y=mean, colour="yellow", geom="point", shape=18, size=3, show.legend = FALSE)
  p <- p + theme(text = element_text(size=15), plot.margin = margin(t=0.20, r=0.25, b=0.55, l=0.25, "cm"))
  p <- p + scale_fill_manual(values=col) + ggtitle(cmpdNm) + theme(axis.text.x = element_text(angle=45, hjust=1))
  p <- p + theme(plot.title = element_text(size = 13, hjust=0.5, face="bold"), axis.text = element_text(size=10))
  print(p)
  dev.off()
  return(imgName);
}

##############################################
##############################################
########## Utilities for web-server ##########
##############################################
##############################################

#'Sig Table for Fold-Change Analysis
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetSigTable.FC <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  GetSigTable(mSetObj$analSet$fc$sig.mat, "fold change analysis", mSetObj$dataSet$type);
}

GetFCSigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(CleanNumber(mSetObj$analSet$fc$sig.mat));
}

GetFCSigRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  rownames(mSetObj$analSet$fc$sig.mat);
}

GetFcSigUpMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$fc$fc.log;
  red.inx<- which(mSetObj$analSet$fc$inx.up);
  if(sum(red.inx) > 0){
    return(unname(as.matrix(cbind(red.inx, lod[red.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetFcSigUpIDs  <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  red.inx<- which(mSetObj$analSet$fc$inx.up);
  if(sum(red.inx) > 0){
    return(names(mSetObj$analSet$fc$fc.log)[red.inx]);
  }else{
    return("NA");
  }
}

GetFcSigDnMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$fc$fc.log;
  blue.inx<- which(mSetObj$analSet$fc$inx.down);
  if(sum(blue.inx) > 0){
    return(unname(as.matrix(cbind(blue.inx, lod[blue.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetFcSigDnIDs  <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  blue.inx<- which(mSetObj$analSet$fc$inx.down);
  if(sum(blue.inx) > 0){
    return(names(mSetObj$analSet$fc$fc.log)[blue.inx]);
  }else{
    return("NA");
  }
}

GetFcUnsigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$fc$fc.log;
  inx.imp <- mSetObj$analSet$fc$inx.up | mSetObj$analSet$fc$inx.down;
  blue.inx<- which(!inx.imp);
  if(sum(blue.inx) > 0){
    return(unname(as.matrix(cbind(blue.inx, lod[blue.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetFcUnsigIDs  <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$fc$fc.log;
  inx.imp <- mSetObj$analSet$fc$inx.up | mSetObj$analSet$fc$inx.down;
  blue.inx<- which(!inx.imp);
  if(sum(blue.inx) > 0){
    return(names(mSetObj$analSet$fc$fc.log)[blue.inx]);
  }else{
    return("NA");
  }
}

GetFCSigColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  colnames(mSetObj$analSet$fc$sig.mat);
}

GetAovSigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(CleanNumber(as.matrix(mSetObj$analSet$aov$sig.mat[, 1:4])));
}

GetAovSigRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  rownames(mSetObj$analSet$aov$sig.mat);
}

GetAovSigColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  colnames(mSetObj$analSet$aov$sig.mat[, 1:4]);
}

GetAovPostHocSig <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if(ncol(mSetObj$analSet$aov$sig.mat)>4){
  mSetObj$analSet$aov$sig.mat[,5];
  }else{
  rep(0, nrow(mSetObj$analSet$aov$sig.mat));
  }
  
}

#'Sig Table for Anova
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetSigTable.Anova <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  GetSigTable(mSetObj$analSet$aov$sig.mat, "One-way ANOVA and post-hoc analysis", mSetObj$dataSet$type);
}

GetAnovaUpMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$aov$p.log;
  red.inx<- which(mSetObj$analSet$aov$inx.imp);
  if(sum(red.inx) > 0){
    return(unname(as.matrix(cbind(red.inx, lod[red.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetAovUpIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  red.inx<- which(mSetObj$analSet$aov$inx.imp);
  if(sum(red.inx) > 0){
    return(names(mSetObj$analSet$aov$p.log)[red.inx]);
  }else{
    return("NA");
  }
}

GetAnovaDnMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$aov$p.log;
  blue.inx <- which(!mSetObj$analSet$aov$inx.imp);
  if(sum(blue.inx) > 0){
    return(unname(as.matrix(cbind(blue.inx, lod[blue.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetAovDnIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  blue.inx<- which(!mSetObj$analSet$aov$inx.imp);
  if(sum(blue.inx) > 0){
    return(names(mSetObj$analSet$aov$p.log)[blue.inx]);
  }else{
    return("NA");
  }
}

GetAnovaCmpds <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  names(mSetObj$analSet$aov$p.log);
}

GetAnovaSigFileName <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$analSet$aov$sig.nm;
}

#'Sig Table for T-test Analysis
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetSigTable.TT <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  GetSigTable(mSetObj$analSet$tt$sig.mat, "t-tests", mSetObj$dataSet$type);
}

#'T-test matrix
#'@description Return a double matrix with 2 columns - p values and lod
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT

GetTTSigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(CleanNumber(mSetObj$analSet$tt$sig.mat));
}

GetTTSigRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  rownames(mSetObj$analSet$tt$sig.mat);
}

GetTTSigColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  colnames(mSetObj$analSet$tt$sig.mat);
}

GetTtUpMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$tt$p.log;
  red.inx<- which(mSetObj$analSet$tt$inx.imp);
  if(sum(red.inx) > 0){
    return(unname(as.matrix(cbind(red.inx, lod[red.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetTtUpIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  red.inx<-which(mSetObj$analSet$tt$inx.imp);
  if(sum(red.inx) > 0){
    return(names(mSetObj$analSet$tt$p.log)[red.inx]);
  }else{
    return("NA");
  }
}

GetTtDnMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  lod <- mSetObj$analSet$tt$p.log;
  blue.inx <- which(!mSetObj$analSet$tt$inx.imp);
  
  if(sum(blue.inx) > 0){
    return(unname(as.matrix(cbind(blue.inx, lod[blue.inx]))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetTtDnIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  blue.inx<-which(!mSetObj$analSet$tt$inx.imp);
  if(sum(blue.inx) > 0){
    return(names(mSetObj$analSet$tt$p.log)[blue.inx]);
  }else{
    return("NA");
  }
}

GetTtCmpds <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  names(mSetObj$analSet$tt$p.log);
}

GetTtestSigFileName <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$analSet$tt$sig.nm;
}

#'Retrieve T-test p-values
#'@description Utility method to get p values
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param paired Default set to FALSE
#'@param equal.var Default set to TRUE
#'@param nonpar Use non-parametric tests, default is set to FALSE
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
GetTtestRes <- function(mSetObj=NA, paired=FALSE, equal.var=TRUE, nonpar=F){
  
  mSetObj <- .get.mSet(mSetObj);
  # groups to compare (selected pair for >2-group data; else first two levels)
  grps <- .getComparisonGroups(mSetObj);
  inx1 <- which(mSetObj$dataSet$cls==grps[1]);
  inx2 <- which(mSetObj$dataSet$cls==grps[2]);
  if(length(inx1) ==1 || length(inx2) == 1){
    equal.var <- TRUE; # overwrite use option if one does not have enough replicates
  }
  data <- as.matrix(mSetObj$dataSet$norm);
  if(!exists("mem.tt")){
    require("memoise");
    mem.tt <<- memoise(.get.ttest.res);
  }
  return(mem.tt(data, inx1, inx2, paired, equal.var, nonpar));
}

.get.ttest.res <- function(data, inx1, inx2, paired=FALSE, equal.var=TRUE, nonpar=F){
  
  print("Performing regular t-tests ....");
  univ.test.par <- function(x){t.test(x[inx1], x[inx2], paired = paired, var.equal = equal.var)};
  univ.test.nonpar <- function(x){wilcox.test(x[inx1], x[inx2], paired = paired)};

  if(nonpar){
    univ.test <- univ.test.nonpar;
  }else{
    univ.test <- univ.test.par;
  }

  my.fun <- function(x) {
    tmp <- try(univ.test(x));
    if(class(tmp) == "try-error") {
      # try non-par for robust estimation, applicable when each group contain same values (all 0 vs all 1)
      if(!nonpar){ 
        tmp <- try(univ.test.nonpar(x));
        if(class(tmp) == "try-error") {  
            return(c(NA, NA));
        }
        return(c(tmp$statistic, tmp$p.value));
      }
    }else{
      return(c(tmp$statistic, tmp$p.value));
    }
  }
  res <- apply(data, 2, my.fun);
  return(t(res));
}

GetFtestRes <- function(mSetObj=NA, nonpar=F){
  
  if(!exists("mem.aov")){
    require("memoise");
    mem.aov <<- memoise(.get.ftest.res);
  }
  
  mSetObj <- .get.mSet(mSetObj);  
  data <- as.matrix(mSetObj$dataSet$norm);
  cls <- mSetObj$dataSet$cls;
  print("using cache .......");
  return(mem.aov(data, cls, nonpar));
}

.get.ftest.res <- function(data, cls, nonpar){
  
  print("Performing regular ANOVA F-tests ....");
  
  aov.res <- my.res <- NULL;
  if(!nonpar){
    aov.res <- apply(data, 2, aof, cls);
    anova.res <- lapply(aov.res, anova);
    my.res <- unlist(lapply(anova.res, function(x) { c(x["F value"][1,], x["Pr(>F)"][1,])}));        
  }else{
    anova.res <- apply(data, 2, kwtest, cls);
    my.res <- unlist(lapply(anova.res, function(x) {c(x$statistic, x$p.value)}));
  }
  my.res <- list(
    aov.res = aov.res,
    f.res = data.frame(matrix(my.res, nrow=ncol(data), byrow=T), stringsAsFactors=FALSE)
  );
  return(my.res);
}

#'Utility method to perform the univariate analysis automatically
#'@description The approach is computationally expensive,and fails more often 
#'get around: make it lazy unless users request, otherwise the default t-test will also be affected
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT

GetUnivReport <- function(mSetObj=NA){
  return(my.univ.report(mSetObj));
}

ContainInfiniteTT<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if(sum(!is.finite(mSetObj$analSet$tt$sig.mat))>0){
    return("true");
  }
  return("false");
}

GetVolcanoDnMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- (vcn$inx.up | vcn$inx.down) & vcn$inx.p;
  blue.inx <- which(!imp.inx);
  
  if(sum(blue.inx)>0){
    xs <- vcn$fc.log[blue.inx]
    ys <- vcn$p.log[blue.inx];
    return(unname(as.matrix(cbind(xs, ys))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetVolcanoUpLftMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- vcn$inx.down & vcn$inx.p;
  red.inx <- which(imp.inx);
  if(sum(red.inx)>0){
    xs <- vcn$fc.log[red.inx]
    ys <- vcn$p.log[red.inx];
    return(unname(as.matrix(cbind(xs, ys))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetVolcanoUpRgtMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- vcn$inx.up & vcn$inx.p;
  red.inx <- which(imp.inx);
  if(sum(red.inx)>0){
    xs <- vcn$fc.log[red.inx]
    ys <- vcn$p.log[red.inx];
    return(unname(as.matrix(cbind(xs, ys))));
  }else{
    return(unname(as.matrix(cbind(-1, -1))));
  }
}

GetVolcanoUpLftIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- vcn$inx.down & vcn$inx.p;
  red.inx <- which(imp.inx);
  if(sum(red.inx)>0){
    return(names(mSetObj$analSet$volcano$fc.log)[red.inx]);
  }else{
    return("NA");
  }
}

GetVolcanoUpRgtIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- vcn$inx.up & vcn$inx.p;
  red.inx <- which(imp.inx);
  if(sum(red.inx)>0){
    return(names(mSetObj$analSet$volcano$fc.log)[red.inx]);
  }else{
    return("NA");
  }
}

GetVolcanoDnIDs <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  vcn <- mSetObj$analSet$volcano;
  imp.inx <- (vcn$inx.up | vcn$inx.down) & vcn$inx.p;
  blue.inx <- which(!imp.inx);
  if(sum(blue.inx)>0){
    return(names(mSetObj$analSet$volcano$fc.log)[blue.inx]);
  }else{
    return("NA");
  }
}

GetVolcanoCmpds <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  names(mSetObj$analSet$volcano$fc.log);
}

#'Volcano indices
#'@description Get indices of top n largest/smallest number
#'@param vec Vector containing volcano indices
#'@param n Numeric
#'@param dec Logical, default set to TRUE
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
GetTopInx <- function(vec, n, dec=T){
  inx <- order(vec, decreasing = dec)[1:n];
  # convert to T/F vec
  vec<-rep(F, length=length(vec));
  vec[inx] <- T;
  return (vec);
}

#'Sig table for Volcano Analysis
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetSigTable.Volcano <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  GetSigTable(mSetObj$analSet$volcano$sig.mat, "volcano plot", mSetObj$dataSet$type);
}

GetVolcanoSigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(CleanNumber(mSetObj$analSet$volcano$sig.mat));
}

GetVolcanoSigRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(rownames(mSetObj$analSet$volcano$sig.mat));
}

GetVolcanoSigColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(colnames(mSetObj$analSet$volcano$sig.mat));
}

GetVolcanoAllMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  
  # Check if all.mat exists, otherwise use sig.mat
  if (!is.null(mSetObj$analSet$volcano$all.mat)) {
    all.mat <- CleanNumber(mSetObj$analSet$volcano$all.mat);
  } else {
    all.mat <- CleanNumber(mSetObj$analSet$volcano$sig.mat);
  }
  
  # Limit to top 1000 rows if more than 1000 exist
  if (nrow(all.mat) > 1000) {
    all.mat <- all.mat[1:1000, , drop=F];
  }
  
  return(all.mat);
}

GetVolcanoAllRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  
  # Check if all.mat exists, otherwise use sig.mat
  if (!is.null(mSetObj$analSet$volcano$all.mat)) {
    all.mat <- mSetObj$analSet$volcano$all.mat;
  } else {
    all.mat <- mSetObj$analSet$volcano$sig.mat;
  }
  
  # Limit to top 1000 rows if more than 1000 exist
  if (nrow(all.mat) > 1000) {
    return(rownames(all.mat)[1:1000]);
  }
  
  return(rownames(all.mat));
}

GetVolcanoAllColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  
  # Check if all.mat exists, otherwise use sig.mat
  if (!is.null(mSetObj$analSet$volcano$all.mat)) {
    return(colnames(mSetObj$analSet$volcano$all.mat));
  } else {
    return(colnames(mSetObj$analSet$volcano$sig.mat));
  }
}


ContainInfiniteVolcano <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if(sum(!is.finite(mSetObj$analSet$volcano$sig.mat))>0){
    return("true");
  }
  return("false");
}

GetAovSigNum <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$aov$sig.num);
}
