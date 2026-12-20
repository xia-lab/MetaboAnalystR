#'View individual compounds related to a given metabolite set
#'@description View individual compounds related to a given metabolite set
#'Functions for various plots for enrichment analysis
#'@usage PlotQEA.MetSet(mSetObj=NA, setNM, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param setNM Input the name of the metabolite set 
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

PlotQEA.MetSet<-function(mSetObj=NA, setNM, format="png", dpi=default.dpi, width=NA){

  mSetObj <- .get.mSet(mSetObj);
  # clean the name, some contains space and special characters, will
  # cause trouble as image name
  imgNM <- gsub("\\|", "_", setNM);
  imgNM <- gsub("/", "_", imgNM);
  imgNM <- gsub(" *", "", imgNM);
  if(nchar(imgNM) > 18){
    imgNM <-substr(imgNM, 0, 18);
  }
  imgName <- paste(imgNM, "dpi", dpi, ".", format, sep="");
  
  if(is.na(width)){
    w <- 7;
  }else if(width == 0){
    w <- 7;
  }else{
    w <- width;
  }
  
  h <- w;
  
  mSetObj$imgSet$qea.mset<-imgName;
  
  # hits in the current mset
  mset <- current.msetlib$member[[setNM]];
  hit.cmpds <- mSetObj$analSet$qea.hits[[setNM]];
  hit.pvals <- mSetObj$analSet$qea.pvals[hit.cmpds];

  #reorder based on p vals
  ord.inx <- order(hit.pvals);
  hit.cmpds <- hit.cmpds[ord.inx]; 
  hit.pvals <- signif(hit.pvals[ord.inx],3); 

  if(.on.public.web){
    load_lattice()
    load_ggplot()
  }

  # get p values
  mSetObj$analSet$qea.pvals[];

  # need to reshape data to be one vector
  num <- length(hit.cmpds);
  len <- length(mSetObj$dataSet$cls);

  # PERFORMANCE FIX: Pre-allocate vectors instead of growing them in loop
  # Growing vectors with c() is O(n²) because it copies the entire vector each iteration
  # Pre-allocation is O(n) and 10-100x faster for large datasets
  total_len <- num * len;
  conc.vec <- numeric(total_len);
  lbl.vec <- character(total_len);
  cls.vec <- character(total_len);

  if(mSetObj$dataSet$cls.type == "disc"){
    for(i in 1:num){
        cmpd <- hit.cmpds[i];
        idx_start <- (i - 1) * len + 1;
        idx_end <- i * len;

        conc.vec[idx_start:idx_end] <- mSetObj$analSet$msea.data[,cmpd];
        cls.vec[idx_start:idx_end] <- as.character(mSetObj$dataSet$cls);
        cmpd.p <- paste(cmpd, " (p=", hit.pvals[i], ")", sep="");
        lbl.vec[idx_start:idx_end] <- rep(cmpd.p, len);
    }
    cls.vec <- as.factor(cls.vec);

  }else{ # continuous value
    for(i in 1:num){
        cmpd <- hit.cmpds[i];
        idx_start <- (i - 1) * len + 1;
        idx_end <- i * len;

        conc.vec[idx_start:idx_end] <- mSetObj$analSet$msea.data[,cmpd];
        cls.vec[idx_start:idx_end] <- mSetObj$dataSet$cls;
        cmpd.p <- paste(cmpd, " (p=", hit.pvals[i], ")", sep="");
        lbl.vec[idx_start:idx_end] <- rep(cmpd.p, len);
    }
    cls.vec <- as.numeric(cls.vec);
  }

  lbl.vec <- factor(lbl.vec, levels = unique(lbl.vec));

  num <- length(hit.cmpds);
  boxdata <- data.frame(Feature = lbl.vec, Abundance = conc.vec, Class = cls.vec)
  
  # calculate width based on the dataset number
  if(num == 1){
    if(mSetObj$dataSet$cls.type == "disc"){
        p <- ggplot(data = boxdata, aes(x=Class, y=Abundance)) + geom_boxplot(aes(fill=Class), outlier.shape = NA, outlier.colour=NA)
        p <- p + theme(plot.title = element_text(hjust = 0.5)) + guides(fill=guide_legend(title="Group"))
        p <- p + xlab(lbl.vec) + ylab("Relative Abundance") + theme_bw()
    }else{
        p <- ggplot(data = boxdata, aes(x=Abundance, y=Class)) + geom_point(shape=1) + geom_smooth(method=lm, se=FALSE) 
        p <- p + theme(plot.title = element_text(hjust = 0.5)) + guides(fill=guide_legend(title="Association"))
        p <- p + xlab(lbl.vec) + xlab("") + theme_bw()
    }
    
    ggsave(p, filename = imgName, dpi=dpi, width=7, height=6, limitsize = FALSE)

  }else{

    if(num<10){
      w = 12
      h <- 6
      cols = 3
    }else if(num<5){
      w = 7
      h = 7
      cols = 2
    }else{
      w = 10
      h <- num * 0.55
      cols = 4
    }
    if(mSetObj$dataSet$cls.type == "disc"){
        bp <- ggplot(boxdata, aes(x=Class, y=Abundance, group=Class)) + 
        geom_boxplot(aes(fill=Class), outlier.shape = NA, outlier.colour=NA) + theme_bw()
        bp <- bp + facet_wrap(. ~ Feature) + xlab("") + ylab("Relative Abundance")
    }else{
        bp <- ggplot(data = boxdata, aes(x=Abundance, y=Class)) + geom_point(shape=1) + geom_smooth(method=lm, se=FALSE) + theme_bw()
        bp <- bp + facet_wrap(. ~ Feature) + ylab("Response") + xlab("Relative Abundance")
    }
    ggsave(bp, filename = imgName, dpi=dpi, width=w, height=h, limitsize = FALSE)
  }

  mSetObj$imgSet$current.img <- imgName;
  
  if(.on.public.web){
    .set.mSet(mSetObj);
    return(imgName);
  }
  return(.set.mSet(mSetObj));
}

#'Plot the compound concentration data compared to the reference concentration range
#'@description Plot the compound concentration data compared to the reference concentration range
#'@usage PlotConcRange(mSetObj, nm, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param nm of the input compound
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

PlotConcRange<-function(mSetObj=NA, nm, format="png", dpi=default.dpi, width=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  
  inx <- which(names(mSetObj$analSet$ssp.lows)==nm);
  lows <- mSetObj$analSet$ssp.lows[[inx]];
  
  if(length(lows)==1 && is.na(lows)){
    return();
  }
  
  #conc<-dataSet$norm[inx];
  means <- mSetObj$analSet$ssp.means[[inx]];
  highs <- mSetObj$analSet$ssp.highs[[inx]];
  
  cmpdNm <- mSetObj$analSet$ssp.mat[inx,1];
  conc <- as.numeric(mSetObj$analSet$ssp.mat[inx,2]);
  hmdbID <- mSetObj$analSet$ssp.mat[inx,3];
  imgName <<- paste(hmdbID, "dpi", dpi, ".png", sep="");
  
  if(is.na(width)){
    w <- h <- 6;
  }else if(width == 0){
    w <- 5;
  }else{
    w <- h <- width;
  }
  
  mSetObj$imgSet$conc.range <- imgName;
  mSetObj$imgSet$current.img <- imgName;
  
  rng <- range(lows, highs, conc);
  ext <- (rng[2]-rng[1])/8;
  max.rg <- rng[2]+ext;
  min.rg <- ifelse(rng[1]-ext>=0, rng[1]-ext, 0);
  unit <- "(umol)"
  if(mSetObj$dataSet$biofluid =="urine"){
    unit <- "(umol/mmol_creatine)"
  }
  
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  concplot(means, lows, highs, xlim=c(min.rg, max.rg), labels = paste("Study ", 1:length(lows)),
           main=cmpdNm, xlab=paste("Concentration Range", unit), ylab="Study Reference")
  abline(v=c(range(lows, highs), conc), col=c("lightgrey", "lightgrey", "orange"), lty=c(5, 5, 5), lwd=c(1,1,2));
  
  # label the measured the concentration to the side
  text(conc, 0, conc, pos=4, col="orange");
  # extend the left end of axis to look natural without labeling
  axis(1, at=c(min.rg-ext, min.rg), label=F, lwd.tick=0);
  
  dev.off();
  
  mSetObj$imgSet$current.img <- imgName;
  
  if(.on.public.web){
    .set.mSet(mSetObj);
    return(imgName);
  }
  
  return(.set.mSet(mSetObj));
}

#'Plot over-representation analysis (ORA)
#'@description Plot over-representation analysis (ORA)
#'@usage PlotORA(mSetObj=NA, imgName, imgOpt, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param imgOpt "net" 
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

# The normalized enrichment score of each set of the current result, when that result is a GSEA (gsea_like) one: the NES the
# analysis stored for exactly these sets, else NULL (an over-representation result, or a score of another result).
.ora.nes <- function(mSetObj){
  v <- mSetObj$analSet$ora.nes; m <- mSetObj$analSet$ora.mat;
  if(is.null(v) || is.null(m) || length(v) != nrow(m) || !setequal(names(v), rownames(m))) return(NULL);
  v
}

PlotORA <- function(mSetObj=NA, imgName, imgOpt, format="png", dpi=default.dpi, width=NA, topN = 25){

  mSetObj <- .get.mSet(mSetObj);

  # Record this call into the command history so the AI dashboard's per-figure
  # "Refine" control can resolve the figure (gallery key = imgName base) back to
  # its producing command. The recorded string must contain the QUOTED imgName.
  # Append directly to the LOCAL mSetObj$cmdSet (committed by this function's
  # final .set.mSet) — NOT via RecordRCommand()'s return value, which is 1 on the
  # public web (.set.mSet) and would clobber mSetObj.
  mSetObj$cmdSet <- c(mSetObj$cmdSet, paste0('PlotORA(mSet, "', imgName, '", "', imgOpt, '", "', format, '", ', dpi, ')'));

  # --- 1. PREPARE DATA FOR NETWORK (Use ALL data, Keep Original IDs) ---
  # The network needs the IDs (rownames) to match the database, not English names.
  res.mat.all <- mSetObj$analSet$ora.mat;
  folds.all <- res.mat.all[,3]/res.mat.all[,2];
  pvals.all <- res.mat.all[,4];
  # Note: We do NOT rename folds.all, so it keeps IDs (e.g. hsa00123)
  
  # --- 2. PREPARE DATA FOR BARPLOT (Use TopN, Rename to Short Names) ---
  res.mat.plot <- res.mat.all;
  if(nrow(res.mat.plot) > topN){
    res.mat.plot <- res.mat.plot[1:topN, ];
  }
  
  folds.plot <- res.mat.plot[,3]/res.mat.plot[,2];
  # A GSEA result has no expected count: its bars are each set's normalized enrichment score
  nes <- .ora.nes(mSetObj);
  if(!is.null(nes)) folds.plot <- as.numeric(nes[rownames(res.mat.plot)]);
  # Rename to human readable names ONLY for the barplot
  names(folds.plot) <- GetShortNames(rownames(res.mat.plot));
  pvals.plot <- res.mat.plot[,4];
  
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  # record img
  mSetObj$imgSet$ora <- imgName
  mSetObj$imgSet$current.img <- imgName;
  
  # The plot data is what DrawMSEAOverview reads: the enrichment ratio and p-value of the top sets (short names).
  pd <- list(folds = folds.plot, pvals = pvals.plot, nes = !is.null(nes));
  DrawMSEAOverview(pd, img.base, format, dpi, width);
  .ov_plot_data(imgName, pd, "DrawMSEAOverview", list(imgName = img.base, format = format, dpi = dpi, width = width));
  
  if(.on.public.web){
    # Use the ALL / Original ID data for the network
    mSetObj$analSet$enrich.net <- PlotEnrichNet.Overview(folds.all, pvals.all);
  }
  
  return(.set.mSet(mSetObj));
}

# Draws the enrichment overview bar chart from its plot data alone (pd: folds, pvals), for PlotORA.
DrawMSEAOverview <- function(pd, imgName, format="png", dpi=default.dpi, width=NA){
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(is.na(width)){
    w <- 9;
  }else if(width == 0){
    w <- 9;
  }else{
    w <-width;
  }
  h <- w;
  
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  
  # Use the TopN / Renamed data for the barplot
  # a GSEA result: the bars are NES, from zero to either side
  PlotMSEA.Overview(pd$folds, pd$pvals, xlab=if(isTRUE(pd$nes)) "Normalized enrichment score (NES)" else "Enrichment Ratio");
  dev.off();
  return(invisible(NULL));
}

#'Plot rank-based (GSEA) metabolite-set enrichment overview
#'@description Horizontal bar chart of the normalized enrichment score (NES) for the top
#'metabolite sets from CalculateGseaScore (analSet$gsea.mat), ordered by significance and
#'coloured by direction: positive NES (enriched among the up-ranked compounds) vs negative
#'(down-ranked). The GSEA counterpart to PlotORA's enrichment-ratio bar chart.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. For "png" images, the default dpi is 72.
#'@param width Input the width; NA or 0 = the default 9 in.
#'@param topN Integer, the maximum number of top sets (by p-value) to display. Default is 25.
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotCmpdRankGsea <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, topN=25){

  mSetObj <- .get.mSet(mSetObj);
  # Same command-history convention as PlotORA (the AI dashboard's "Refine" resolves the
  # figure back to this recorded call; it must contain the QUOTED imgName).
  mSetObj$cmdSet <- c(mSetObj$cmdSet, paste0('PlotCmpdRankGsea(mSet, "', imgName, '", "', format, '", ', dpi, ')'));

  res <- mSetObj$analSet$gsea.mat;
  if(is.null(res) || nrow(res) == 0){
    AddErrMsg("No rank-based enrichment result to plot - run CalculateGseaScore first!");
    return(0);
  }
  # gsea.mat is already p-sorted; keep the top N, then order the bars by NES.
  if(nrow(res) > topN){
    res <- res[1:topN, , drop=FALSE];
  }
  nes <- as.numeric(res[, "NES"]);
  names(nes) <- GetShortNames(rownames(res));
  ord <- order(nes);
  nes <- nes[ord];
  fdr <- as.numeric(res[ord, "FDR"]);
  # Warm for positive, cool for negative; significant (FDR < 0.1) sets saturated, the rest pale.
  cols <- ifelse(nes >= 0, ifelse(fdr < 0.1, "#d7301f", "#fcae91"),
                           ifelse(fdr < 0.1, "#2171b5", "#9ecae1"));

  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width) || width == 0){
    w <- 9;
  }else{
    w <- width;
  }
  h <- w;
  mSetObj$imgSet$gsea_nes <- imgName;
  mSetObj$imgSet$current.img <- imgName;

  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  # Extra bottom margin: the legend sits BELOW the x-axis, outside the plot, because bars
  # of similar NES leave no empty corner inside it.
  op <- par(mar=c(9,20,4,2), xpd=TRUE);
  title <- "Rank-Based Enrichment Overview";
  if(nrow(res) <= topN){
    title <- paste0(title, " (top ", nrow(res), ")");
  }
  barplot(nes, horiz=TRUE, col=cols, border=NA, xlab="Normalized enrichment score (NES)",
          las=1, cex.names=0.75, space=0.5, main=title);
  par(xpd=FALSE); abline(v=0, col="grey40"); par(xpd=TRUE);
  legend("bottom", inset=c(0, -0.25), ncol=2, bty="n", cex=0.75,
         fill=c("#d7301f", "#fcae91", "#2171b5", "#9ecae1"),
         legend=c("Up-ranked, FDR < 0.1", "Up-ranked", "Down-ranked, FDR < 0.1", "Down-ranked"));
  par(op);
  dev.off();

  return(.set.mSet(mSetObj));
}

#'Plot QEA overview
#'@description Plot QEA overview
#'@usage PlotQEA.Overview(mSetObj=NA, imgName, imgOpt, format="png", dpi=default.dpi, width=NA)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param imgName Input a name for the plot
#'@param imgOpt "net" 
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param topN Integer, the maximum number of top pathways to display in the bar plot. Default is 25.
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotQEA.Overview <-function(mSetObj=NA, imgName, imgOpt, format="png", dpi=default.dpi, width=NA, topN=25){
  
  mSetObj <- .get.mSet(mSetObj);
  
  # FIX: Need to load the QEA matrix (was missing in snippet)
  res.mat.all <- mSetObj$analSet$qea.mat; 
  
  # --- 1. PREPARE DATA FOR NETWORK (Use ALL data, Keep Original IDs) ---
  folds.all <- res.mat.all[,3]/res.mat.all[,4];
  pvals.all <- res.mat.all[, "Raw p"];
  
  # --- 2. PREPARE DATA FOR BARPLOT (Use TopN, Rename to Short Names) ---
  res.mat.plot <- res.mat.all;
  if(nrow(res.mat.plot) > topN){
    res.mat.plot <- res.mat.plot[1:topN, ];
  }
  
  folds.plot <- res.mat.plot[,3]/res.mat.plot[,4];
  # Rename for barplot
  names(folds.plot) <- GetShortNames(rownames(res.mat.plot));
  pvals.plot <- res.mat.plot[, "Raw p"];
  
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(is.na(width)){
    w <- 9;
  }else if(width == 0){
    w <- 9;
  }else{
    w <- width;
  }
  h <- w;
  
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  
  # Use TopN data for Barplot
  PlotMSEA.Overview(folds.plot, pvals.plot);
  dev.off();
  
  if(.on.public.web){
    # Use ALL data for Network
    mSetObj$analSet$enrich.net <- PlotEnrichNet.Overview(folds.all, pvals.all);
  }
  
  mSetObj$imgSet$qea <-imgName;
  mSetObj$imgSet$current.img <- imgName;
  return(.set.mSet(mSetObj));
}

#'Plot MSEA overview
#'@description Barplot height is enrichment fold change
#'color is based on p values, used in higher functions
#'@usage PlotMSEA.Overview(folds, pvals)
#'@param folds Input the fold-change values
#'@param pvals Input the p-values
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotMSEA.Overview <- function(folds, pvals, xlab="Enrichment Ratio"){
  
  # due to space limitation, plot top 50 if more than 50 were given
  title <- "Enrichment Overview";
  ht.col <- GetMyHeatCols(length(folds));
  
  if(length(folds) <= 25){
     title <- paste0(title, " (top ", length(folds), ")");
  }
  
  op <- par(mar=c(5,20,4,6), oma=c(0,0,0,4));
  
  # FIX: Changed space=c(0.5, 0.5) to space=0.5 to fix warning 
  # "longer object length is not a multiple of shorter object length"
  barplot(rev(folds), horiz=T, col=rev(ht.col),
          xlab=xlab, las=1, cex.name=0.75, space=0.5,
          main= title);
  
  minP <- min(pvals);
  maxP <- max(pvals);
  medP <- (minP+maxP)/2;
  
  DrawColorKey(rev(ht.col), zlim=c(minP, maxP), at=c(minP, medP, maxP),
               labels=format(c(maxP, medP, minP), scientific=T, digit=1), title="P value", shrink=0.4);
  par(op);
}

#'Plot MSEA Dot Plot
#'@description Dot plot of enrichment analysis results.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param enrichType Input whether the enrichment analysis was over-respresentation
#'analysis (ora) or quantitative enrichment analysis (qea).
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

PlotEnrichDotPlot <- function(mSetObj=NA, enrichType = "ora", imgName, format="png", dpi=default.dpi, width=NA, maxNameLen = 40, topN=25){

  mSetObj <- .get.mSet(mSetObj)
  if(.on.public.web){ load_ggplot() }

  # Record this call so the dashboard's per-figure "Refine" can resolve the
  # figure (gallery key = imgName base) back to its producing command. Append to
  # the LOCAL mSetObj$cmdSet (committed by the final .set.mSet), not via
  # RecordRCommand()'s return value (which is 1 on the public web).
  mSetObj$cmdSet <- c(mSetObj$cmdSet, paste0('PlotEnrichDotPlot(mSet, "', enrichType, '", "', imgName, '", "', format, '", ', dpi, ')'))
  
  # local helper: truncate and disambiguate duplicates created by truncation
  .trunc_unique <- function(x, maxlen){
    lab <- ifelse(nchar(x) > maxlen, paste0(substr(x, 1, maxlen - 3), "..."), x)
    # add (2), (3), ... for duplicated truncated labels to keep them unique & ordered
    idx <- ave(seq_along(lab), lab, FUN = function(i) if(length(i) > 1) seq_along(i) else rep(0L, length(i)))
    lab[idx > 1] <- paste0(lab[idx > 1], " (", idx[idx > 1], ")")
    lab
  }

  # A pathway analysis keys its result by the KEGG pathway ID (the row names of ora.mat and qea.mat, which the pathway
  # viewer and its links look up); the figure names each pathway as the saved result table does (names(current.kegglib$path.ids)).
  # An enrichment analysis keys its sets by name, and is left as it is.
  .path_names <- function(x){
    if(!exists("current.kegglib") || is.null(current.kegglib$path.ids)) return(x);
    hit <- match(x, current.kegglib$path.ids);
    x[!is.na(hit)] <- names(current.kegglib$path.ids)[hit[!is.na(hit)]];
    x
  }
  
  if(enrichType == "ora"){
    results <- mSetObj$analSet$ora.mat
    my.cols <- GetMyHeatCols(nrow(results))
    if(nrow(results) > topN){
      results <- results[1:topN,]
      my.cols <- my.cols[1:topN]
    }
    orig_names <- .path_names(rownames(results))
    disp_names <- .trunc_unique(orig_names, maxNameLen)
    df <- data.frame(
      Name  = factor(disp_names, levels = rev(disp_names)),
      rawp  = results[,4],
      logp  = -log10(results[,4]),
      folds = results[,3]/results[,2],
      stringsAsFactors = FALSE
    )
    # A GSEA result: each set at its normalized enrichment score, sized by its compounds in the list
    nes <- .ora.nes(mSetObj);
    if(!is.null(nes)){
      df$nes <- as.numeric(nes[rownames(results)]);
      df$folds <- results[,3];
      gsea <- TRUE;
    }
    
  } else if(enrichType == "qea"){
    results <- mSetObj$analSet$qea.mat
    my.cols <- GetMyHeatCols(nrow(results))
    if(nrow(results) > topN){
      results <- results[1:topN,]
      my.cols <- my.cols[1:topN]
    }
    orig_names <- .path_names(rownames(results))
    disp_names <- .trunc_unique(orig_names, maxNameLen)
    df <- data.frame(
      Name  = factor(disp_names, levels = rev(disp_names)),
      rawp  = results[,5],
      logp  = -log10(results[,5]),
      folds = results[,3]/results[,4],
      stringsAsFactors = FALSE
    )
  }
  
  img.base <- imgName;
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep = "")
  
  # The plot data is what DrawEnrichDotPlot reads: each set's name, p-value and enrichment ratio, and the two ends of the colour scale.
  pd <- list(df = df, col.lo = my.cols[1], col.hi = my.cols[length(my.cols)], gsea = exists("gsea", inherits = FALSE));
  DrawEnrichDotPlot(pd, img.base, format, dpi, width);
  .ov_plot_data(imgName, pd, "DrawEnrichDotPlot", list(imgName = img.base, format = format, dpi = dpi, width = width));
  
  if(enrichType == "ora"){
    mSetObj$imgSet$ora_dot <- imgName
  } else if(enrichType == "qea"){
    mSetObj$imgSet$qea_dot <- imgName
  }
  mSetObj$imgSet$current.img <- imgName
  return(.set.mSet(mSetObj))
}

# A GSEA result's dot plot: each set at its normalized enrichment score (positive: gathered at the top of the ranked list, negative: at its
# bottom), sized by its compounds in the list, coloured by p-value; grey when it does not pass FDR 0.05.
.draw.gsea.dot <- function(pd, imgName, dpi, w, h){
  df <- pd$df; my.cols <- c(pd$col.lo, pd$col.hi);
  df$Name <- factor(as.character(df$Name), levels = as.character(df$Name)[order(df$nes)]);
  fdr <- if(is.null(df$fdr)) rep(NA_real_, nrow(df)) else suppressWarnings(as.numeric(df$fdr));
  known <- any(is.finite(fdr));
  df$pass <- if(known) is.finite(fdr) & fdr <= 0.05 else TRUE;
  n.pass <- sum(df$pass);
  subt <- if(!known) "Raw p-values (not adjusted for testing many sets)"
          else if(n.pass == 0) "None of these sets passes FDR 0.05 (grey: not significant after correction)"
          else if(n.pass == nrow(df)) "All of these sets pass FDR 0.05"
          else paste0(n.pass, " of these ", nrow(df), " sets ", if(n.pass == 1) "passes" else "pass", " FDR 0.05; grey: not significant after correction");
  sig <- df[df$pass, , drop = FALSE]; ns <- df[!df$pass, , drop = FALSE];
  p <- ggplot(df, aes(x = nes, y = Name)) +
    geom_vline(xintercept = 0, colour = "grey45") +
    (if(nrow(sig) > 0) geom_point(data = sig, aes(size = folds, color = rawp))) +
    (if(nrow(ns) > 0) geom_point(data = ns, aes(size = folds), color = "grey70")) +
    scale_size_continuous(range = c(2, 8)) +
    scale_y_discrete(limits = levels(df$Name)) +
    scale_colour_gradient(limits = c(0, max(df$rawp, na.rm = TRUE)), low = my.cols[1], high = my.cols[length(my.cols)]) +
    theme_bw(base_size = 14) +
    ylab(NULL) + xlab("Normalized enrichment score (NES)") +
    ggtitle("Rank-Based Enrichment of Metabolite Sets (Top 25)", subtitle = subt) +
    theme(legend.text = element_text(size = 13), legend.title = element_text(size = 14),
          axis.text.y = element_text(colour = ifelse(df$pass[match(levels(df$Name), as.character(df$Name))], "black", "grey55")));
  p$labels$colour <- "P-value";
  p$labels$size   <- "Compounds in the list";
  ggsave(p, filename = imgName, dpi = dpi, width = w, height = h);
  return(invisible(NULL));
}

# Draws the enrichment dot plot from its plot data alone (pd: df (Name, rawp, logp, folds), col.lo, col.hi).
DrawEnrichDotPlot <- function(pd, imgName, format="png", dpi=default.dpi, width=NA){
  library(ggplot2)
  df <- pd$df; my.cols <- c(pd$col.lo, pd$col.hi);
  maxp <- max(df$rawp, na.rm = TRUE)
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep = "")
  
  if(is.na(width)){
    w <- 10; h <- 9
  } else if(width == 0){
    h <- w <- 7
  } else {
    h <- w <- width
  }
  if(isTRUE(pd$gsea)) return(.draw.gsea.dot(pd, imgName, dpi, w, h));
  
  p <- ggplot(df, aes(x = logp, y = Name)) +
    geom_point(aes(size = folds, color = rawp)) +
    scale_size_continuous(range = c(2, 8)) +
    theme_bw(base_size = 14) +
    scale_colour_gradient(limits = c(0, maxp), low = my.cols[1], high = my.cols[length(my.cols)]) +
    ylab(NULL) + xlab("-log10 (p-value)") +
    ggtitle("Overview of Enriched Metabolite Sets (Top 25)") +
    theme(legend.text = element_text(size = 13),
          legend.title = element_text(size = 14))
  
  p$labels$colour <- "P-value"
  p$labels$size   <- "Enrichment Ratio"
  
  ggsave(p, filename = imgName, dpi = dpi, width = w, height = h)
  return(invisible(NULL))
}

#'Plot the compound x metabolite-set membership heatmap.
#'@description Static PNG companion to the Plotly viewer on OraView. Rows are
#'the input compounds that hit at least one of the top-N enriched sets;
#'columns are the sets ranked by p-value. Cells are binary (compound in set
#'or not). Saved as Cairo PNG so the Dashboard gallery + Sweave report + slide
#'builder pick it up alongside the existing ora bar chart / ora_dot.
#'@param mSetObj Input mSetObj
#'@param imgName Filename root (gets dpi + format suffix appended)
#'@param format png / pdf
#'@param dpi default.dpi
#'@param width optional inches
#'@param topN Cap on the number of sets shown; default 100 matches the viewer
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
PlotORAMembership <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, topN=100){

  mSetObj <- .get.mSet(mSetObj);
  if(is.null(mSetObj$analSet$ora.mat) || nrow(mSetObj$analSet$ora.mat) == 0){
    return(.set.mSet(mSetObj));
  }

  ora.mat  <- mSetObj$analSet$ora.mat;
  ord.sets <- rownames(ora.mat);
  if(length(ord.sets) > topN) ord.sets <- ord.sets[1:topN];
  ora.hits <- mSetObj$analSet$ora.hits[ord.sets];

  # Full HMDB-mapped query (same derivation as ExportOraMembershipJson).
  if(isTRUE(mSetObj$analSet$type == "msetssp")){
    input.ids <- mSetObj$dataSet$ssp.cmpd;
  }else{
    nm.map <- GetFinalNameMap(mSetObj);
    valid  <- !(is.na(nm.map$hmdb) | duplicated(nm.map$hmdb));
    input.ids <- nm.map$hmdb[valid];
  }
  input.ids <- as.character(input.ids);
  input.ids <- input.ids[!is.na(input.ids) & nzchar(input.ids)];

  # Rows = compounds with at least one hit across displayed sets (preserves
  # user-input order). Falls back to the unique union of hits if the input
  # list is empty (defensive — should never trigger when ora.mat has rows).
  hit.ids <- unique(unlist(ora.hits, use.names=FALSE));
  rows <- intersect(input.ids, hit.ids);
  if(length(rows) == 0) rows <- hit.ids;
  if(length(rows) == 0){
    return(.set.mSet(mSetObj));
  }

  # Binary membership matrix (rows = compounds, cols = sets).
  mat <- matrix(0, nrow=length(rows), ncol=length(ord.sets),
                dimnames=list(rows, ord.sets));
  for(j in seq_along(ord.sets)){
    hits.j <- ora.hits[[ord.sets[j]]];
    if(length(hits.j) > 0){
      mat[rownames(mat) %in% hits.j, j] <- 1;
    }
  }

  # Truncate long set names for axis legibility; keep enough to identify
  # the pathway. Mirrors the Plotly viewer's LABEL_LEN baseline.
  col.lbl <- substr(colnames(mat), 1, 60);

  # Record this call (with the ORIGINAL imgName, before the dpi/ext suffix is
  # appended below) so the dashboard's per-figure "Refine" can resolve the
  # figure (gallery key = imgName base) back to its producing command. Placed
  # after the early-return guards so we only record when a PNG is written.
  # Append to the LOCAL mSetObj$cmdSet (committed by the final .set.mSet), not
  # via RecordRCommand()'s return value (which is 1 on the public web).
  mSetObj$cmdSet <- c(mSetObj$cmdSet, paste0('PlotORAMembership(mSet, "', imgName, '", "', format, '", ', dpi, ')'));

  img.base <- imgName;
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep="");

  mSetObj$imgSet$mset_membership <- imgName;
  mSetObj$imgSet$current.img     <- imgName;

  # The plot data is what DrawORAMembership reads: the binary compound x set membership matrix and the set labels.
  pd <- list(mat = mat, col.lbl = col.lbl);
  DrawORAMembership(pd, img.base, format, dpi, width);
  .ov_plot_data(imgName, pd, "DrawORAMembership", list(imgName = img.base, format = format, dpi = dpi, width = width));

  return(.set.mSet(mSetObj));
}

# Draws the compound x metabolite-set membership heatmap from its plot data alone (pd: mat, col.lbl).
DrawORAMembership <- function(pd, imgName, format="png", dpi=default.dpi, width=NA){
  mat <- pd$mat; col.lbl <- pd$col.lbl;
  imgName <- paste(imgName, "dpi", dpi, ".", format, sep="");

  # Page sizing — width grows with columns, height with rows. Match the
  # general "wider when many columns" feel of the bar / dot plots.
  w <- if(!is.na(width) && width > 0) width else max(10, min(20, ncol(mat) * 0.13 + 4));
  h <- max(6, min(20, nrow(mat) * 0.18 + 3.5));

  Cairo::Cairo(file=imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  par(mar = c(14, 14, 3, 1));

  # image() expects z indexed by (x, y) so we transpose. Reverse y range so
  # the first input compound renders at the top of the plot.
  z <- t(mat);
  image(x = seq_len(ncol(mat)),
        y = seq_len(nrow(mat)),
        z = z,
        col = c("#f3f4f6", "#2980b9"),
        breaks = c(-0.5, 0.5, 1.5),
        axes = FALSE, xlab = "", ylab = "",
        ylim = c(nrow(mat) + 0.5, 0.5));

  axis(1, at = seq_len(ncol(mat)), labels = col.lbl, las = 2,
       cex.axis = if(ncol(mat) > 60) 0.55 else 0.7);
  axis(2, at = seq_len(nrow(mat)), labels = rownames(mat), las = 1,
       cex.axis = if(nrow(mat) > 60) 0.55 else 0.7);
  title(main = "Compound x Metabolite Set Membership", line = 1.2,
        cex.main = 1.1);

  dev.off();

  return(invisible(NULL));
}


# Utility function
concplot <- function(mn, lower, upper, labels=NULL,
                     xlab = "Odds ratio", ylab = "Study Reference",
                     xlim = NULL, line.col = "blue", text.col="forestgreen",
                     xaxt="s", ... ) {
  
  n <- length( mn );
  nxlim <- xlim;
  nxlim[1] <- nxlim[1] - 0.25 * (nxlim[2] - nxlim[1] );
  par(xaxt = "n",yaxt = "n")
  plot(nxlim,c(1,-n-2),
       type = "n", bty = "n", xaxt = "n", yaxt = "n",
       xlab=xlab, ylab=ylab,... );
  
  text(rep(nxlim[1], n ), -( 1:n ), labels,..., col=rep(text.col,length.out=n),adj=0);
  par( xaxt = "s")
  ats<-pretty(xlim, 6);
  axis(1, at=ats)
  
  for ( i in 1:n ){
    if ( is.na( lower[i]+upper[i] ) )
      next
    arrows(lower[i], -i, upper[i], -i, lwd = 1, code=3, col=line.col, angle=90, length=0.04);
    points(mn[i], -i, pch=15, col='magenta');
  }
}

# A vertical colour key in the right margin of the current plot: `cols` from bottom to top over `zlim`, labelled at `at`, with a
# title above. Base graphics only; the plot's own par() is restored on return.
DrawColorKey <- function(cols, zlim, at, labels, title, shrink = 0.4) {
  old <- par(no.readonly = TRUE)
  on.exit(par(old))
  cw <- par("cin")[1] / par("din")[1]   # one character's width as a fraction of the figure
  right <- 1 - 5.1 * cw
  mid <- mean(old$plt[3:4])
  h <- diff(old$plt[3:4]) * shrink
  par(new = TRUE, plt = c(right - 1.2 * cw, right, mid - h / 2, mid + h / 2))
  z <- seq(zlim[1], zlim[2], length.out = length(cols))
  image(1, z, matrix(z, nrow = 1), col = cols, axes = FALSE, xlab = "", ylab = "")
  axis(4, at = at, labels = labels, las = 2, tick = FALSE, mgp = c(3, 1, 0))
  box()
  mtext(title, side = 3, line = 1)
}

#' PlotEnrichNet.Overview
#' @description Used in higher functions, the color is based on p values
#' @param folds Input fold-change for bar plot
#' @param pvals Input p-values for bar plot
#' @param layoutOpt Input the layout option, default is set to layout.fruchterman.reingold
#' @author Jeff Xia \email{jeff.xia@mcgill.ca}
#' McGill University, Canada
#' License: MIT
#' @export
#' @import igraph

PlotEnrichNet.Overview <- function(folds, pvals, layoutOpt=layout_with_fr){
  
  # due to space limitation, plot top 50 if more than 50 were given
  title <- "Enrichment Network Overview";
  if(length(folds) > 50){
    folds <- folds[1:50];
    pvals <- pvals[1:50];
    title <- "Enrichment Overview (top 50)";
  }
  
  if(.on.public.web){
    load_igraph()
    #load_reshape()
  }

  pvalue <- pvals;
  id <- names(pvalue);

    if(!exists("current.msetlib")){
        current.msetlib <<- ov_qs_read("current.msetlib.qs");

   }
  geneSets <- current.msetlib$member;
  n <- length(pvalue);
  w <- matrix(NA, nrow=n, ncol=n);
  colnames(w) <- rownames(w) <- id;
  
  for (i in 1:n) {
    for (j in i:n) {
      w[i,j] = overlap_ratio(geneSets[id[i]], geneSets[id[j]])
    }
  }
  
  wd <- melt(w);
  wd <- wd[wd[,1] != wd[,2],];
  wd <- wd[!is.na(wd[,3]),];
  # a single set has no pair to build the graph from: name its one vertex explicitly
  g <- graph_from_data_frame(wd[,-3], directed=F,
                             vertices=if(n < 2) data.frame(name=id, stringsAsFactors=FALSE) else NULL);
  E(g)$width <- sqrt(wd[,3]*20);
  g <- enrich_net_keep_edges(g, geneSets);   # >= 2 shared and Jaccard >= 0.25 (utils_enrichnet.R)
  #idx <- unlist(sapply(V(g)$name, function(x) which(x == id)));
  #cols <- color_scale("red", "#E5C494");
  #V(g)$color <- cols[sapply(pvalue, getIdx, min(pvalue), max(pvalue))];
  V(g)$color <- heat.colors(length(pvalue));

  cnt <- folds;
  names(cnt) <- id;
  #cnt2 <- (cnt[V(g)$name])^2; #make sure this is positve 
  #V(g)$size <- cnt2/sum(cnt2) * 100 #log(cnt2, base=10) * 10;
  #V(g)$size <- log(cnt2, base=10) * 10 + 1;
  V(g)$size <- cnt + 3;

  pos.xy <- layout_with_fr(g,niter=500);
  
  # now create the json object
  nodes <- vector(mode="list");
  node.nms <- V(g)$name;
  node.sizes <- V(g)$size;
  node.cols <- V(g)$color;
  for(i in 1:length(node.sizes)){
    nodes[[i]] <- list(
      id = node.nms[i],
      label=node.nms[i], 
      size=node.sizes[i], 
      color=node.cols[i],
      x = pos.xy[i,1],
      y = pos.xy[i,2]
    );
  }
  
  edge.mat <- as_edgelist(g);
  edge.mat <- cbind(id=1:nrow(edge.mat), source=edge.mat[,1], target=edge.mat[,2]);
  # covert to json
  netData <- list(nodes=nodes, edges=edge.mat);
  sink("msea_network.json");
  cat(RJSONIO::toJSON(netData));
  sink();
  
  return(g);  
}

PrepareSifDownloads <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  saveNetworkInSIF(mSetObj$analSet$enrich.net, "metaboanalyst_enrich");
}

##' @importFrom grDevices colorRampPalette
color_scale <- function(c1="grey", c2="red") {
  pal <- colorRampPalette(c(c1, c2))
  colors <- pal(100)
  return(colors)
}

##############################################
##############################################
########## Utilities for web-server ##########
##############################################
##############################################


GetCurrentImg<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return (mSetObj$imgSet$current.img);
}

getIdx <- function(v, MIN, MAX) {
  if ( MIN == MAX ) {
    return(100)
  }
  intervals <- seq(MIN, MAX, length.out=100)
  max(which(intervals <= v))
}

######### Utility Functions #############
GetShortNames<-function(nm.vec, max.len= 45){
  new.nms <- vector(mode="character", length=length(nm.vec));
  for(i in 1:length(nm.vec)){
    nm <- nm.vec[i];
    if(nchar(nm) <= max.len){
      new.nms[i] <- nm;
    }else{
      wrds <- strsplit(nm, "[[:space:]]+")[[1]];
      new.nm <- "";
      if(length(wrds)>1){
        for(m in 1:length(wrds)){
          wrd <- wrds[m];
          if(nchar(new.nm)+4+nchar(wrd) <= max.len){
            new.nm <- paste(new.nm, wrd);
          }else{
            new.nms[i] <- paste (new.nm, "...", sep="");
            break;
          }
        }
      }else{
        new.nms[i] <- paste (substr(nm, 0, 21), "...", sep="");
      }
    }
  }
  return(new.nms);
}

# return heat colors of given length
GetMyHeatCols <- function(len){
  if(len > 50){
    ht.col <- c(substr(heat.colors(50), 0, 7), rep("#FFFFFF", len-50));
  }else{
    # reduce to hex by remove the last character so HTML understand
    ht.col <- substr(heat.colors(len), 0, 7);
  }
}