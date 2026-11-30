#'Pattern hunter
#'@description Run template on all the high region effect genes
#'@param x Input data
#'@param template Input template
#'@param dist.name Input distance method 
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'
template.match <- function(x, template, dist.name) {
  k <- cor.test(x,template, method=dist.name);
  c(k$estimate, k$stat, k$p.value)
}

template.pmatch <- function(x, template, dist.name, cov.vars) {
  k <- pcor.test(x, template, cov.vars, method=dist.name);
  c(k$estimate, k$stat, k$p.value)
}

#'Match pattern for correlation analysis
#'@param mSetObj Input the name of the created mSetObj
#'@param dist.name Input the distance method, default is set to pearson
#'@param pattern Set the pattern, default is set to NULL
#'@export
#'
Match.Pattern <- function(mSetObj  = NA,
                           dist.name = "pearson",
                           pattern   = NULL){

  mSetObj <- .get.mSet(mSetObj)

  ## ------------------------------------------------------------------
  if (is.null(pattern))
    pattern <- paste(seq_along(levels(mSetObj$dataSet$cls)), collapse = "-")

  templ <- as.numeric(ClearStrings(strsplit(pattern, "-", fixed = TRUE)[[1]]))

  if (all(templ == templ[1])) {
    AddErrMsg("Cannot calculate correlation on constant values!");
    return(0);
  }

  ## rebuild template to match sample order ---------------------------
  cls         <- mSetObj$dataSet$cls
  all.lvls    <- levels(cls)
  if (length(templ) != length(all.lvls)) {
    AddErrMsg("Wrong template: must match the number of groups.");
    return(0);
  }

  new.template <- numeric(length(cls))
  for (i in seq_along(all.lvls))
    new.template[cls == all.lvls[i]] <- templ[i]

  ## ------------------------------------------------------------------
  X <- mSetObj$dataSet$norm          # samples × features

  is.partial <- grepl("^p-|^partial_", dist.name)

  if (is.partial) {                  # ===== partial correlation =====

    method <- sub("^(p-|partial_)", "", dist.name)
    method <- match.arg(method, c("pearson", "spearman"))

    feat.names <- colnames(X)
    cor.res    <- matrix(NA_real_, nrow = ncol(X), ncol = 3,
                         dimnames = list(feat.names,
                                         c("correlation","t-stat","p-value")))

    for (j in seq_along(feat.names)) {
      x        <- X[,  j]
      z        <- X[, -j, drop = FALSE]      # all other features
      complete <- complete.cases(x, new.template, z)
      if (sum(complete) < 5) next            # skip if too few samples

      ans <- try(ppcor::pcor.test(x[complete],
                                  new.template[complete],
                                  z[complete, ], method = method),
                 silent = TRUE)
      if (!inherits(ans, "try-error"))
        cor.res[j, ] <- c(ans$estimate, ans$statistic, ans$p.value)
    }

  } else {                         # ===== ordinary correlation ======
    tmp      <- apply(X, 2, template.match, new.template, dist.name)
    cor.res  <- t(tmp)
  }

  ## ------------------------------------------------------------------
  rownames(cor.res) <- colnames(X)
  cor.res           <- cor.res[!is.na(cor.res[, 3]), , drop = FALSE]
  cor.res           <- cbind(cor.res,
                             FDR = p.adjust(cor.res[, 3], "fdr"))
  colnames(cor.res) <- c("correlation", "t-stat", "p-value", "FDR")

  sig.mat <- signif(cor.res[order(cor.res[, 3]), ], 5)

  fileName <- "correlation_pattern.csv"
  fast.write.csv(sig.mat, file = fileName)

  mSetObj$analSet$corr$sig.nm   <- fileName
  mSetObj$analSet$corr$cor.mat  <- sig.mat
  mSetObj$analSet$corr$pattern  <- pattern

  .set.mSet(mSetObj)
}

#'Pattern hunter, correlation plot
#'@description Plot correlation
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.
#'@param searchType searchType, default is "feature"
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotCorr <- function(mSetObj=NA, imgName, searchType="feature", format="png", dpi=default.dpi, width=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  cor.res <- mSetObj$analSet$corr$cor.mat;
  pattern <- mSetObj$analSet$corr$pattern;
  if(searchType == "feature"){
    title <- paste(GetVariableLabel(mSetObj$dataSet$type), "correlated with the", pattern);
  }else{
    title <- paste("Metadata correlated with the", pattern);
  }

  if(nrow(cor.res) > 25){    
    # first get most signficant ones (p value)
    ord.inx<-order(cor.res[,3]);
    cor.res <- cor.res[ord.inx, ];
    cor.res <- cor.res[1:25, ];
    
    # then order by their direction (correlation)
    ord.inx<-order(cor.res[,1]);
    if(sum(cor.res[,1] > 0) == 0){ # all negative correlation
      ord.inx <- rev(ord.inx);
    }
    cor.res <- cor.res[ord.inx, ];
    if(searchType == "feature"){
        title <- paste("Top 25", tolower(GetVariableLabel(mSetObj$dataSet$type)), "correlated with the", pattern);
    }else{
        title <- paste("Top 25 metadata correlated with the", pattern);
    }
  }
  
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  mSetObj$imgSet$corr <- imgName;

  # The plot data is what DrawPatternCorr reads: the correlation table of the features (at most the 25 most significant) and the title.
  pd <- list(cor.res = cor.res, title = title);
  DrawPatternCorr(pd, img.base, format, dpi, width);
  .ov_plot_data(imgName, pd, "DrawPatternCorr", list(imgName = img.base, format = format, dpi = dpi, width = width));
  return(.set.mSet(mSetObj));
}

# Draws the correlation bar plot of the features correlated with a pattern from its plot data alone (pd: cor.res, title).
DrawPatternCorr <- function(pd, imgName, format="png", dpi=default.dpi, width=NA){
  cor.res <- pd$cor.res; title <- pd$title;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width)){
    w <- h <- 8;
  }else if(width == 0){
    w <- h <- 7.2;
  }else{
    w <- h <- width;
  }
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  par(mar=c(5,6,4,3))
  rownames(cor.res)<-substr(rownames(cor.res), 1, 18);
  cols <- ifelse(cor.res[,1] >0, "mistyrose","lightblue");
  
  dotchart(cor.res[,1], pch="", xlim=c(-1,1), xlab="Correlation coefficients", main=title);
  rownames(cor.res) <- NULL;
  barplot(cor.res[,1], space=c(0.5, rep(0, nrow(cor.res)-1)), xlim=c(-1,1), xaxt="n", col = cols, add=T,horiz=T);
  dev.off();
  return(invisible(NULL));
}

#'Pattern hunter, corr heatmap
#'@description Plot correlation heatmap
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'@param mSetObj Input name of the created mSet Object.
#'@param imgName Input the name of the image to create
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param target Input "row" to select features, or "col" to select samples. 
#'@param cor.method Indicate the correlation method, 'pearson', 'spearman', or 'kendall'.
#'@param colors Indicate the colors for the heatmap, "bwm" for default, "gbr" for red/green, "heat" for heat colors,
#'"topo" for topo colors, and "gray" for gray scale.
#'@param fix.col Logical, fix colors (TRUE) or not (FALSE).
#'@param no.clst Logical, indicate if the correlations should be clustered (TRUE) or not (FALSE).
#'@param corrCutoff set corrCutoff
#'@param fz Numeric, font size for labels in the heatmap.
#'@param unit Numeric, unit size controlling the height/width of each cell in the heatmap.
#'McGill University, Canada
#'License: MIT
#'@export
#'@import gplots
#'
PlotCorrHeatMap<-function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, target, cor.method,
                          colors, fix.col, no.clst, fz, unit, corrCutoff=0, maxFeat=0){

  mSetObj <- .get.mSet(mSetObj);
  main <- xlab <- ylab <- NULL;
  data <- mSetObj$dataSet$norm;
  corrCutoff <- as.numeric(corrCutoff)
  #print(c(fz,unit))
  if(target == 'row'){
    data <- t(data);
  }

  # Caller-specified feature cap (e.g. AI workflow: top 20%, max 250, when > 500 features)
  maxFeat <- as.integer(maxFeat)
  if (maxFeat > 0 && ncol(data) > maxFeat) {
    filter.val <- apply(data.matrix(data), 2, IQR, na.rm = TRUE)
    rk <- rank(-filter.val, ties.method = "first")
    data <- as.data.frame(data[, rk <= maxFeat, drop = FALSE])
  }

  if(.on.public.web){
    if(ncol(data) > 1000){
        filter.val <- apply(data.matrix(data), 2, IQR, na.rm=T);
        rk <- rank(-filter.val, ties.method = "first");
        data <- as.data.frame(data[,rk <=1000]);
        print("Data is reduced to 1000 vars ..");
    }
  }
  
  # compare p-values w. hmisc + cor.test
  # colnames(data) <- substr(colnames(data), 1, 18);
if (grepl("^p-", cor.method) || grepl("^partial_", cor.method)) {
  require(ppcor)
  
  method <- gsub("^(p-|partial_)", "", cor.method)
  method <- match.arg(method, c("pearson", "spearman", "kendall"))
  
  res <- pcor(data, method = method)
  corr.mat <- res$estimate
  rownames(corr.mat) <- colnames(data)
  colnames(corr.mat) <- colnames(data)
  
} else {
  corr.mat <- cor(data, method = cor.method)
}

  # NA gives error w. hclust
  corr.mat[abs(corr.mat) < corrCutoff] <- 0;
  
  # save data for lazy pval computing
  mSetObj$analSet$pwcor <- list();
  mSetObj$analSet$pwcor$data <- data;
  mSetObj$analSet$pwcor$cor.method <- cor.method;
  mSetObj$analSet$pwcor$no.clst <- no.clst;

  if(.on.public.web){
    load_gplots()
    load_rcolorbrewer()
  }
  
  # set up parameter for heatmap
    if(colors=="gbr"){
        colors <- grDevices::colorRampPalette(c("green", "black", "red"), space="rgb")(256);
    }else if(colors == "heat"){
        colors <- grDevices::heat.colors(256);
    }else if(colors == "topo"){
        colors <- grDevices::topo.colors(256);
    }else if(colors == "gray"){
        colors <- grDevices::colorRampPalette(c("grey90", "grey10"), space="rgb")(256);
    }else if(colors == "byr"){
        colors <- rev(grDevices::colorRampPalette(RColorBrewer::brewer.pal(10, "RdYlBu"))(256));
    }else if(colors == "viridis") {
        colors <- rev(viridis::viridis(10))
    }else if(colors == "plasma") {
        colors <- rev(viridis::plasma(10))
    }else if(colors == "npj"){
        colors <- c("#00A087FF","white","#E64B35FF")
    }else if(colors == "aaas"){
        colors <- c("#4DBBD5FF","white","#E64B35FF");
    }else if(colors == "d3"){
        colors <- c("#2CA02CFF","white","#FF7F0EFF");
    }else {
        colors <- c("#0571b0","#92c5de","white","#f4a582","#ca0020");
    }
  
  require(iheatmapr);
  plotjs <- paste0(imgName, ".json");
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  mSetObj$imgSet$corr.heatmap <- imgName;
   
  w <- max(min(1300,ncol(corr.mat)*unit+50),300);
  h <- max(min(1300,nrow(corr.mat)*unit+50),300);

  # create a copy to change digits and name trimming
  my.corr.mat <- round(corr.mat,5);
  nms <- rownames(my.corr.mat);
  rownames(my.corr.mat) <- colnames(my.corr.mat) <- substr(nms, 1, 18);

  if(fix.col){
    p <- iheatmap(my.corr.mat,  name = "Correlation<br>Coefficient", 
                  colors = colors,zmin=-1,zmid=0, zmax=1,
          colorbar_grid = setup_colorbar_grid(y_start = 0.85)) %>%
      add_row_labels(size = 0.2, side = "right",font = list(size = fz))%>%
      add_col_labels(size = 0.2, font = list(size = fz)) 
 
  }else{
    p <- iheatmap(my.corr.mat,  name = "Correlation<br>Coefficient" , 
         colors = colors,zmin=min(my.corr.mat),zmid=mean(min(my.corr.mat),max(my.corr.mat)), zmax=max(my.corr.mat),
       colorbar_grid = setup_colorbar_grid(y_start = 0.85) ) %>%
      add_row_labels(size = 0.2, side = "right",font = list(size = fz))%>%
      add_col_labels(size = 0.2,font = list(size = fz) ) 
  }
  
    if(!no.clst){ # when no clustering, tree_row is NA
        p <- p  %>% add_row_clustering() %>% 
           add_col_clustering()
          new.ord <- p@xaxes@listData[["x"]]@order;
          my.corr.mat <- my.corr.mat[new.ord, new.ord];
          corr.mat <- corr.mat[new.ord, new.ord]; # for saving
          mSetObj$analSet$pwcor$new.ord <- new.ord;
    }
  
    mSetObj$imgSet$heatmap_stats_corr_param <- list();
    mSetObj$imgSet$heatmap_stats_corr_param$width <- 1000;
    mSetObj$imgSet$heatmap_stats_corr_param$height <- h*1.5;

    saveRDS(p, "heatmap_stats_corr.rds")
      options(device = "pdf") 
    as_list <- to_plotly_list(p)

    if(ncol(corr.mat)<100){
        w=w+(100-ncol(corr.mat))*6
        h=h+(100-ncol(corr.mat))*6
    }
    
    as_list[["layout"]][["width"]] <- w
    as_list[["layout"]][["height"]] <- h
   
    as_json <- attr(as_list, "TOJSON_FUNC")(as_list)
    as_json <- paste0("{ \"x\":", as_json, ",\"evals\": [],\"jsHooks\": []}")
 
    #print(plotjs)
    write(as_json, plotjs)
    fast.write.csv(signif(corr.mat, 7), file="correlation_table.csv")

    # Write a report-only static PNG via pheatmap.
    # Uses rpt_ prefix so the dashboard gallery scan skips it — the gallery
    # already shows heatmap_correlation.png from the browser Plotly capture.
    # my.corr.mat is already in final order; cluster_rows/cols both FALSE.
    tryCatch({
        pm_dim    <- max(8, min(20, round(ncol(my.corr.mat) * 12 / 72, 2)))
        pm_colors <- colorRampPalette(colors)(100)
        pm_breaks <- if (isTRUE(fix.col)) seq(-1, 1, length.out = 101) else NULL
        rpt_img   <- "rpt_corr_heatmap.png"
        pheatmap::pheatmap(
            my.corr.mat,
            color        = pm_colors,
            breaks       = pm_breaks,
            cluster_rows = FALSE,
            cluster_cols = FALSE,
            fontsize     = fz,
            fontsize_row = fz,
            fontsize_col = fz,
            filename     = rpt_img,
            width        = pm_dim,
            height       = pm_dim
        )
        mSetObj$imgSet$corr.report.img <- rpt_img
    }, error = function(e) {
        warning("PlotCorrHeatMap: static PNG save failed: ", conditionMessage(e))
    })

    return(.set.mSet(mSetObj));
}

#'Create high resolution static HeatMap for download only
#'@description '@param #same as PlotCorrHeatMap
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'

PlotStaticCorrHeatMap<-function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, target, cor.method, colors, viewOpt, fix.col, no.clst, corrCutoff=0){

  mSetObj <- .get.mSet(mSetObj);
  main <- xlab <- ylab <- NULL;
  data <- mSetObj$dataSet$norm;
  corrCutoff <- as.numeric(corrCutoff)
  
  if(target == 'row'){
    data <- t(data);
  }
  
  if(.on.public.web){
    if(ncol(data) > 1000){
        filter.val <- apply(data.matrix(data), 2, IQR, na.rm=T);
        rk <- rank(-filter.val, ties.method = "first");
        data <- as.data.frame(data[,rk <=1000]);
        print("Data is reduced to 1000 vars ..");
    }
  }
  # compare p-values w. hmisc + cor.test
  colnames(data) <- substr(colnames(data), 1, 18);

   if(grepl("partial",cor.method)){
  library(ppcor);
  res <- pcor(data, method=cor.method);
  corr.mat <- res$estimate;
  rownames(corr.mat) <- colnames(data)
  colnames(corr.mat) <- colnames(data)
   }else{
   corr.mat <- cor(data, method=cor.method);
  }

  # NA gives error w. hclust
  corr.mat[abs(corr.mat) < corrCutoff] <- 0;
  
  # save data for lazy pval computing
  mSetObj$analSet$pwcor <- list();
  mSetObj$analSet$pwcor$data <- data;
  mSetObj$analSet$pwcor$cor.method <- cor.method;
  mSetObj$analSet$pwcor$no.clst <- no.clst;

  if(.on.public.web){
    load_gplots()
    load_rcolorbrewer()
  }
  
  img.base <- imgName;
  mSetObj$imgSet$corr.heatmap <- paste(imgName, "dpi", dpi, ".", format, sep="");

  # The plot data is what DrawStaticCorrHeatMap reads: the correlation matrix.
  pd <- list(corr.mat = corr.mat);
  new.ord <- DrawStaticCorrHeatMap(pd, img.base, format, dpi, width, colors, viewOpt, fix.col, no.clst);
  .ov_plot_data(mSetObj$imgSet$corr.heatmap, pd, "DrawStaticCorrHeatMap",
                list(imgName = img.base, format = format, dpi = dpi, width = width, colors = colors, viewOpt = viewOpt,
                     fix.col = fix.col, no.clst = no.clst));

  if(!no.clst){ # when no clustering, tree_row is NA
    mSetObj$analSet$pwcor$new.ord <- new.ord;
  }

  return(.set.mSet(mSetObj));
}

# Draws the static correlation heat map from its plot data alone (pd$corr.mat); returns the row order of the clustering
# (NULL when there is none).
DrawStaticCorrHeatMap<-function(pd, imgName, format="png", dpi=default.dpi, width=NA, colors, viewOpt, fix.col, no.clst){
  corr.mat <- pd$corr.mat;

  # set up parameter for heatmap
   if(colors=="gbr"){
    colors <- grDevices::colorRampPalette(c("green", "black", "red"), space="rgb")(256);
  }else if(colors == "heat"){
    colors <- grDevices::heat.colors(256);
  }else if(colors == "topo"){
    colors <- grDevices::topo.colors(256);
  }else if(colors == "gray"){
    colors <- grDevices::colorRampPalette(c("grey90", "grey10"), space="rgb")(256);
  }else if(colors == "byr"){
    colors <- rev(grDevices::colorRampPalette(RColorBrewer::brewer.pal(10, "RdYlBu"))(256));
  }else if(colors == "viridis") {
    colors <- rev(viridis::viridis(10))
  }else if(colors == "plasma") {
    colors <- rev(viridis::plasma(10))
  }else if(colors == "npj"){
    colors <- c("#00A087FF","white","#E64B35FF")
  }else if(colors == "aaas"){
    colors <- c("#4DBBD5FF","white","#E64B35FF");
  }else if(colors == "d3"){
    colors <- c("#2CA02CFF","white","#FF7F0EFF");
  }else {
    colors <- rev(colorRampPalette(RColorBrewer::brewer.pal(10, "RdBu"))(256));
  }
  
  
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(viewOpt == "overview"){
    if(is.na(width)){
      w <- 9;
    }else if(width == 0){
      w <- 7.2;
    }else{
      w <- 7.2;
    }
    h <- w;
  }else{
    if(ncol(corr.mat) > 50){
      myH <- ncol(corr.mat)*12 + 40;
    }else if(ncol(corr.mat) > 20){
      myH <- ncol(corr.mat)*12 + 60;
    }else{
      myH <- ncol(corr.mat)*12 + 120;
    }
    h <- round(myH/72,2);
    
    if(is.na(width)){
      w <- h;
    }else if(width == 0){
      w <- h <- 7.2;
      
    }else{
      w <- h <- 7.2;
    }
  }
  
  if(format=="pdf"){
    pdf(file = imgName, width=w, height=h, bg="white", onefile=FALSE);
  }else{
    Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  }
  
  if(no.clst){
    rowv=FALSE;
    colv=FALSE;
    dendro= "none";
  }else{
    rowv=TRUE;
    colv=TRUE;
    dendro= "both";
  }
   
  
  if(fix.col){
    breaks <- seq(from = -1, to = 1, length = 257);
    res <- pheatmap::pheatmap(corr.mat, 
                              fontsize=8, fontsize_row=8, 
                              cluster_rows = colv, 
                              cluster_cols = rowv,
                              color = colors,
                              breaks = breaks,  silent = TRUE
    );
   if(colv){
     res$tree_row$order <- rev(res$tree_row$order)
     colv <-  res$tree_row
   }else{
     corr.mat <- corr.mat[,ncol(corr.mat):1]
   }
  pheatmap::pheatmap(corr.mat, 
                              fontsize=8, fontsize_row=8, 
                              cluster_rows = colv, 
                              cluster_cols = rowv,
                              color = colors,
                              breaks = breaks
    );
  }else{
    res <- pheatmap::pheatmap(corr.mat, 
                              fontsize=8, fontsize_row=8, 
                              cluster_rows = colv, 
                              cluster_cols = rowv,
                              color = colors,  silent = TRUE
    );
  if(colv){
     res$tree_row$order <- rev(res$tree_row$order)
     colv <-  res$tree_row
   }else{
     corr.mat <- corr.mat[,ncol(corr.mat):1]
   }
  pheatmap::pheatmap(corr.mat, 
                              fontsize=8, fontsize_row=8, 
                              cluster_rows = colv, 
                              cluster_cols = rowv,
                              color = colors
    );
  }
  
  dev.off();
  # print("corretation static==============================");

  new.ord <- NULL;
  if(!no.clst){ # when no clustering, tree_row is NA
    new.ord <- res$tree_row$order;
  }
  return(new.ord);
}



# this is for p values for correlation heatmap (all pair-wise). 
# use Hmisc for fast but lazy computing 
ComputeCorrP <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  data <- mSetObj$analSet$pwcor$data;
  cor.method <- mSetObj$analSet$pwcor$cor.method;
  pval.mat <- Hmisc::rcorr(as.matrix(data), type=cor.method)$P;

  if(!mSetObj$analSet$pwcor$no.clst){
    new.ord <- mSetObj$analSet$pwcor$new.ord;
    pval.mat <- pval.mat[new.ord, new.ord];
  }

  fast.write.csv(signif(pval.mat,5), file="pval_corr_table.csv");
  return(1);
}

##############################################
##############################################
########## Utilities for web-server ##########
##############################################
##############################################

GetCorrSigFileName <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$analSet$corr$sig.nm;
}

GetCorSigMat <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  as.matrix(CleanNumber(mSetObj$analSet$corr$cor.mat));
}

GetCorSigRowNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  rownames(mSetObj$analSet$corr$cor.mat);
}

GetCorSigColNames <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  colnames(mSetObj$analSet$corr$cor.mat);
}

#'Sig table for Correlation Analysis
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetSigTable.Corr <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  GetSigTable(mSetObj$analSet$corr$cor.mat, "Pattern search using correlation analysis", mSetObj$dataSet$type);
}

GenerateTemplates <- function(mSetObj=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  level.len <- length(levels(mSetObj$dataSet$cls));
  
  # only specify 4: increasing, decreasing, mid high, mid low, constant
  incs <- 1:level.len;
  desc <- level.len:1;
  
  if(level.len > 2){
    # use ceiling, so that the peak will be right for even length
    mid.pos <- ceiling((level.len+1)/2);
    mid.high <- c(1:mid.pos, seq(mid.pos-1,by=-1,length.out=level.len-mid.pos));
    mid.low <- c(mid.pos:1, seq(2, length.out=level.len-mid.pos));
    
    res <- rbind(incs, desc, mid.high, mid.low); # add the constant one
  }else{
    res <- rbind(incs, desc);
  }
  # turn into string
  res <- apply(res, 1, paste, collapse="-");
  
  # add the legends
  res <- c(paste(levels(mSetObj$dataSet$cls), collapse="-"), res);
  return(res);
}

#'Pattern hunter
#'@description Calculate correlation of all other feature to a given feature name
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param dist.name Input the name of the distance measure
#'@param varName Input the variable name
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
FeatureCorrelation <- function(mSetObj = NA, dist.name, varName) {
  mSetObj <- .get.mSet(mSetObj)
  norm.mat <- mSetObj$dataSet$norm

  # Check valid feature
  if (!varName %in% colnames(norm.mat)) {
    AddErrMsg("Invalid feature name - not found! Feature might have been filtered out!")
    return(0)
  }

  target.vec <- norm.mat[, varName]

  if (grepl("^p-", dist.name) || grepl("^partial_", dist.name)) {
    require(ppcor)
    
    method <- gsub("^(p-|partial_)", "", dist.name)
    method <- match.arg(method, c("pearson", "spearman", "kendall"))
    
    features <- setdiff(colnames(norm.mat), varName)
    cor.mat <- matrix(NA, nrow = length(features), ncol = 4)
    rownames(cor.mat) <- features

    for (i in seq_along(features)) {
      test_feat <- norm.mat[, features[i]]
      cond_vars <- norm.mat[, setdiff(features, features[i]), drop = FALSE]

      # Ensure complete cases
      data.df <- data.frame(x = test_feat, y = target.vec, cond_vars)
      complete <- complete.cases(data.df)
      if (sum(complete) < 5) next

      res <- tryCatch({
        pcor.test(x = test_feat[complete], y = target.vec[complete],
                  z = cond_vars[complete, , drop = FALSE], method = method)
      }, error = function(e) NULL)

      if (!is.null(res)) {
        cor.mat[i, ] <- c(res$estimate, res$statistic, res$p.value, NA)
      }
    }

    cor.mat[, 4] <- p.adjust(cor.mat[, 3], method = "fdr")
    colnames(cor.mat) <- c("correlation", "t-stat", "p-value", "FDR")

  } else {
    # Regular correlation
    cbtempl.results <- apply(norm.mat, 2, template.match, target.vec, dist.name)
    cor.mat <- t(cbtempl.results)
    fdr.col <- p.adjust(cor.mat[, 3], "fdr")
    cor.mat <- cbind(cor.mat, fdr.col)
    colnames(cor.mat) <- c("correlation", "t-stat", "p-value", "FDR")
  }

  ord.inx <- order(cor.mat[, 3])
  sig.mat <- signif(cor.mat[ord.inx, ], 5)

  fileName <- "correlation_feature.csv"
  fast.write.csv(sig.mat, file = fileName)

  mSetObj$analSet$corr$sig.nm <- fileName
  mSetObj$analSet$corr$cor.mat <- sig.mat
  mSetObj$analSet$corr$pattern <- varName

  return(.set.mSet(mSetObj))
}

###########################################
############ Utility Functions ############
###########################################

# Set of functions to perform cor.test
PearsonCorrFunc <- function(var1, var2, data){
  result <- cor.test(data[,var1], data[,var2])
  data.frame(var1, var2, result[c("estimate", "p.value", "statistic")], stringsAsFactors = FALSE)
}

SpearmanCorrFunc <- function(var1, var2, data){
  result <- cor.test(data[,var1], data[,var2], method = "spearman", exact = FALSE)
  data.frame(var1, var2, result[c("estimate", "p.value", "statistic")], stringsAsFactors = FALSE)
}

KendallCorrFunc <- function(var1, var2, data){
  result <- cor.test(data[,var1], data[,var2], method = "kendall", exact = FALSE)
  data.frame(var1, var2, result[c("estimate", "p.value", "statistic")], stringsAsFactors = FALSE)
}

ComputeDSPC <- function(mSetObj=NA){
     return(PerformDSPC(mSetObj));
}

