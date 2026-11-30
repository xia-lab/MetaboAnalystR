#'Plot Dendrogram
#'@description Dendogram
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param smplDist Method to calculate sample distance
#'@param clstDist Method to calculate clustering distance 
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotHCTree <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, smplDist, clstDist){
  
  mSetObj <- .get.mSet(mSetObj);
  # set up data set
  hc.dat <- as.matrix(mSetObj$dataSet$norm);
  colnames(hc.dat) <- substr(colnames(hc.dat), 1, 18) # some names are too long
  # set up distance matrix
  if(smplDist == 'euclidean'){
    dist.mat <- dist(hc.dat, method = smplDist);
  }else{
    dist.mat <- dist(1-cor(t(hc.dat), method = smplDist));
  }
  
  # record the paramters
  mSetObj$analSet$tree <- list(dist.par=smplDist, clust.par=clstDist);
  # build the tree
  hc_tree <- hclust(dist.mat, method=clstDist);
  
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  mSetObj$imgSet$tree <- imgName;

  # The plot data is what DrawHCTree reads: the tree, the sample names, the groups and the session's group colours as they are now.
  pd <- list(hc_tree = hc_tree, smpl.nms = rownames(hc.dat), cls = mSetObj$dataSet$cls,
             cls.type = mSetObj$dataSet$cls.type, type.cls.lbl = mSetObj$dataSet$type.cls.lbl,
             clstDist = clstDist, col.vec = get0("colVec"));
  DrawHCTree(pd, img.base, format, dpi, width);
  .ov_plot_data(imgName, pd, "DrawHCTree", list(imgName = img.base, format = format, dpi = dpi, width = width));
  
  return(.set.mSet(mSetObj));
}

# Draws the sample dendrogram from its plot data alone (pd: hc_tree, smpl.nms, cls, cls.type, type.cls.lbl, clstDist, col.vec).
DrawHCTree <- function(pd, imgName, format="png", dpi=default.dpi, width=NA){
  hc_tree <- pd$hc_tree; cls <- pd$cls; clstDist <- pd$clstDist;
  
  # plot the tree
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width)){
    w <- 9;
    minH <- 630;
    myH <- length(pd$smpl.nms)*10 + 150;
    if(myH < minH){
      myH <- minH;
    }   
    h <- round(myH/72,2);
  }else if(width == 0){
    w <- h <- 7.2;
  }else{
    w <- h <- 7.2;
  }
  
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  par(cex=0.8, mar=c(4,2,2,8));
  if(pd$cls.type == "disc"){
    clusDendro <- as.dendrogram(hc_tree);

    col.def <- GetColorSchema(cls, FALSE, pd$col.vec);
    cols <- ExpandSchema(cls, col.def);

    names(cols) <- pd$smpl.nms;
    labelColors <- cols[hc_tree$order];
    colLab <- function(n){
      if(is.leaf(n)) {
        a <- attributes(n)
        labCol <- labelColors[a$label];
        attr(n, "nodePar") <- 
          if(is.list(a$nodePar)) c(a$nodePar, lab.col = labCol,pch=NA) else
            list(lab.col = labCol,pch=NA)
      }
      n
    }
    clusDendro <- dendrapply(clusDendro, colLab)
    plot(clusDendro,horiz=T,axes=T);
    par(cex=1);
    
    if(pd$type.cls.lbl=="integer"){
      legend.nm <- as.character(sort(as.factor(as.numeric(levels(cls))[cls])));
    }else{
      legend.nm <- as.character(cls);
    }
    
    legend("topleft", legend = unique(legend.nm), pch=15, col=unique(cols), bty = "n");
    
  }else{
    plot(as.dendrogram(hc_tree), hang=-1, main=paste("Cluster with", clstDist, "method"), xlab=NULL, sub=NULL, horiz=TRUE);
  }
  dev.off();
  
  return(invisible(NULL));
}

#'SOM analysis
#'@description SOM analysis
#'@param mSetObj Input name of the created mSet Object
#'@param x.dim Input X dimension for SOM analysis
#'@param y.dim Input Y dimension for SOM analysis
#'@param initMethod Input the method 
#'@param neigb Default is set to 'gaussian'
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
SOM.Anal <- function(mSetObj=NA, x.dim, y.dim, initMethod, neigb = 'gaussian'){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$analSet$som <- som::som(as.matrix(mSetObj$dataSet$norm), xdim=x.dim, ydim=y.dim, init=initMethod, neigh=neigb);
  return(.set.mSet(mSetObj));
}

#'SOM Plot
#'@description Plot SOM map for  less than 20 clusters
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param colpal Character, input "default" to use the default ggplot color scheme or "colblind" to use
#'the color-blind friendly palette.
#'@param facet logical
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@import ggplot2
#'@export
#'
PlotSOM <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, colpal = "default", facet=TRUE){
  
  mSetObj <- .get.mSet(mSetObj);
  
  if(.on.public.web){
    load_ggplot()
    load_data.table()
  } else {
    require(ggplot2);
    require(data.table);
  }
  
  xdim <- mSetObj$analSet$som$xdim;
  ydim <- mSetObj$analSet$som$ydim;
  
  total<-xdim*ydim;
  if(total>20) { return();}
  
  ylabel<-GetAbundanceLabel(mSetObj$dataSet$type);
  clust<-mSetObj$analSet$som$visual;
  
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  mSetObj$imgSet$som <- imgName;
  
  ### NEW PLOTS
  group <- paste(clust[,1], clust[,2], sep = "_")
  clust.num <- length(unique(group))
  
  df <- data.frame(Samples = as.factor(rownames(mSetObj$dataSet$norm)), Cluster = group, clust[,-3], mSetObj$dataSet$norm, check.names = F)
  long <- data.table::melt(setDT(df), id.vars = c("Samples", "Cluster", "x", "y"), variable.name = "Feature")
  long.dt <- setDT(long)[, ymax:= max(value), by=list(Feature, Cluster)]
  long.dt <- setDT(long.dt)[, ymin:= min(value), by=list(Feature, Cluster)]
  long.dt <- setDT(long.dt)[, median:= median(value), by=list(Feature, Cluster)]
  long.dt <- setDF(long.dt)
  
  # The plot data is what DrawSOM reads: the long table of every feature's value per sample and cluster
  # (with each cluster's min, max and median), the SOM's x dimension and the number of clusters.
  pd <- list(long.dt = long.dt, xdim = xdim, clust.num = clust.num);
  DrawSOM(pd, img.base, format, dpi, width, colpal, facet);
  .ov_plot_data(imgName, pd, "DrawSOM", list(imgName = img.base, format = format, dpi = dpi, width = width, colpal = colpal, facet = facet));
  
  return(.set.mSet(mSetObj));
}

# Draws the SOM cluster profiles from their plot data alone (pd: long.dt, xdim, clust.num).
DrawSOM <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, colpal = "default", facet=TRUE){
  library(ggplot2)
  long.dt <- pd$long.dt; xdim <- pd$xdim; clust.num <- pd$clust.num;
  
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(is.na(width)){
    w <- 9;
  }else if(width == 0){
    w <- 8;
  }else{
    w <- width;
  }
  h <- w*8/9;
  
  if(xdim > 5){
    w <- w + 7.5
  }else if(xdim > 3){
    w <- w + 5
  }else if(xdim > 1){
    w <- w + 3
  }
  
  p <- ggplot(long.dt, aes(x = Feature, y = median, group = Cluster, color = Cluster)) + 
    geom_ribbon(aes(ymin=ymin, ymax=ymax, fill=Cluster), linetype=0, alpha = 0.25) + 
    geom_line() + xlab("") + ylab("Concentration") + guides(x =  guide_axis(angle = 90)) +
    theme(
      # Remove panel border
      panel.border = element_blank(),  
      # Remove panel grid lines
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      # Remove panel background
      panel.background = element_blank(),
      # Add axis line
      axis.line = element_line(colour = "grey"))
  
  if(facet){
    p <- p + facet_grid(y ~ x)
  }
  
  if(colpal == "colblind"){
    if(clust.num <= 18){ # update color and respect default
      dist.cols <- cb_pal_18[1:clust.num];
    }else{
      dist.cols <- colorRampPalette(cb_pal_18)(clust.num);
    }
    p <- p + scale_fill_manual(values=dist.cols) + scale_color_manual(values=dist.cols)
  }
  
  if(xdim < 3){
    p <- p + theme(text = element_text(size=10))
  }else{
    p <- p + theme(text = element_text(size=8))
  }

    if(any(nchar(as.character(p[["data"]][["Feature"]]))>30)){

      lvls <- levels(p[["data"]][["Feature"]])
      new_lvls <- vapply(1:length(lvls), FUN = function(x){
        if(nchar(lvls[x])>30){
          paste0(substr(lvls[x], 1, 30),"_",x)
        } else {
          lvls[x]
        }
      }, FUN.VALUE = character(length = 1L))
      fts <- as.character(p[["data"]][["Feature"]])
      new_fts <- vapply(1:length(fts), FUN = function(x){
        if(nchar(fts[x])>30){
          idx <- which(lvls==fts[x])
          new_lvls[idx]
        } else {
          fts[x]
        }
      }, FUN.VALUE = character(length = 1L))
      p[["data"]][["Feature"]] <- factor(new_fts, levels = new_lvls)

    }
  
  ggsave(p, filename = imgName, dpi=dpi, width=w, height=h, limitsize = FALSE)
  
  return(invisible(NULL));
}

#'K-means analysis
#'@description Perform K-means analysis
#'@param mSetObj Input name of the created mSet Object
#'@param clust.num Numeric, input the number of clusters for K-means analysis
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
Kmeans.Anal <- function(mSetObj=NA, clust.num){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$analSet$kmeans <- kmeans(mSetObj$dataSet$norm, clust.num, nstart=100);
  return(.set.mSet(mSetObj));
}

#'Plot K-means analysis
#'@description Plot K-means analysis
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param colpal Character, input "default" to use the default ggplot color scheme or "colblind" to use
#'the color-blind friendly palette.
#'@param facet logical, TRUE to plot in multiple facets
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export

PlotKmeans <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, colpal="default", facet=FALSE){

  if(.on.public.web){
    load_ggplot()
    load_data.table()
  } else {
    require(ggplot2);
    require(data.table);
  }
  
  mSetObj <- .get.mSet(mSetObj);
  clust.num <- max(mSetObj$analSet$kmeans$cluster);
  if(clust.num>20) return();
  # calculate arrangement of panel
  ylabel<- GetAbundanceLabel(mSetObj$dataSet$type);
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  mSetObj$imgSet$kmeans <- imgName;
  
  df <- data.frame(Samples = as.factor(rownames(mSetObj$dataSet$norm)), Cluster = as.factor(mSetObj$analSet$kmeans$cluster), mSetObj$dataSet$norm, check.names = F)
  long <- data.table::melt(setDT(df), id.vars = c("Samples","Cluster"), variable.name = "Feature")
  long.dt <- setDT(long)[, ymax:= max(value), by=list(Feature, Cluster)]
  long.dt <- setDT(long.dt)[, ymin:= min(value), by=list(Feature, Cluster)]
  long.dt <- setDT(long.dt)[, median:= median(value), by=list(Feature, Cluster)]
  long.dt <- setDF(long.dt)
  
  # The plot data is what DrawKmeans reads: the long table of every feature's value per sample and cluster
  # (with each cluster's min, max and median) and the number of clusters.
  pd <- list(long.dt = long.dt, clust.num = clust.num);
  DrawKmeans(pd, img.base, format, dpi, width, colpal, facet);
  .ov_plot_data(imgName, pd, "DrawKmeans", list(imgName = img.base, format = format, dpi = dpi, width = width, colpal = colpal, facet = facet));
  
  return(.set.mSet(mSetObj));
}

# Draws the K-means cluster profiles from their plot data alone (pd: long.dt, clust.num).
DrawKmeans <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, colpal="default", facet=FALSE){
  library(ggplot2)
  long.dt <- pd$long.dt; clust.num <- pd$clust.num;
  
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  if(is.na(width)){
    w <- 9;
  }else if(width == 0){
    w <- 8;
  }else{
    w <- width;
  }
  h <- w*8/9;
  
  p <- ggplot(long.dt, aes(x = Feature, y = median, group = Cluster, color = Cluster)) + 
    geom_ribbon(aes(ymin=ymin, ymax=ymax, fill=Cluster), linetype=0, alpha = 0.25) + 
    geom_line() + xlab("") + ylab("Concentration") + guides(x =  guide_axis(angle = 90)) +
    theme(
      # Remove panel border
      panel.border = element_blank(),  
      # Remove panel grid lines
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      # Remove panel background
      panel.background = element_blank(),
      # Add axis line
      axis.line = element_line(colour = "grey")
    )
  
  if(facet){
    p <- p + facet_grid(Cluster ~ .)
  }
  
  if(colpal == "colblind"){
    if(clust.num <= 18){ # update color and respect default
      dist.cols <- cb_pal_18[1:clust.num];
    }else{
      dist.cols <- colorRampPalette(cb_pal_18)(clust.num);
    }
    p <- p + scale_fill_manual(values=dist.cols) + scale_color_manual(values=dist.cols)
  }

    if(any(nchar(as.character(p[["data"]][["Feature"]]))>30)){

      lvls <- levels(p[["data"]][["Feature"]])
      new_lvls <- vapply(1:length(lvls), FUN = function(x){
        if(nchar(lvls[x])>30){
          paste0(substr(lvls[x], 1, 30),"_",x)
        } else {
          lvls[x]
        }
      }, FUN.VALUE = character(length = 1L))
      fts <- as.character(p[["data"]][["Feature"]])
      new_fts <- vapply(1:length(fts), FUN = function(x){
        if(nchar(fts[x])>30){
          idx <- which(lvls==fts[x])
          new_lvls[idx]
        } else {
          fts[x]
        }
      }, FUN.VALUE = character(length = 1L))
      p[["data"]][["Feature"]] <- factor(new_fts, levels = new_lvls)

    }

  ggsave(p, filename = imgName, dpi=dpi, width=w, height=h, limitsize = FALSE)
  
  return(invisible(NULL));
}

#'Plot K-means summary PCA plot
#'@description Plot K-means summary PCA plot
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width. 
#'@param colpal palete of color
#'@param anal analysis type
#'@param labels labels to show, default is "T"
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@import ggplot2
#'@export

PlotClustPCA <- function(mSetObj, 
                         imgName, 
                         format="png", 
                         dpi=default.dpi, 
                         width=NA, 
                         colpal="default", 
                         anal="km", 
                         labels = "T"){
  
  if(.on.public.web){
    load_ggplot()
    load_data.table()
  }

  mSetObj <- .get.mSet(mSetObj);

  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(anal == "km"){
    clust.num <- max(mSetObj$analSet$kmeans$cluster);
    clusters <- as.factor(mSetObj$analSet$kmeans$cluster)
    mSetObj$imgSet$kmeans.pca <- imgName;
  }else{
    clust<-mSetObj$analSet$som$visual;
    clusters <- paste(clust[,1], clust[,2], sep = "_")
    clust.num <- length(unique(clusters))
    mSetObj$imgSet$som.pca <- imgName;
  }
  
  if(clust.num>20) return();
  
  data <- mSetObj$dataSet$norm
  
  # Set class labels
  if(mSetObj$dataSet$type.cls.lbl=="integer"){
    cls <- as.factor(as.numeric(levels(mSetObj$dataSet$cls))[mSetObj$dataSet$cls]);
  }else{
    cls <- mSetObj$dataSet$cls;
  }
  
  res.pca <- stats::prcomp(data, scale = FALSE, center = TRUE)
  
  sum.pca <- summary(res.pca);
  imp.pca <- sum.pca$importance;
  var.pca <- imp.pca[2,];
  
  df_out <- as.data.frame(res.pca$x)
  df_out$Cluster <- clusters
  df_out$Class <- cls
  
  text.lbls <- substr(names(res.pca$x[,1]), 1, 14)
  
  xlabel = paste("PC",1, "(", round(100*var.pca[1],1), "%)");
  ylabel = paste("PC",2, "(", round(100*var.pca[2],1), "%)");

  # The plot data is what DrawClustPCA reads: the PCA scores with each sample's cluster and class, the axis labels,
  # the sample labels and the number of clusters.
  pd <- list(df_out = df_out, xlabel = xlabel, ylabel = ylabel, text.lbls = text.lbls, clust.num = clust.num);
  DrawClustPCA(pd, img.base, format, dpi, width, colpal, labels);
  .ov_plot_data(imgName, pd, "DrawClustPCA", list(imgName = img.base, format = format, dpi = dpi, width = width, colpal = colpal, labels = labels));
  return(.set.mSet(mSetObj));
}

# Draws the cluster PCA plot from its plot data alone (pd: df_out, xlabel, ylabel, text.lbls, clust.num).
DrawClustPCA <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, colpal="default", labels = "T"){
  library(ggplot2)
  df_out <- pd$df_out; xlabel <- pd$xlabel; ylabel <- pd$ylabel; text.lbls <- pd$text.lbls; clust.num <- pd$clust.num;

  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  if(is.na(width)){
    w <- 9;
  }else if(width == 0){
    w <- 7;
  }else{
    w <- width;
  }
  h <- w*8/9;
  
  p <- ggplot(df_out, aes(x=PC1, y=PC2, color=Class))
  p <- p + geom_point(size = 5) + xlab(xlabel) + ylab(ylabel) + theme_bw() 
  p <- p + stat_ellipse(geom = "polygon", alpha = 0.15, aes(group = Cluster, fill = Cluster))
  
  if(colpal == "colblind"){
    if(clust.num <= 18){ # update color and respect default
      dist.cols <- cb_pal_18[1:clust.num];
    }else{
      dist.cols <- colorRampPalette(cb_pal_18)(clust.num);
    }
    p <- p + scale_fill_manual(values = dist.cols) + scale_color_manual(values = dist.cols)
  }

  if(labels == "T"){
    p <- p + geom_text(aes(label = text.lbls), vjust="inward", hjust="inward")
  }
  
  ggsave(p, filename = imgName, dpi=dpi, width=w, height=h, limitsize = FALSE)
  return(invisible(NULL));
}

#'Create Sub Heat Map Plot
#'@description Plot a sub heatmap based on results from t-tests/ANOVA, VIP or randomforest
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width.  
#'@param dataOpt Set data options
#'@param scaleOpt Set the image scale
#'@param smplDist Input the sample distance method
#'@param clstDist Input the clustering distance method
#'@param palette Input color palette choice
#'@param method.nm Input the method for sub-heat map
#'@param top.num Input the top number
#'@param viewOpt Set heatmap options, default is set to "detail"
#'@param rowV Default is set to T
#'@param colV Default is set to T
#'@param border Indicate whether or not to show cell-borders, default is set to T
#'@param grp.ave Logical, default is set to F
#'@param fzCol Numeric, font size for column labels.
#'@param fzRow Numeric, font size for row labels.
#'@param fzAnno Numeric, font size for annotation labels.
#'@param annoPer Numeric, proportion of the plot allocated for annotation.
#'@param unitCol Numeric, unit size for columns.
#'@param unitRow Numeric, unit size for rows.
#'@param show.legend Logical, whether to display the color legend. Default is TRUE.
#'@param show.annot.legend Logical, whether to display the annotation legend. Default is TRUE.
#'@param showColnm Logical, whether to show column names. Default is TRUE.
#'@param showRownm Logical, whether to show row names. Default is TRUE.
#'@param download Logical, if TRUE generate a static downloadable heatmap instead of the interactive version. Default is FALSE.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotSubHeatMap <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, width=NA, dataOpt, scaleOpt, 
                           smplDist, clstDist, palette,fzCol,fzRow,fzAnno,annoPer, unitCol,unitRow,  method.nm, top.num,  rowV=T, colV=T, border=T, grp.ave=F, show.legend=T, show.annot.legend=T, showColnm=T, showRownm=T,viewOpt,download=F){
  #print(download)
  mSetObj <- .get.mSet(mSetObj);
  var.nms = colnames(mSetObj$dataSet$norm);
  if(top.num < length(var.nms)){
    if(method.nm == 'tanova'){
      if(GetGroupNumber(mSetObj) == 2){
        if(is.null(mSetObj$analSet$tt)){
          Ttests.Anal(mSetObj);
          mSetObj <- .get.mSet(mSetObj);
        }
        var.nms <- names(sort(mSetObj$analSet$tt$p.value))[1:top.num];
      }else{
        if(is.null(mSetObj$analSet$aov)){
          ANOVA.Anal(mSetObj);
          mSetObj <- .get.mSet(mSetObj);
        }
        var.nms <- names(sort(mSetObj$analSet$aov$p.value))[1:top.num];
      }
    }else if(method.nm == 'vip'){
      if(is.null(mSetObj$analSet$plsr)){
        PLSR.Anal(mSetObj);
        #PLSDA.CV(mSetObj);
        mSetObj <- .get.mSet(mSetObj);
      }
      vip.vars <- mSetObj$analSet$plsr$vip.mat[,1];# use the first component
      var.nms <- names(rev(sort(vip.vars)))[1:top.num];
    }else if(method.nm == 'rf'){
      if(is.null(analSet$rf)){
        RF.Anal(mSetObj);
        mSetObj <- .get.mSet(mSetObj);
      }
      var.nms <- GetRFSigRowNames()[1:top.num];
    }else{ # mean or iqr
      norm.data <- mSetObj$dataSet$norm
      if (method.nm == "iqr") {
        filter.val <- apply(norm.data, 2, IQR, na.rm=TRUE)
      } else {
        filter.val <- apply(norm.data, 2, mean, na.rm=TRUE)
      }
      rk <- rank(-filter.val, ties.method = "first")
      n <- min(top.num, ncol(norm.data))
      var.nms <- colnames(norm.data)[rk <= n]
    }
  }
  var.inx <- match(var.nms, colnames(mSetObj$dataSet$norm));
  if(download==T){
    PlotStaticHeatMap(mSetObj, imgName, format, dpi, width, dataOpt, scaleOpt, smplDist, clstDist, palette, fzCol,fzRow,viewOpt, rowV, colV, var.inx, border, grp.ave, show.legend, show.annot.legend,showRownm);
  }else{
    PlotHeatMap(mSetObj, imgName, format, dpi, width, dataOpt, scaleOpt, smplDist, clstDist, palette, fzCol,fzRow,fzAnno,annoPer, unitCol,unitRow, rowV, colV, var.inx, border, grp.ave, show.legend, show.annot.legend, showColnm,showRownm);
  } 
}

#'Create Heat Map Plot
#'@description Plot a heatmap based on results from t-tests/ANOVA, VIP or randomforest
#'@param mSetObj Input name of the created mSet Object
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf".
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Input the width, there are 2 default widths, the first, width = NULL, is 10.5.
#'The second default is width = 0, where the width is 7.2. Otherwise users can input their own width. 
#'@param dataOpt Set data options
#'@param scaleOpt Set the image scale
#'@param smplDist Input the sample distance method
#'@param clstDist Input the clustering distance method
#'@param palette Input color palette choice
#'@param rowV Default is set to T
#'@param colV Default is set to T
#'@param var.inx Default is set to NA
#'@param border Indicate whether or not to show cell-borders, default is set to T
#'@param grp.ave Logical, default is set to F
#'@param fzCol Numeric, font size for column labels.
#'@param fzRow Numeric, font size for row labels.
#'@param fzAnno Numeric, font size for annotation labels.
#'@param annoPer Numeric, proportion of the plot allocated for annotation.
#'@param unitCol Numeric, unit size for columns.
#'@param unitRow Numeric, unit size for rows.
#'@param show.legend Logical, whether to display the color legend. Default is TRUE.
#'@param show.annot.legend Logical, whether to display the annotation legend. Default is TRUE.
#'@param showColnm Logical, whether to show column names. Default is TRUE.
#'@param showRownm Logical, whether to show row names. Default is TRUE.
#'@param maxFeature Integer, maximum number of features to display. Default is 2000.
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotHeatMap <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, 
                        width=NA, dataOpt, scaleOpt, smplDist, 
                        clstDist, palette,  fzCol,fzRow,fzAnno,annoPer, unitCol,unitRow, rowV=T, 
                        colV=T, var.inx=NULL, border=T, grp.ave=F, show.legend=T, show.annot.legend=T, showColnm=T, showRownm=T, maxFeature=2000){

  mSetObj <- .get.mSet(mSetObj);
  plotjs <- paste0(imgName, ".json");
  baseName <- imgName;
  imgName = paste(baseName, "dpi", dpi, ".", format, sep="");
  includeRowNames <- showRownm

  mSetObj$imgSet$heatmap <- imgName;
  require(iheatmapr);
  
  
  cls <- mSetObj$dataSet$cls;
  cls.type <- mSetObj$dataSet$cls.type;
  cls.class <- mSetObj$dataSet$type.cls.lbl;
  
  ordered.cls <- is.ordered(cls);

  # record the paramters
  mSetObj$analSet$htmap <- list(dist.par=smplDist, clust.par=clstDist);
  
  # set up data set
  if(dataOpt=="norm"){
    my.data <- mSetObj$dataSet$norm;
  }else{
    my.data <- ov_qs_read("prenorm.qs");
  }
  
  if(is.null(var.inx)){
    hc.dat<-as.matrix(my.data);
  }else{
    hc.dat<-as.matrix(my.data[,var.inx]);
  }
  
  # need to control for very large data plotting
  if(ncol(hc.dat) > 1000 ){
     includeRowNames <- FALSE;
  }
  # Apply feature cap regardless of deployment mode (public web uses default 2000; AI workflow passes smaller value)
  if(ncol(hc.dat) > maxFeature){
    filter.val <- apply(hc.dat, 2, IQR, na.rm=T);
    rk <- rank(-filter.val, ties.method = "first");
    hc.dat <- hc.dat[,rk <= maxFeature];
    print(paste("Data is reduced to max allowed vars based on IQR: ", maxFeature));
  }

  # Capture feature names BEFORE truncation so PlotStaticHeatMap can render the
  # same subset as the interactive widget (reloads full data via dataOpt otherwise)
  static_hm_features <- colnames(hc.dat)

  colnames(hc.dat) <- substr(colnames(hc.dat),1,18) # some names are too long
  
  if(!ordered.cls && cls.class == "integer"){
    hc.cls <- as.factor(as.numeric(levels(cls))[cls]);
  }else{
    hc.cls <- cls;
  }
  
  # set up colors for heatmap
    if(palette=="gbr"){
        colors <- grDevices::colorRampPalette(c("green", "black", "red"), space="rgb")(256);
    }else if(palette == "heat"){
        colors <- grDevices::heat.colors(256);
    }else if(palette == "topo"){
        colors <- grDevices::topo.colors(256);
    }else if(palette == "gray"){
        colors <- grDevices::colorRampPalette(c("grey90", "grey10"), space="rgb")(256);
    }else if(palette == "byr"){
        colors <- rev(grDevices::colorRampPalette(RColorBrewer::brewer.pal(10, "RdYlBu"))(256));
    }else if(palette == "viridis") {
        colors <- rev(viridis::viridis(10))
    }else if(palette == "plasma") {
        colors <- rev(viridis::plasma(10))
    }else if(palette == "npj"){
        colors <- c("#00A087FF","white","#E64B35FF")
    }else if(palette == "aaas"){
        colors <- c("#4DBBD5FF","white","#E64B35FF");
    }else if(palette == "d3"){
        colors <- c("#2CA02CFF","white","#FF7F0EFF");
    }else {
        colors <- c("#0571b0","#92c5de","white","#f4a582","#ca0020");
    }

 
  # make the width smaller for group average
 
  if(border){
    border.col<-"grey60";
  }else{
    border.col <- NA;
  }
 
  
    if(ordered.cls){
        ord.inx <- order(hc.cls);
        hc.cls <- hc.cls[ord.inx];
        hc.dat <- hc.dat[ord.inx,];
    }else if(cls.class =="integer"){
        hc.cls <- as.factor(as.numeric(levels(hc.cls))[hc.cls]);
    }

    if(cls.type == "disc"){
      annotation <- data.frame(class = hc.cls);
      rownames(annotation) <- rownames(hc.dat); 
    }else{
      annotation <- NA;
    }

    # set up color schema for samples
    col.def <- GetColorSchema(hc.cls, palette == "gray");
    cols <- ExpandSchema(cls, col.def);

    uniq.cols <- col.def;    
    names(uniq.cols) <- unique(as.character(hc.cls));
    ann_colors <- list(class= uniq.cols);
  
    if(grp.ave){ # only use group average
        lvs <- levels(cls);
        my.mns <- matrix(ncol=ncol(hc.dat),nrow=length(lvs));
        for(i in 1:length(lvs)){
            my.mns[i,]<- colMeans(hc.dat[hc.cls==lvs[i], ]);
        }
        rownames(my.mns) <- lvs;
        colnames(my.mns) <- colnames(hc.dat);
        hc.dat <- my.mns;
        hc.cls <- as.factor(lvs);
        annotation <- data.frame(class = hc.cls);
        rownames(annotation) <- rownames(hc.dat); 
    }
    annotation$class <- factor(annotation$class, levels = rev(levels(annotation$class)))
    data1sc <- t(hc.dat)
    data1sc <- scale_mat(data1sc, scaleOpt)
    data1sc = round(data1sc,5)
    
     if (!colV) {
    data1sc = data1sc[nrow(data1sc):1,]
    }
    
    w = min(1200,ncol(data1sc)*unitCol+50)
    h = min(2000,nrow(data1sc)*unitRow+50)
    sz <- max(as.numeric(annoPer) / 100, 0.015)
    bf <- min(0.01, (sz / 3))

    dendrow_size = ifelse(w>800,0.05,0.15) 
    if(h>1500){
    dendcol_size = 0.03
    }else if(h<1000){
     dendcol_size = 0.1
    }else{
     dendcol_size = 0.05
   }

   if(grp.ave){
        
    p <- iheatmap(data1sc,  name = "value", x_categorical = TRUE,
                  layout = list(font = list(size = fzAnno)),
                  colors = colors,
                    colorbar_grid = setup_colorbar_grid(x_start = 2) 
    )
      w = w+300
   }else{
      
    p <- iheatmap(data1sc,  name = "value", x_categorical = TRUE,
                  layout = list(font = list(size = fzAnno),showlegend=F),
                  colors = colors ,
            colorbar_grid =setup_colorbar_grid(nrows = min(15, round(nrow(data1sc)*unitRow/140)), x_start = 1.1, y_start = 0.85, x_spacing = 0.15))
    }

    p<- p%>%
      add_col_annotation(annotation, show_colorbar=show.annot.legend,
                         side = "top", size = annoPer , buffer = bf , inner_buffer = bf / 3
      )

      
    if (showColnm) {
      p <- p%>%
      add_col_labels(size = 0.2, font = list(size = fzCol))
    } 
    
    
    if (showRownm) {
      p <- p%>%
        add_row_labels(size = 0.2, font = list(size = fzRow), side = "right") 
    } 
    
    
    if (rowV) {
    if(smplDist=="correlation"){
      my.dist2 <- cor(data1sc, method="pearson")
      my.dist2 <- 1-my.dist2 
      my.dist2 <- as.dist(my.dist2, diag = FALSE, upper = F);

    } else if (smplDist == "bray") { # Bray-Curtis requires the vegan package
        dat.t <- t(data1sc)
        if (min(dat.t, na.rm=TRUE) < 0) {
            print("Warning: Negative values detected. Shifting data for Bray-Curtis...")
            dat.t <- dat.t + abs(min(dat.t, na.rm=TRUE))
        }
        bridge_in <- paste0(tempdir(), "/bridge_", paste0(sample(letters,6,replace=TRUE), collapse=""), "_in.qs")
        bridge_out <- sub("_in.qs", "_out.qs", bridge_in)
        ov_qs_save(list(dat = dat.t), bridge_in, preset = "fast")
        on.exit(unlink(c(bridge_in, bridge_out)), add = TRUE)

        run_func_via_microservice(
          func = function(wd, bridge_in, bridge_out) {
            setwd(wd)
            require(vegan)
            input <- ov_qs_read(bridge_in)
            res <- vegan::vegdist(input$dat, method = "bray")
            ov_qs_save(res, bridge_out, preset = "fast")
          },
          args = list(wd = getwd(), bridge_in = bridge_in, bridge_out = bridge_out),
          timeout_sec = 120
        )

        my.dist2 <- if (file.exists(bridge_out)) ov_qs_read(bridge_out) else NULL
        if (is.null(my.dist2)) { AddErrMsg("Bray-Curtis distance computation failed!"); return(0) }

    }else{
      my.dist2 = dist(t(data1sc), method = smplDist)
    }
    dend_col <- hclust( my.dist2, method = clstDist)
    p <- p %>% add_col_dendro(dend_col,size=dendcol_size)
    } 

  if (colV) {
   if(smplDist=="correlation"){
      my.dist <- cor(t(data1sc), method="pearson")
      my.dist <- 1-my.dist 
      my.dist <- as.dist(my.dist, diag = FALSE, upper = F)

  } else if (smplDist == "bray") { # Bray-Curtis requires the vegan package
        dat.t <- data1sc
        if (min(dat.t, na.rm=TRUE) < 0) {
            print("Warning: Negative values detected. Shifting data for Bray-Curtis...")
            dat.t <- dat.t + abs(min(dat.t, na.rm=TRUE))
        }
        bridge_in2 <- paste0(tempdir(), "/bridge_", paste0(sample(letters,6,replace=TRUE), collapse=""), "_in.qs")
        bridge_out2 <- sub("_in.qs", "_out.qs", bridge_in2)
        ov_qs_save(list(dat = dat.t), bridge_in2, preset = "fast")
        on.exit(unlink(c(bridge_in2, bridge_out2)), add = TRUE)

        run_func_via_microservice(
          func = function(wd, bridge_in, bridge_out) {
            setwd(wd)
            require(vegan)
            input <- ov_qs_read(bridge_in)
            res <- vegan::vegdist(input$dat, method = "bray")
            ov_qs_save(res, bridge_out, preset = "fast")
          },
          args = list(wd = getwd(), bridge_in = bridge_in2, bridge_out = bridge_out2),
          timeout_sec = 120
        )

        my.dist <- if (file.exists(bridge_out2)) ov_qs_read(bridge_out2) else NULL
        if (is.null(my.dist)) { AddErrMsg("Bray-Curtis distance computation failed!"); return(0) }

    }else{
      my.dist = dist(data1sc, method = smplDist)
    }

    dend_row <- hclust(my.dist, method = clstDist)
    p <- p %>% add_row_dendro(dend_row,size=dendrow_size)  
  } 
    
      if(ncol(data1sc)<100){
         w=w+(100-ncol(data1sc))*6
      
        }
    
     if(nrow(data1sc)<100){
         h=h+(100-nrow(data1sc))*5
      
        }

    mSetObj$imgSet$heatmap_stats_param <- list();
    mSetObj$imgSet$heatmap_stats_param$width <- w;
    mSetObj$imgSet$heatmap_stats_param$height <- h;

    # Adjust the height and width (in pixels)
    saveRDS(p, "heatmap_stats.rds")
      options(device = "pdf") 
    as_list <- to_plotly_list(p)
    as_list[["layout"]][["width"]] <- w
    as_list[["layout"]][["height"]] <- h
 

    as_json <- attr(as_list, "TOJSON_FUNC")(as_list)
    as_json <- paste0("{ \"x\":", as_json, ",\"evals\": [],\"jsHooks\": []}")
 
    print(plotjs)
    write(as_json, plotjs)

    .set.mSet(mSetObj)
  mSetObj <- PlotStaticHeatMap(mSetObj, baseName, format, dpi, width, dataOpt, scaleOpt, smplDist, clstDist,
                               palette, fzCol, fzRow, viewOpt = "overview", rowV = rowV, colV = colV,
                               var.inx = static_hm_features, border = border, grp.ave = grp.ave,
                               show.legend = show.legend, show.annot.legend = show.annot.legend,
                               includeRowNames = includeRowNames)
  return(mSetObj);
}

#'Create high resolution static HeatMap for download only
#'@description '@param #same as PlotHeatMap
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'

PlotStaticHeatMap <- function(mSetObj=NA, imgName, format="png", dpi=default.dpi, 
                        width=NA, dataOpt, scaleOpt, smplDist, 
                        clstDist, palette, fzCol,fzRow, viewOpt="detail", rowV=T, 
                        colV=T, var.inx=NULL, border=T, grp.ave=F, show.legend=T, show.annot.legend=T, includeRowNames=T){

  mSetObj <- .get.mSet(mSetObj);
  img.base <- imgName;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  mSetObj$imgSet$heatmap <- imgName;
  
  cls <- mSetObj$dataSet$cls;
  cls.type <- mSetObj$dataSet$cls.type;
  cls.class <- mSetObj$dataSet$type.cls.lbl;
  
  ordered.cls <- is.ordered(cls);
  
  # record the paramters
  mSetObj$analSet$htmap <- list(dist.par=smplDist, clust.par=clstDist);
  
  # set up data set
  if(dataOpt=="norm"){
    my.data <- mSetObj$dataSet$norm;
  }else{
    my.data <- ov_qs_read("prenorm.qs");
  }
  
  if(is.null(var.inx)){
    hc.dat<-as.matrix(my.data);
  }else{
    hc.dat<-as.matrix(my.data[,var.inx]);
  }
  
  # need to control for very large data plotting
  if(ncol(hc.dat) > 1000 & viewOpt!="detail"){
    includeRowNames <- FALSE;
  }
  if(.on.public.web){
    if(ncol(hc.dat) > 5000){
      filter.val <- apply(hc.dat, 2, IQR, na.rm=T);
      rk <- rank(-filter.val, ties.method = "first");
      hc.dat <- hc.dat[,rk <=5000];
      print("Data is reduced to 5000 vars based on IQR ..");
    }
  }
  
  colnames(hc.dat) <- substr(colnames(hc.dat),1,18) # some names are too long
  
  if(!ordered.cls && cls.class == "integer"){
    hc.cls <- as.factor(as.numeric(levels(cls))[cls]);
  }else{
    hc.cls <- cls;
  }

  # The plot data is what DrawStaticHeatMap reads: the plotted matrix (samples x features), the groups and the
  # session's group colours as they are now.
  pd <- list(hc.dat = hc.dat, hc.cls = hc.cls, cls = cls, cls.type = cls.type, cls.class = cls.class,
             ordered.cls = ordered.cls, includeRowNames = includeRowNames, col.vec = get0("colVec"));
  ok <- DrawStaticHeatMap(pd, img.base, format, dpi, width, scaleOpt, smplDist, clstDist, palette, fzCol, fzRow,
                          viewOpt, rowV, colV, border, grp.ave, show.legend, show.annot.legend);
  if(identical(ok, 0)){
    return(0);
  }
  .ov_plot_data(imgName, pd, "DrawStaticHeatMap",
                list(imgName = img.base, format = format, dpi = dpi, width = width, scaleOpt = scaleOpt, smplDist = smplDist,
                     clstDist = clstDist, palette = palette, fzCol = fzCol, fzRow = fzRow, viewOpt = viewOpt, rowV = rowV,
                     colV = colV, border = border, grp.ave = grp.ave, show.legend = show.legend, show.annot.legend = show.annot.legend));
  return(.set.mSet(mSetObj));
}

# Draws the static heat map from its plot data alone
# (pd: hc.dat, hc.cls, cls, cls.type, cls.class, ordered.cls, includeRowNames, col.vec).
# Returns 0 when the Bray-Curtis distance could not be computed, NULL otherwise.
DrawStaticHeatMap <- function(pd, imgName, format="png", dpi=default.dpi, width=NA, scaleOpt, smplDist, clstDist, palette,
                              fzCol, fzRow, viewOpt="detail", rowV=T, colV=T, border=T, grp.ave=F, show.legend=T, show.annot.legend=T){
  hc.dat <- pd$hc.dat; hc.cls <- pd$hc.cls; cls <- pd$cls;
  cls.type <- pd$cls.type; cls.class <- pd$cls.class; ordered.cls <- pd$ordered.cls;
  includeRowNames <- pd$includeRowNames;
  imgName = paste(imgName, "dpi", dpi, ".", format, sep="");
  
  # set up colors for heatmap
  if(palette=="gbr"){
    colors <- grDevices::colorRampPalette(c("green", "black", "red"), space="rgb")(256);
  }else if(palette == "heat"){
    colors <- grDevices::heat.colors(256);
  }else if(palette == "topo"){
    colors <- grDevices::topo.colors(256);
  }else if(palette == "gray"){
    colors <- grDevices::colorRampPalette(c("grey90", "grey10"), space="rgb")(256);
  }else if(palette == "byr"){
    colors <- rev(grDevices::colorRampPalette(RColorBrewer::brewer.pal(10, "RdYlBu"))(256));
  }else if(palette == "viridis") {
    colors <- rev(viridis::viridis(10))
  }else if(palette == "plasma") {
    colors <- rev(viridis::plasma(10))
  }else if(palette == "npj"){
    colors <- c("#00A087FF","white","#E64B35FF")
  }else if(palette == "aaas"){
    colors <- c("#4DBBD5FF","white","#E64B35FF");
  }else if(palette == "d3"){
    colors <- c("#2CA02CFF","white","#FF7F0EFF");
  }else {
    colors <- rev(colorRampPalette(RColorBrewer::brewer.pal(10, "RdBu"))(256));
  }
  
  if(cls.type == "disc"){
    annotation <- data.frame(class = hc.cls);
    rownames(annotation) <- rownames(hc.dat); 
  }else{
    annotation <- NA;
  }
  # compute size for heatmap
  plot_dims <- get_pheatmap_dims(t(hc.dat), annotation, viewOpt, width);
  h <- plot_dims$height;
  w <- plot_dims$width;
  
  # make the width smaller for group average
  if(grp.ave){
    w <- length(levels(cls))*25 + 300;
    w <- round(w/72,2);
  }
  
  if(border){
    border.col<-"grey60";
  }else{
    border.col <- NA;
  }
  

  format <- tolower(format)
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  on.exit(grDevices::dev.off(), add = TRUE)

  if(cls.type == "disc"){    
    
    if(ordered.cls){
      ord.inx <- order(hc.cls);
      hc.cls <- hc.cls[ord.inx];
      hc.dat <- hc.dat[ord.inx,];
    }else if(cls.class =="integer"){
      hc.cls <- as.factor(as.numeric(levels(hc.cls))[hc.cls]);
    }
    # set up color schema for samples
    
    col.def <- GetColorSchema(hc.cls, palette == "gray", pd$col.vec);
    cols <- ExpandSchema(cls, col.def);

    uniq.cols <- col.def;  
    names(uniq.cols) <- unique(as.character(hc.cls));
    ann_colors <- list(class= uniq.cols);
    if(grp.ave){ # only use group average
      lvs <- levels(cls);
      my.mns <- matrix(ncol=ncol(hc.dat),nrow=length(lvs));
      for(i in 1:length(lvs)){
        my.mns[i,]<- colMeans(hc.dat[hc.cls==lvs[i], ]);
      }
      rownames(my.mns) <- lvs;
      colnames(my.mns) <- colnames(hc.dat);
      hc.dat <- my.mns;
      hc.cls <- as.factor(lvs);
      annotation <- data.frame(class = hc.cls);
      rownames(annotation) <- rownames(hc.dat); 
    }
    
    # ------------- UPDATED BLOCK START -------------
    # Default distances (passed as strings if not Bray)
    dist.for.rows <- smplDist
    dist.for.cols <- smplDist

    if(smplDist == "bray"){
        # Apply scaling first (replicate PlotHeatMap's scaled data)
        dat.for.dist <- scale_mat(t(hc.dat), scaleOpt)

        # Feature distance (rows): Features x Samples (scaled)
        feat.mat <- dat.for.dist
        if (min(feat.mat, na.rm=TRUE) < 0) {
            feat.mat <- feat.mat + abs(min(feat.mat, na.rm=TRUE))
        }
        # Sample distance (cols): Samples x Features (scaled)
        smpl.mat <- t(dat.for.dist)
        if (min(smpl.mat, na.rm=TRUE) < 0) {
            smpl.mat <- smpl.mat + abs(min(smpl.mat, na.rm=TRUE))
        }

        bridge_in3 <- paste0(tempdir(), "/bridge_", paste0(sample(letters,6,replace=TRUE), collapse=""), "_in.qs")
        bridge_out3 <- sub("_in.qs", "_out.qs", bridge_in3)
        ov_qs_save(list(feat_mat = feat.mat, smpl_mat = smpl.mat), bridge_in3, preset = "fast")
        on.exit(unlink(c(bridge_in3, bridge_out3)), add = TRUE)

        run_func_via_microservice(
          func = function(wd, bridge_in, bridge_out) {
            setwd(wd)
            require(vegan)
            input <- ov_qs_read(bridge_in)
            res <- list(
              rows = vegan::vegdist(input$feat_mat, method = "bray"),
              cols = vegan::vegdist(input$smpl_mat, method = "bray")
            )
            ov_qs_save(res, bridge_out, preset = "fast")
          },
          args = list(wd = getwd(), bridge_in = bridge_in3, bridge_out = bridge_out3),
          timeout_sec = 120
        )

        bray_result <- if (file.exists(bridge_out3)) ov_qs_read(bridge_out3) else NULL
        if (is.null(bray_result)) { AddErrMsg("Bray-Curtis distance computation failed!"); return(0) }
        dist.for.rows <- bray_result$rows
        dist.for.cols <- bray_result$cols
    }
    # ------------- UPDATED BLOCK END -------------

    p<- pheatmap::pheatmap(t(hc.dat), 
                      annotation=annotation, 
                      fontsize_row=fzRow, 
                      fontsize_col=fzCol,
                      
                      # Use the calculated distance objects (or strings)
                      clustering_distance_rows = dist.for.rows,
                      clustering_distance_cols = dist.for.cols,
                      
                      clustering_method = clstDist, 
                      border_color = border.col,
                      cluster_rows = colV, 
                      cluster_cols = rowV,
                      scale = scaleOpt,
                      legend = show.legend,
                      annotation_legend = show.annot.legend, 
                      show_rownames=includeRowNames,
                      color = colors,
                      silent = TRUE);
                      
    if(colV){
      p$tree_row$order <- rev(p$tree_row$order)
      colV <-  p$tree_row
    }else{
      hc.dat <- hc.dat[,ncol(hc.dat):1]
    }
    
    pheatmap::pheatmap(t(hc.dat), 
                      annotation=annotation, 
                      annotation_colors = ann_colors,
                      fontsize_row=fzRow, 
                      fontsize_col=fzCol,
                      
                      # Use the calculated distance objects (or strings)
                      clustering_distance_rows = dist.for.rows,
                      clustering_distance_cols = dist.for.cols,
                      
                      clustering_method = clstDist, 
                      border_color = border.col,
                      cluster_rows =  colV, 
                      cluster_cols = rowV,
                      scale = scaleOpt,
                      legend = show.legend,
                      annotation_legend = show.annot.legend, 
                      show_rownames=includeRowNames,
                      color = colors);
  }else{
    heatmap(hc.dat, Rowv = rowTree, Colv=colTree, col = colors, scale="column");

  }
  return(invisible(NULL));
}

##############################################
##############################################
########## Utilities for web-server ##########
##############################################
##############################################

#'SOM analysis
#'@description Get members for given cluster index, return a character string
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param i Index of X
#'@param j Index of Y
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
GetSOMClusterMembers <- function(mSetObj=NA, i, j){
  mSetObj <- .get.mSet(mSetObj);
  cls <- mSetObj$dataSet$cls;
  clust <- mSetObj$analSet$som$visual;
  xTrue <- clust$x == i;
  yTrue <- clust$y == j;
  hit.inx <- xTrue & yTrue;
  
  col.def <-  GetColorSchema(cls);
  all.cols <- ExpandSchema(cls, col.def);

  paste("<font color=\"", all.cols[hit.inx], "\">", rownames(mSetObj$dataSet$norm)[hit.inx], "</font>",collapse =", ");
}

#'SOM analysis
#'@description Get members for given cluster index, return a character string
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
GetAllSOMClusterMembers <- function(mSetObj=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  clust <- mSetObj$analSet$som$visual;
  xdim <- mSetObj$analSet$som$xdim;
  ydim <- mSetObj$analSet$som$ydim;

  # PERFORMANCE FIX: Pre-allocate instead of growing with rbind in nested loop
  # Growing with rbind is O(n²) because it copies the entire structure each iteration
  # Pre-allocation is O(n) and 10-100x faster for large datasets
  total_clusters <- xdim * ydim;
  cluster_samples <- character(total_clusters);
  rowNameVec <- character(total_clusters);

  idx <- 1;
  i = 0;
  while(i < xdim){
    j = 0;
    while(j < ydim){
      xTrue<-clust$x == i;
      yTrue<-clust$y == j;

      cluster_samples[idx] <- paste0(rownames(mSetObj$dataSet$norm)[xTrue & yTrue], collapse = "; ");
      rowNameVec[idx] <- paste0("Cluster(", i, ",", j,")");

      idx <- idx + 1;
      j = j+1;
    }
    i = i+1;
  }

  clust.df <- data.frame(cluster_samples, stringsAsFactors = FALSE);
  row.names(clust.df) <- rowNameVec;
  colnames(clust.df) <- "Samples in each cluster";
  print(xtable::xtable(clust.df, align="l|p{8cm}", caption="Clustering result using SOM"),caption.placement="top", size="\\scriptsize");
}


# inx has to be 1 or 2
GetClassLabel<-function(mSetObj=NA, inx){
  mSetObj <- .get.mSet(mSetObj);
  levels(mSetObj$dataSet$cls)[inx]
}


#'K-means analysis - cluster
#'@description Get the cluster members for given index
#'add HTML color to the names based on its group membership
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param i Input the cluster index
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
GetKMClusterMembers <- function(mSetObj=NA, i){
  mSetObj <- .get.mSet(mSetObj);

  cls <- mSetObj$dataSet$cls;
  col.def <-  GetColorSchema(cls);
  all.cols <- ExpandSchema(cls, col.def);
  hit.inx <- mSetObj$analSet$kmeans$cluster== i;
  
  paste("<font color=\"", all.cols[hit.inx], "\">", rownames(mSetObj$dataSet$norm)[hit.inx], "</font>",collapse =", ");
  # paste(all.cols[hit.inx], rownames(dataSet$norm)[hit.inx], collapse =", ");
}

#'K-means analysis - cluster
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetAllKMClusterMembers <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);

  clust.num <- max(mSetObj$analSet$kmeans$cluster);

  # PERFORMANCE FIX: Pre-allocate instead of growing with rbind in loop
  # Growing with rbind is O(n²) because it copies the entire structure each iteration
  # Pre-allocation is O(n) and 10-100x faster for large datasets
  cluster_samples <- character(clust.num);
  rowNameVec <- character(clust.num);

  i = 1;
  while(i<=clust.num){
    cluster_samples[i] <- paste(rownames(mSetObj$dataSet$norm)[mSetObj$analSet$kmeans$cluster== i], collapse = " ");
    rowNameVec[i] <- paste("Cluster(", i, ")");
    i = i+1;
  }

  clust.df <- data.frame(cluster_samples, stringsAsFactors = FALSE);
  row.names(clust.df) <- rowNameVec;
  colnames(clust.df) <-"Samples in each cluster";
  print(xtable::xtable(clust.df, align="l|p{8cm}", caption="Clustering result using K-means"), caption.placement="top", size="\\scriptsize");
}

########## Utility Functions ##############
#'Determine row/column number for plotting
#'@description Determine the number of rows and columns for a given total
#'number of plots (used by Kmeans and SOM plots)
#'@param total Input the total
#'@author Jeff Xia\email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'
GetXYCluster<-function(total){
  if(total>16){
    ncol<-4;
    nrow<-5;
  }else if(total>12){
    ncol<-4;
    nrow<-4;
  }else if(total>9){
    ncol<-3;
    nrow<-4;
  }else if(total>6){
    ncol<-3;
    nrow<-3;
  }else if(total>4){
    ncol<-2;
    nrow<-3;
  }else{
    ncol<-1;
    nrow<-total;
  }
  c(nrow, ncol);
}

scale_mat = function(mat, scale){
  if(!(scale %in% c("none", "row", "column"))){
    stop("scale argument shoud take values: 'none', 'row' or 'column'")
  }
  mat = switch(scale, none = mat, row = scale_rows(mat), column = t(scale_rows(t(mat))))
  return(mat)
} 
scale_rows = function(x){
  m = apply(x, 1, mean, na.rm = T)
  s = apply(x, 1, sd, na.rm = T)
  return((x - m) / s)
}
