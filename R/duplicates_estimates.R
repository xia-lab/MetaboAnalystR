#### This script is used to contain the R funciton of duplicates estimation option in 'Other Utility' Module

Read.duplicatesDataTable <- function(mSet = NA, fileName, format){
  
  dat <- .readDataTable(fileName);
  
  mSetObj <- .get.mSet(mSet);
  
  # .readDataTable returns 0 (and has said why) when the file cannot be read
  if(!is.data.frame(dat)) {
    AddErrMsg("Data format error. Failed to read in the data!");
    AddErrMsg("Please check the followings: ");
    AddErrMsg("Either sample or feature names must in UTF-8 encoding; Latin, Greek letters are not allowed.");
    AddErrMsg("We recommend to use a combination of English letters, underscore, and numbers for naming purpose");
    AddErrMsg("Make sure sample names and feature (peak, compound) names are unique;");
    AddErrMsg("Missing values should be blank or NA without quote.");
    return("F");
  }
  
  if(ncol(dat) == 1){
    AddErrMsg("Error: Make sure the data table is saved as comma separated values (.csv) format!");
    AddErrMsg("Please also check the followings: ");
    AddErrMsg("Either sample or feature names must in UTF-8 encoding; Latin, Greek letters are not allowed.");
    AddErrMsg("We recommend to use a combination of English letters, underscore, and numbers for naming purpose.");
    AddErrMsg("Make sure sample names and feature (peak, compound) names are unique.");
    AddErrMsg("Missing values should be blank or NA without quote.");
    return("F");
  }
  dat[is.na(dat)] <- 0;
  mSetObj$dataSet$dataTable <- dat;
  mSetObj$dataSet$fileName <- fileName;
  .set.mSet(mSetObj);
  return ("T")
}

# The suffix of a run: a separator, then a run index with an optional word in front (_1, _2, _R2, _rep3, -run4, .tech2).
# Only an index of one or two digits counts as a run; a letter (_a), a time (_T1) or a longer number is part of the name.
.dupRunSuffix <- "[_. -](?:(?:rep(?:licate)?|run|tech(?:rep)?|tr|inj(?:ection)?|r)[_.-]?)?[0-9]{1,2}$"

# A name that has more runs than this is a running number (Sample_1 ... Sample_24), not a sample measured again.
.dupMaxRuns <- 12

# The sample each name is a run of. Names that share what stands before the run suffix are the runs of one sample; a name that
# is itself that base (Bio1 next to Bio1_R2 and Bio1_R3) is the sample's first run. A name no other name shares stays as it is,
# and so does a base shared by more than .dupMaxRuns names. Returns one sample name for each name, in the order given.
.dupRunGroups <- function(nms, max.runs = .dupMaxRuns){
  nms <- as.character(nms);
  base <- sub(.dupRunSuffix, "", nms, perl = TRUE, ignore.case = TRUE);
  base[!nzchar(base)] <- nms[!nzchar(base)];
  size <- as.integer(table(base)[base]);
  ifelse(size >= 2 & size <= max.runs, base, nms);
}

# the estimation methods, whatever the capitals of the spelling (the web page sends 1stQU and 3rdQU)
.dupMethod <- function(method){
  m <- tolower(as.character(method)[1]);
  if(is.na(m) || !(m %in% c("auto", "mean", "median", "min", "max", "sum", "1stqu", "3rdqu"))){
    return(NULL);
  }
  if(m == "auto") "median" else m;
}

#'Merge the technical replicates of a data table
#'@description Each sample that was measured more than once has its runs merged into one value per feature, written to
#'MetaboAnalyst_deduplicated_data.csv. The runs of a sample are told from the sample names: names that share what stands before a run
#'suffix (an underscore, dot, dash or space, then a number, optionally with r, rep, replicate, run, tech, techrep, tr, inj or
#'injection in front: Sample1_1, Sample1_2, Sample1_R2, Sample1_rep3) are the runs of one sample, and a name that is itself that
#'base (Sample1 next to Sample1_R2) is its first run. A name no other name shares, or a base shared by more than 12 names (a running
#'number), is kept as one sample. The samples formed are written to MetaboAnalyst_replicate_groups.csv.
#'A sample's values are corrected first: with more than 3 runs and a third or more of them zero with a coefficient of variation of 1
#'or more, or with 3 or fewer runs and 2 or more of them zero, the sample is set to 0 for that feature.
#'@param mSet Not used on the web server, where the table read by Read.duplicatesDataTable is the one merged
#'@param format "col" when the samples are the columns, "row" when they are the rows; the merged table has the same layout
#'@param method How the runs are combined: "auto" (the default, the median: it keeps the value of a sample when one of its runs
#'failed and reads 0), "mean", "median", "min", "max", "sum", "1stQU" (first quartile) or "3rdQU" (third quartile). The capitals
#'of the spelling do not matter
#'@param smoothed Logical. When TRUE and a sample has at least 3 runs, the mean, median and quartiles are those of the sample's
#'Gaussian kernel density (bandwidth 0.5) instead of those of its runs. The mean is the same either way, the minimum, maximum and
#'sum are always those of the runs, and the smoothed median and quartiles always lie within the range of the runs
#'@return 1 when the merged table is written, 0 when not (the reason is in the error messages)
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@keywords internal
performDuplicateEstimation <- function(mSet = NA, format, method = "auto", smoothed = FALSE){

  mSetObj <- .get.mSet(mSet);
  dat <- mSetObj$dataSet$dataTable;

  method.id <- .dupMethod(method);
  if(is.null(method.id)){
    AddErrMsg(paste0("Unknown estimation method \"", method, "\". Use auto, mean, median, min, max, sum, 1stQU or 3rdQU."));
    return(0);
  }

  # features in rows, samples in columns, whatever the layout of the table
  vals <- suppressWarnings(matrix(as.numeric(as.matrix(dat[,-1, drop = FALSE])), nrow = nrow(dat)));
  if(identical(format, "row")){
    smpl.nms <- as.character(dat[,1]);
    feat.nms <- colnames(dat)[-1];
    vals <- t(vals);
  }else{
    smpl.nms <- colnames(dat)[-1];
    feat.nms <- as.character(dat[,1]);
  }
  if(anyNA(vals)){
    AddErrMsg("The table has values that are not numbers; only numbers (or blanks) can be merged.");
    return(0);
  }

  smpl <- .dupRunGroups(smpl.nms);
  uniq <- unique(smpl);
  runs <- as.integer(table(smpl)[uniq]);
  if(all(runs == 1)){
    AddErrMsg("No sample name ends in a run number (such as _1, _2 or _R2) shared with another name, so there are no replicates to merge.");
    return(0);
  }

  est <- vapply(uniq, function(u){
    sub <- vals[, smpl == u, drop = FALSE];
    apply(sub, 1, .estimateDP, smoother = smoothed, method = method.id);
  }, numeric(nrow(vals)));
  if(!is.matrix(est)) est <- matrix(est, nrow = nrow(vals));
  colnames(est) <- uniq;

  if(identical(format, "row")){
    datRes <- data.frame(uniq, t(est), check.names = FALSE, stringsAsFactors = FALSE);
    colnames(datRes) <- c(colnames(dat)[1], feat.nms);
  }else{
    datRes <- data.frame(feat.nms, est, check.names = FALSE, stringsAsFactors = FALSE);
    colnames(datRes)[1] <- colnames(dat)[1];
  }
  fast.write.csv(datRes, file = "MetaboAnalyst_deduplicated_data.csv", row.names = FALSE)

  merged <- runs > 1;
  grp <- data.frame(Sample = uniq[merged], Runs = runs[merged],
                    Names = vapply(uniq[merged], function(u) paste(smpl.nms[smpl == u], collapse = "; "), character(1)),
                    stringsAsFactors = FALSE);
  fast.write.csv(grp, file = "MetaboAnalyst_replicate_groups.csv", row.names = FALSE)
  AddMsg(paste0("Merged ", length(smpl.nms), " runs into ", length(uniq), " samples (", sum(merged),
                " of them measured more than once, ", sum(!merged), " once) with the ", method.id, "."));
  return(1);
}

# the value of one feature in one sample, from its runs
.estimateDP <- function(values, smoother, method){

  values <- .estimatesCorrect(values);

  if(method == "mean"){
    return(mean(values));   # the mean of the smoothed distribution is the mean of the runs
  }else if(method == "min"){
    return(min(values));
  }else if(method == "max"){
    return(max(values));
  }else if(method == "sum"){
    return(sum(values));
  }

  p <- switch(method, median = 0.5, "1stqu" = 0.25, "3rdqu" = 0.75);
  if(smoother && length(values) >= 3){
    # the quantile of the kernel density, taken on the grid the density is evaluated on
    d <- density(values, bw = 0.5, n = 1024);
    cdf <- cumsum(d$y / sum(d$y));
    return(approx(cdf, d$x, xout = p, ties = mean, rule = 2)$y);
  }
  as.numeric(quantile(values, p));
}

.estimatesCorrect <- function(values){

  condition1 <- (length(values) > 3); #if more than 3 samples
  condition2 <- (sum(values == 0) > 1); #if missing values more than 1
  condition3 <- (sum(values == 0)/length(values) >= 1/3); #if missing values over 1/3
  # the CV is not defined for one run, nor for runs that are all 0: that is not "over 1"
  condition4 <- isTRUE((sd(values)/mean(values)) >= 1); #if the CV is over 1
  
  if(!condition1 & condition2){
    #if equal or less than 3 samples & missing values more than 1 (2 or more)
    values <- rep(0, length(values));
  } else if(!condition1 & !condition2){
    #if 1 value, missing or not do nothing
    #if 2 or 3 values, but 0 is missing, do nothing
    #if 2 values, but 1 is missing, in this case condition4 is TRUE, and do nothing
    #if 3 values, but 1 is missing, in this case condition3 is TRUE, if condition4 id TRUE, assign them as 0, otherwise, do nothing
    if(condition3 & condition4){
      values <- rep(0, length(values));
    }
  } else if(condition1 & !condition2){
    #if more than 3 values and missing values less than 1, do nothing
  } else if(condition1 & condition2){
    #if more than 3 values and missing values more than 1, in this case
    #if condition 3 is FALSE, do nothing; OTHERWISE, if condition4 is also TRUE--> data is too bad, assign as 0
    if(condition3 & condition4){
      values <- rep(0, length(values));
    }
  } 
  
  return(values)
}

# merge duplicate features in rows (sample in columns)
MergeFeatureDuplicates <- function(mSet = NA, format, method){

  mSetObj <- .get.mSet(mSet);
  dat <- mSetObj$dataSet$dataTable;
  
  # only matrix allow duplicate row names
  row.nms <- dat[,1];
  my.dat <- data.matrix(dat[,-1]);
  row.names(my.dat) <- row.nms;

  datRes<- RemoveDuplicates(my.dat, method);

  #print(datRes[1:4, 1:6]);
  fast.write.csv(datRes, file = "MetaboAnalyst_deduplicated_data.csv", row.names = TRUE)
  return(1);
}