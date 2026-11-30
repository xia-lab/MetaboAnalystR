#' .orderTimeLevels
#' @description The levels of a time factor in the order of the time each names: a number alone or with a time word or
#'   unit ("0", "6h", "30 min", "Day 1", "T0", "Week2"); units are converted, so "30min" < "2h" < "1d". A hyphen after a
#'   word is a separator ("Day-1") unless that makes two levels name the same time ("D-1", "D1"): then it is a minus.
#'   QC and BLANK levels keep their order after the time points; when any other level names no time ("baseline", "S1")
#'   the levels are returned as given. Alphabetical order put "24h" before "6h" and, on a numeric column read as text, 10 before 2.
#' @param lvls character vector of levels
#' @param stated the order the user gave these levels (SetMetaLevelOrder), or NULL: that order is the time, whatever the labels name
#' @noRd
.orderTimeLevels <- function(lvls, stated = NULL) {
  lvls <- as.character(lvls)
  if (length(stated)) return(.applyStatedLevels(lvls, stated))
  hours <- c(s = 1/3600, sec = 1/3600, secs = 1/3600, second = 1/3600, seconds = 1/3600,
             min = 1/60, mins = 1/60, minute = 1/60, minutes = 1/60,
             h = 1, hr = 1, hrs = 1, hour = 1, hours = 1, d = 24, day = 24, days = 24,
             w = 168, wk = 168, wks = 168, week = 168, weeks = 168,
             mo = 730.485, mon = 730.485, month = 730.485, months = 730.485,
             y = 8765.82, yr = 8765.82, yrs = 8765.82, year = 8765.82, years = 8765.82)
  words <- c("t", "tp", "time", "timepoint", "visit", "v", "d", "day", "w", "wk", "week", "mo", "month",
             "h", "hr", "hour", "min", "y", "yr", "year")
  pat <- "^(?:([a-z]+)[ _.]*(-?)[ _.]*)?(-?[0-9]+(?:\\.[0-9]+)?)[ _.]*([a-z]*)$"
  one <- function(l, minus) {
    l <- tolower(trimws(l))
    g <- regmatches(l, regexec(pat, l, perl = TRUE))[[1]]
    if (length(g) < 5L) return(NA_real_)
    if (nzchar(g[2]) && !(g[2] %in% words)) return(NA_real_)
    if (nzchar(g[5]) && is.na(hours[g[5]])) return(NA_real_)
    v <- as.numeric(g[4]); if (minus && identical(g[3], "-")) v <- -v
    u <- if (nzchar(g[5])) g[5] else if (nzchar(g[2]) && !is.na(hours[g[2]])) g[2] else NA_character_
    if (is.na(u)) v else v * hours[[u]]
  }
  at <- vapply(lvls, one, numeric(1), minus = FALSE, USE.NAMES = FALSE)
  timed <- is.finite(at)
  if (sum(timed) < 2L || !all(timed | grepl("^(qc|blank)", lvls, ignore.case = TRUE))) return(lvls)
  if (anyDuplicated(at[timed])) at <- vapply(lvls, one, numeric(1), minus = TRUE, USE.NAMES = FALSE)
  c(lvls[timed][order(at[timed])], lvls[!timed])
}

#' .metaLevelKey
#' @description The R-safe form of a name or a level ("Day 1" -> "Day_1", "HIV+" -> "HIVpos"): a sheet written R-safe and the order
#'   the user gave it in the spelling it had before are the same names.
#' @noRd
.metaLevelKey <- function(x) {
  x <- trimws(as.character(x))
  x <- gsub("+", "pos", x, fixed = TRUE)
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  sub("^[^A-Za-z0-9]+", "", x)
}

#' .statedLevels
#' @description The order the user gave metadata column `name` (SetMetaLevelOrder), matched by its name or its R-safe form; NULL when none.
#' @noRd
.statedLevels <- function(orders, name) {
  if (!length(orders) || is.null(name) || is.na(name)) return(NULL)
  hit <- which(names(orders) == name)
  if (!length(hit)) hit <- which(.metaLevelKey(names(orders)) == .metaLevelKey(name))
  if (!length(hit)) return(NULL)
  orders[[hit[1L]]]
}

#' .applyStatedLevels
#' @description `lvls` in the order the user gave them: the stated levels the column holds first, in that order, then every other
#'   level where it was. A level is matched by its spelling or its R-safe form.
#' @noRd
.applyStatedLevels <- function(lvls, stated) {
  lvls <- as.character(lvls)
  first <- character(0)
  for (s in as.character(stated)) {
    h <- if (s %in% lvls) s else lvls[.metaLevelKey(lvls) == .metaLevelKey(s)][1L]
    if (!is.na(h) && !(h %in% first)) first <- c(first, h)
  }
  if (!length(first)) return(lvls)
  c(first, setdiff(lvls, first))
}

#' SetMetaLevelOrder
#' @description The order the user gave the levels of a metadata column (first = the reference, the control, the first time point).
#'   ReadMetaData reads it when it reads the sheet, so every factor built from the column - and the time points of a time design,
#'   which "6h" / "pre" / "post" labels cannot order on their own - follow it. Call it before ReadMetaData.
#' @param mSetObj metaboanalyst object
#' @param metaName the metadata column, as the sheet names it
#' @param levels the column's levels in the order wanted
#' @export
SetMetaLevelOrder <- function(mSetObj = NA, metaName, levels) {
  mSetObj <- .get.mSet(mSetObj)
  ord <- mSetObj$dataSet$meta.level.order
  if (is.null(ord)) ord <- list()
  ord[[metaName]] <- as.character(levels)
  mSetObj$dataSet$meta.level.order <- ord
  return(.set.mSet(mSetObj))
}

#' ReadMetaData
#'
#' @param mSetObj metaboanalyst object, initialized by InitDataObjects("pktable", "mf", FALSE)
#' @param metafilename file path of data
#' @export
ReadMetaData <- function(mSetObj = NA, metafilename) {

  ## ---------- helpers & setup ----------
  mSetObj <- .get.mSet(mSetObj)

  metadata <- .readDataTable(metafilename, FALSE)
  metadata[is.na(metadata)] <- "NA"
  if (inherits(metadata, "try-error")) {
    AddErrMsg("Failed to read the metadata file! Check format / NA cells.")
    return(0)
  }
  if (ncol(metadata) < 3) {
    AddErrMsg("At least two metadata columns are required for this module! \
               Use <b>Statistical Analysis [one factor]</b> instead.")
    return(0)
  }

  ## ---------- clean & match sample names ----------
  sample.col  <- colnames(metadata)[1]          # ▲ remember the header
  smpl.nms    <- CleanNames(metadata[[1]])
  data.smpl.nms <- names(mSetObj$dataSet$url.smp.nms)

  # The sheet can be read again after SanityCheckData has run (a different column chosen as the class).
  # SanityCheckData puts the sample names in class order, while the data it reads again is in the data
  # file's own order, so the rows of the new sheet would be matched to the wrong samples. Put the names
  # back in the data file's order first; when they are in it already (the first read), nothing changes.
  if (file.exists("data_orig_0.qs")) {
    orig.nms <- rownames(ov_qs_read("data_orig_0.qs"))
    if (!identical(data.smpl.nms, orig.nms) && setequal(data.smpl.nms, orig.nms)) {
      mSetObj$dataSet$url.smp.nms <- mSetObj$dataSet$url.smp.nms[orig.nms]
      data.smpl.nms <- orig.nms
    }
  }

  nm.hits <- data.smpl.nms %in% smpl.nms

  ## ---------- QC-aware handling of missing rows ----------
  if (!all(nm.hits)) {
  missing.nms <- data.smpl.nms[!nm.hits]

  qc.nms    <- missing.nms[grepl("^QC",    missing.nms, ignore.case = TRUE)]
  blank.nms <- missing.nms[grepl("^BLANK", missing.nms, ignore.case = TRUE)]

  other.missing <- setdiff(missing.nms, c(qc.nms, blank.nms))

  ## -- Any non-QC / non-BLANK names missing? → stop -----------------------
  if (length(other.missing) > 0) {
    perct <- round(length(missing.nms) / length(data.smpl.nms) * 100, 3)
    AddErrMsg(
      paste0("A total of ", length(missing.nms), " (", perct,
             "%) sample names are not present in the metadata file!"))
    AddErrMsg(paste0("Missing sample names: ",
                     paste(other.missing, collapse = "; ")))
    return(0)
  }

  ## ---------- helper to build placeholder rows --------------------------
  make_placeholders <- function(sample.vec) {
    if (length(sample.vec) == 0) return(NULL)

    meta.cols   <- metadata[, -1, drop = FALSE]

    # Detect column types once
    is.cont.col <- sapply(meta.cols, function(x)
      all(!is.na(suppressWarnings(as.numeric(as.character(x))))))

    # Build per-column replacement
    repl <- as.data.frame(
      lapply(seq_along(is.cont.col), function(i) {
        if (is.cont.col[i]) 0                     # numeric zero for cont
        else if (identical(sample.vec, qc.nms)) "QC"   # disc flag
        else "BLANK"
      }),
      stringsAsFactors = FALSE
    )
    colnames(repl) <- colnames(meta.cols)

    data.frame(setNames(list(sample.vec), sample.col), repl,
               stringsAsFactors = FALSE)
  }

  fake.rows <- rbind(make_placeholders(qc.nms),
                     make_placeholders(blank.nms))

  metadata <- rbind(metadata, fake.rows)
  smpl.nms <- CleanNames(metadata[[1]])  # refresh after appending

  ## ---------- user notices ----------------------------------------------
  note.vec <- character()

  if (length(qc.nms) > 0) {
    note.vec <- c(note.vec,
      paste0(length(qc.nms), " QC sample row",
             ifelse(length(qc.nms) == 1, "", "s"),
             " were appended to the metadata (\"QC\" for discrete columns, 0 for continuous)."))
  }
  if (length(blank.nms) > 0) {
    note.vec <- c(note.vec,
      paste0(length(blank.nms), " blank sample row",
             ifelse(length(blank.nms) == 1, "", "s"),
             " were appended to the metadata (\"BLANK\" for discrete columns, 0 for continuous)."))
  }
  if (length(note.vec) > 0) {
    note.vec <- c(
      note.vec,
    paste0("<br />",
    "<span style=\"color:darkorange;\">",
    "Reminder: QC samples are useful for QC checks, data filtering and normalization. ",
    "Delete all QC samples using the <b>Data&nbsp;Editor</b> before performing downstream analyses.",
    "</span>"
    )
    )
    mSetObj$msgSet$qc.replace.msg <- paste(note.vec, collapse = " ")
  }
}


  ## ---------- initialise meta.types ----------
  meta.cols <- metadata[ , -1, drop = FALSE]
  is.cont   <- sapply(meta.cols, is.numeric)
  mSetObj$dataSet$meta.types  <- ifelse(is.cont, "cont", "disc")
  mSetObj$dataSet$meta.status <- setNames(rep("OK", ncol(meta.cols)),
                                          colnames(meta.cols))

  ## ---------- filter & order to match abundance matrix ----------
  keep.idx  <- smpl.nms %in% data.smpl.nms
  metadata  <- metadata[keep.idx, , drop = FALSE]
  smpl.nms  <- smpl.nms[keep.idx]
  # Put the rows in the same order as the data's samples, so each sample keeps its own group.
  ord.inx   <- order(match(smpl.nms, data.smpl.nms))
  metadata  <- metadata[ord.inx, , drop = FALSE]
  smpl.nms  <- smpl.nms[ord.inx]
  smpl.nms  <- mSetObj$dataSet$url.smp.nms[smpl.nms]   # map back to originals

  meta.cols <- metadata[ , -1, drop = FALSE]
  meta.cols[] <- lapply(meta.cols, factor)

  # the order the user gave a column's levels (SetMetaLevelOrder) leads: it is the factor's level order, so the first level is the reference
  lvl.ord <- mSetObj$dataSet$meta.level.order;
  for (nm in colnames(meta.cols)) {
    st <- .statedLevels(lvl.ord, nm);
    if (length(st)) meta.cols[[nm]] <- factor(as.character(meta.cols[[nm]]), levels = .applyStatedLevels(levels(meta.cols[[nm]]), st));
  }

  if(mSetObj$dataSet$design.type =="time" | mSetObj$dataSet$design.type =="time0"){
    # determine time factor
    if(!"time" %in% tolower(colnames(meta.cols))){
      AddErrMsg("No time points found in your data");
      AddErrMsg("The time points group must be labeled as <b>Time</b>");
      return(0);
    }
    # the time points in time order, so samples, profiles and models follow time ("6h" before "24h")
    tcol <- which(tolower(colnames(meta.cols)) == "time")[1];
    meta.cols[[tcol]] <- factor(as.character(meta.cols[[tcol]]), levels = .orderTimeLevels(levels(meta.cols[[tcol]]), .statedLevels(lvl.ord, colnames(meta.cols)[tcol])));

    if((mSetObj$dataSet$design.type =="time0" && ncol(meta.cols) != 2 ) || !"subject" %in% tolower(colnames(meta.cols)) ){
      AddErrMsg("Make sure the metadata table contains two columns named: time and subject!");
      return(0)
    }

    if((mSetObj$dataSet$design.type =="time") && (ncol(meta.cols) != 3 || !"subject" %in% tolower(colnames(meta.cols)) || !"phenotype" %in% tolower(colnames(meta.cols)))){
      AddErrMsg("Make sure the metadata table contains three columns named: time, phenotype and subject");
      return(0)
    }

    # determine time factor and should order first by subject then by each time points
    time.inx <- which(tolower(colnames(meta.cols)) == "time");
    sbj.inx <- which(tolower(colnames(meta.cols)) == "subject");

    # check if balanced
    timeFreq <- table(meta.cols[, time.inx]);
    sbjFreq <- table(meta.cols[, sbj.inx]);

    timeBalanced <- min(timeFreq) == max(timeFreq);
    sbjFreq <- min(sbjFreq) == max(sbjFreq)
    
    if(!timeBalanced){
      AddErrMsg("Make sure to have equal replicates for each time points: ");
      AddErrMsg(paste("Found min: ", min(timeFreq), " max: ", max(timeFreq)));
      AddErrMsg("Maybe specify study design as Multiple factors / covariates");
      return(0)
    }

    if(!sbjFreq){
      AddErrMsg("Make sure to have equal replicates for each subjects:");
      AddErrMsg(paste("Found min: ", min(sbjFreq), " max: ", max(sbjFreq)));
      AddErrMsg("Maybe specify study design as Multiple factors / covariates");
      return(0)
    }

    enoughRep <- min(timeFreq) > 2 

    if(!enoughRep){
      AddErrMsg("At least 3 time points are required.");
      AddErrMsg("Maybe specify study design as Multiple factors / covariates");
      return(0)
    }

    ordInx <- order(meta.cols[,sbj.inx], meta.cols[,time.inx])

    meta.cols <- meta.cols[ordInx,]
    smpl.nms <- smpl.nms[ordInx]
    time.fac <- meta.cols[,time.inx]
    exp.fac <- meta.cols[,-time.inx]
    if(ncol(meta.cols)>2){
      exp.fac <- exp.fac[,1]
    }

    mSetObj$dataSet$time.fac <- time.fac;
    mSetObj$dataSet$exp.fac <- exp.fac;
    if(mSetObj$dataSet$design.type =="time"){
        cls.inx <- which(!(tolower(colnames(meta.cols)) %in% c("time","subject")));
        meta.cols <- meta.cols[,c(cls.inx, time.inx, sbj.inx)];

        facA.lbl <- colnames(meta.cols)[1];
        cls.lbl <- facA <- meta.cols[,1];
        mSetObj$dataSet$facA.type <- is.numeric(facA);
        mSetObj$dataSet$orig.facA <- mSetObj$dataSet$facA <- as.factor(as.character(facA));
        mSetObj$dataSet$facA.lbl <- facA.lbl;

        facB.lbl <- colnames(meta.cols)[2];
        facB <- meta.cols[,2];    
        mSetObj$dataSet$facB.type <- is.numeric(facB);
        mSetObj$dataSet$orig.facB <- mSetObj$dataSet$facB <- factor(as.character(facB), levels = .orderTimeLevels(levels(droplevels(facB)), .statedLevels(lvl.ord, facB.lbl)));
        mSetObj$dataSet$facB.lbl <- facB.lbl;

    }else{ # time0
        meta.cols <- meta.cols[,c(time.inx, sbj.inx)];
        facA.lbl <- colnames(meta.cols)[1];
        cls.lbl <- facA <- meta.cols[,1];
        mSetObj$dataSet$facA.type <- is.numeric(facA);
        mSetObj$dataSet$orig.facA <- mSetObj$dataSet$facA <- factor(as.character(facA), levels = .orderTimeLevels(levels(droplevels(facA)), .statedLevels(lvl.ord, facA.lbl)));
        mSetObj$dataSet$facA.lbl <- facA.lbl;
    }
  }

  rownames(meta.cols) <- smpl.nms
  mSetObj$dataSet$meta.info <- mSetObj$dataSet$orig.meta.info <- meta.cols
  mSetObj$dataSet$types.cls.lbl <- sapply(meta.cols, class)
  mSetObj$dataSet$orig.cls <- mSetObj$dataSet$cls <- meta.cols[, 1]
  names(mSetObj$dataSet$meta.types)      <- colnames(meta.cols)
  names(mSetObj$dataSet$types.cls.lbl)   <- colnames(meta.cols)
  mSetObj$dataSet$type.cls.lbl <- class(meta.cols[, 1])

  # save a copy for reproducible analysis
  mSetObj$dataSet$cls_orig <- mSetObj$dataSet$orig.cls;

  return(.set.mSet(mSetObj))
}


#' Read.TextDataTs
#' @description Read.TextDataTs is used to read metabolomics data for co-vairiate analysis
#' @param mSetObj metaboanalyst object, initialized by InitDataObjects("pktable", "mf", FALSE)
#' @param filePath file path of data
#' @param format format of data table, can be "rowu" or "colu"
#' @export
Read.TextDataTs <- function(mSetObj=NA, filePath, format="rowu"){
  mSetObj <- .get.mSet(mSetObj);
  
  mSetObj$dataSet$format <- format;
  
  dat <- .readDataTable(filePath);
  
  if(!is.data.frame(dat) || nrow(dat) == 0 || ncol(dat) <= 1){
    AddErrMsg("Data format error. Failed to read in the data!");
    AddErrMsg("Make sure the data table is saved as comma separated values (.csv) format!");
    AddErrMsg("Please also check the followings: ");
    AddErrMsg("Either sample or feature names must in UTF-8 encoding; Latin, Greek letters are not allowed.");
    AddErrMsg("We recommend to use a combination of English letters, underscore, and numbers for naming purpose.");
    AddErrMsg("Make sure sample names and feature (peak, compound) names are unique.");
    AddErrMsg("Missing values should be blank or NA without quote.");
    AddErrMsg("Make sure the file delimeters are commas.");

    # now try to extract something for viewing
    tryCatch({
        fileConn <- file(filePath, encoding = "UTF-8");
        text <- readLines(fileConn, n=100); # max 100 lines
        write.csv(text, file="raw_dataview.csv");
    },
    error = function(e) return(e),
    finally = {
        close(fileConn)
    });

    return(0);
  }
  
  # save a table output at the earliest time for viewing
  row.num <- nrow(dat);
  col.num <- ncol(dat);
  if(row.num > 100){
      row.num <- 100;
  }
  if(col.num > 10){
      col.num <- 10;
  }
  write.csv(dat[1:row.num, 1:col.num], file="raw_dataview.csv");

  msg <- NULL;
  
  # two factor time series data
  if(substring(format,1,3)=="row"){ # sample in row
    msg<-c(msg, "Samples are in rows and features in columns");
    smpl.nms <-dat[,1];
    all.nms <- colnames(dat);
    #facA.lbl <- all.nms[2];
    #cls.lbl <- facA <- dat[,2]; # default assign facA to cls.lbl in order for one-factor analysis
    #facB.lbl <- all.nms[3];
    #facB <- dat[,3];
    conc <- dat[,-1]; #dat[,-c(1:3)];
    var.nms <- colnames(conc);
  }else{ # sample in col
    msg<-c(msg, "Samples are in columns and features in rows.");
    all.nms <- dat[,1];
    conc<-t(dat[,-1]);
    var.nms <- dat[,1];
    smpl.nms <- rownames(conc);
  }
  
  
  empty.inx <- is.na(var.nms) | var.nms == "";
  if(sum(empty.inx) > 0){
    msg <- c(msg, paste("<font color=\"red\">", sum(empty.inx), "empty features</font> were detected and excluded from your data."));
    var.nms <- var.nms[!empty.inx];
    conc <- conc[,!empty.inx];
  }
  
  if(length(unique(var.nms))!=length(var.nms)){
    merged <- FALSE;
    if(exists("ov_merge_duplicate_features")){
      tmp <- t(conc);
      rownames(tmp) <- var.nms;
      dres <- ov_merge_duplicate_features(tmp);
      if(!is.null(dres$data)){
        conc <- t(dres$data);
        var.nms <- rownames(dres$data);
        msg <- c(msg, dres$msg);
        merged <- TRUE;
      }
    }
    if(!merged){
      dup.nm <- paste(var.nms[duplicated(var.nms)], collapse=" ");
      AddErrMsg("Duplicate feature names are not allowed!");
      AddErrMsg(dup.nm);
      return(0);
    }
  }
  
  if(sum(is.na(iconv(smpl.nms)))>0){
    na.inx <- is.na(iconv(smpl.nms));
    nms <- paste(smpl.nms[na.inx], collapse="; ");
    AddErrMsg(paste("No special letters (i.e. Latin, Greek) are allowed in sample names!", nms, collapse=" "));
    return(0);
  }
  
  if(sum(is.na(iconv(var.nms)))>0){
    na.inx <- is.na(iconv(var.nms));
    nms <- paste(var.nms[na.inx], collapse="; ");
    AddErrMsg(paste("No special letters (i.e. Latin, Greek) are allowed in feature names!", nms, collapse=" "));
    return(0);
  }
  
  #url.smp.nms <- CleanNames(smpl.nms);
  # now use clean names for all, as spaces causes a lot of issues
  smpl.nms <- url.smp.nms <- CleanNames(smpl.nms);

  names(url.smp.nms) <- smpl.nms;
  
  url.var.nms <- CleanNames(var.nms); # allow space, comma and period
  names(url.var.nms) <- var.nms;
  
  rownames(conc) <- smpl.nms;
  colnames(conc) <- var.nms;
  
  mSetObj$dataSet$url.var.nms <- url.var.nms;
  mSetObj$dataSet$url.smp.nms <- url.smp.nms;
  
  ov_qs_save(conc, file="data_orig.qs");
  ov_qs_save(conc, file="data_orig_0.qs");
  mSetObj$msgSet$read.msg <- c(msg, paste("The uploaded data file contains ", nrow(conc),
                                          " (samples) by ", ncol(conc), " (", tolower(GetVariableLabel(mSetObj$dataSet$type)), ") data matrix.", sep=""));
  
  return(.set.mSet(mSetObj));
}

GetMetaByCol <- function(mSetObj=NA, metaname){
  mSetObj <- .get.mSet(mSetObj);
  metaData <- mSetObj$dataSet$meta.info;
  return(metaData[,metaname]);
}

UpdateMetaData <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if(!exists('meta.nm.vec')){
    sel.meta.vecs <- mSetObj$dataSet$orig.meta.info
  }else{
    sel.meta.vecs <- mSetObj$dataSet$orig.meta.info[, meta.nm.vec]
  }
  mSetObj$dataSet$meta.info <- sel.meta.vecs;
  return(.set.mSet(mSetObj))
}

RemoveSelectedMeta <- function(mSetObj=NA, meta){
  # save.image("rem.RData");
  mSetObj <- .get.mSet(mSetObj);

  inx <- which(colnames(mSetObj$dataSet$meta.info) == meta);
  mSetObj$dataSet$meta.info <- mSetObj$dataSet$meta.info[, -inx];
  inx1 <- which(names(mSetObj$dataSet$meta.types) == meta);
  mSetObj$dataSet$meta.types <- mSetObj$dataSet$meta.types[-inx1];
  inx2 <- which(names(mSetObj$dataSet$meta.status) == meta);
  mSetObj$dataSet$meta.status <- mSetObj$dataSet$meta.status[-inx2];
  inx3 <- which(names(mSetObj$dataSet$types.cls.lbl) == meta);
  mSetObj$dataSet$types.cls.lbl <- mSetObj$dataSet$types.cls.lbl[-inx3];
  return(.set.mSet(mSetObj))
}

# sanity check performed after clicking on proceed button on sanity check page, for multifac module
#' SanityCheckMeta#'
#' @param mSetObj metaboanalyst object
#' @param init can be 0 or 1
#' @export
SanityCheckMeta <- function(mSetObj=NA, init = 1){

  msg <- NULL;
  mSetObj <- .get.mSet(mSetObj);

  meta.info  <- mSetObj$dataSet$meta.info
 
  cls.lbl <- meta.info[,1]
  cls.num <- length(levels(cls.lbl));
  msg <- c(msg, paste0("A total of ", length(colnames(mSetObj$dataSet$meta.info)), " metadata factors were detected: ", paste0(colnames(mSetObj$dataSet$meta.info), collapse=", "), "."));
  msg <- c(msg, paste0("The primary metadata factor is: ", colnames(mSetObj$dataSet$meta.info)[1], ", which contains ", cls.num, " groups."));

  check.inx <-apply(meta.info , 2, function(x){ ( sum(is.na(x))/length(x) + sum(x=="NA", na.rm=TRUE)/length(x) + sum(x=="", na.rm=TRUE)/length(x) ) >0});

  if(sum(check.inx)>0){
    if(init == 0){
      mSetObj$dataSet$meta.info <- meta.info[,!check.inx]
    }else{
      mSetObj$dataSet$meta.status[check.inx] = "<font color='red'>Missing values</font>";
    }
    msg <- c(msg, paste0( "<b>",paste0(colnames(meta.info)[check.inx], collapse=", "),"</b>", " meta-data factors have missing values."));
  }

  if(!is.null(mSetObj$msgSet$qc.replace.msg)){
    msg <- c(msg,mSetObj$msgSet$qc.replace.msg);
  }
  cls.vec <- vector()
  lowrep.vec <- vector()
  toolow.vec <- vector();
  for(i in 1:ncol(meta.info)){
      cls.lbl <- meta.info[,i];
      qb.inx <- tolower(cls.lbl) %in% c("qc", "blank");
      if(sum(qb.inx) > 0){
        cls.Clean <- as.factor(as.character(cls.lbl[!qb.inx])); # make sure drop level
      } else {
        cls.Clean <- cls.lbl;
      }
      meta.name <- colnames(meta.info)[i]
      min.grp.size <- min(table(cls.Clean));
      cls.num <- length(levels(cls.Clean));


    # checking if too many groups but a few samples in each group
      if(cls.num/min.grp.size > 3 && !tolower(meta.name) %in% c("subject", "time")){
        mSetObj$dataSet$small.smpl.size <- 1;
        if(init == 1){
           isNum <- grepl("^-?[0-9.]+$", cls.Clean);
           if(all(isNum)){
             mSetObj$dataSet$meta.types[i] = "cont";
             cls.vec <- c(cls.vec, meta.name)
           }else{
             if(!check.inx[i]){
             toolow.vec <- c(toolow.vec, meta.name)
             }
           }
        }
      } else if(min.grp.size < 3 | cls.num < 2){
        if(init == 1){
           isNum <- grepl("^-?[0-9.]+$", cls.Clean);
           if(all(isNum)){
             mSetObj$dataSet$meta.types[i] = "cont";
             cls.vec <- c(cls.vec, meta.name)
           }else{
             if(!check.inx[i] && !meta.name %in% toolow.vec){
             lowrep.vec <- c(lowrep.vec, meta.name)
             }
           }
        }
      }
    if(mSetObj$dataSet$design.type %in% c("time", "time0")){
    if (tolower(meta.name) %in% c("subject", "time")) {
      mSetObj$dataSet$meta.types[i] <- "disc";
    }
  }

    
  }
  
  if(length(cls.vec) > 0){
    if(init == 0){
        mSetObj$dataSet$meta.info <- meta.info[,which(!colnames(meta.info) %in% cls.vec)]
    }else if(init == 1){
        msg <- c(msg, paste0( "<b>",paste0(cls.vec, collapse=", "),"</b>", " meta-data factors are assigned to be continuous and remaining are categorical."));
        msg <- c(msg, "For categorical metadata, at least <b>two</b> groups with <b>three replicates</b> per group are required.");
        msg <- c(msg, "Please double check if these auto-assigned metadata types are correct.");
        #msg <- c(msg, "You can manually update the metadata using the table below.");
    }
  }


  if(length(toolow.vec)>0 && init == 1){
    msg <- c(msg, paste0( "<b>",paste0(toolow.vec, collapse=", "),"</b>", " meta-data factors have too many groups with low replicates (less than 3) per group."));
  }

  if(length(lowrep.vec)>0 && init == 1){
    msg <- c(msg, paste0( "<b>",paste0(lowrep.vec, collapse=", "),"</b>", " meta-data factors have some groups with low replicates (less than 3) per group."));
  }

  if(init == 1){
    mSetObj$msgSet$metacheck.msg <- msg;
  }
  return(.set.mSet(mSetObj));
}

ContainsMetaPlaceholder <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);

  if(!is.null(mSetObj$msgSet$qc.replace.msg)){
    return(1);
  }else{
    return(0);
  }
}


#' SetDataTypeOfMeta
#' @param mSetObj metaboanalyst object
#' @export
SetDataTypeOfMeta <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  meta.info  <- mSetObj$dataSet$meta.info
  for(i in 1:ncol(meta.info)){
    metaNm <- colnames(meta.info)[i];
    if(mSetObj$dataSet$meta.types[metaNm] == "cont"){
        meta.info[,i] = as.numeric(as.character(meta.info[,i] ));
    }
  }
  mSetObj$dataSet$meta.info <- meta.info
  ov_qs_save(meta.info, file = "info4batch.qs")
  return(.set.mSet(mSetObj));
}

UpdateMetaColName <- function(mSetObj=NA, oldName, newName){
  mSetObj <- .get.mSet(mSetObj);
  meta.info  <- mSetObj$dataSet$meta.info
  inx <- which(colnames(meta.info) == oldName);
  mSetObj$dataSet$meta.types <- mSetObj$dataSet$meta.types[colnames(meta.info)]
  mSetObj$dataSet$meta.status <- mSetObj$dataSet$meta.status[colnames(meta.info)]
  mSetObj$dataSet$types.cls.lbl <- mSetObj$dataSet$types.cls.lbl[colnames(meta.info)]
  colnames(meta.info)[inx] <- newName
  names(mSetObj$dataSet$meta.types)[inx] <- newName
  names(mSetObj$dataSet$meta.status)[inx] <- newName
  names(mSetObj$dataSet$types.cls.lbl)[inx] <- newName
  mSetObj$dataSet$meta.info <- meta.info
  return(.set.mSet(mSetObj));

}

UpdateMetaLevels <- function(mSetObj=NA,metaNm){
  mSetObj <- .get.mSet(mSetObj);
  if(exists("meta.lvls")){ 
      meta.info  <- mSetObj$dataSet$meta.info
      sel.meta <- meta.info[, metaNm]
      levels(sel.meta) <- meta.lvls
      meta.info <- cbind(meta.info, sel.meta);
      nms.vec <- colnames(meta.info)
      nms.vec[length(nms.vec)] <- metaNm
      nms.vec <- make.unique(nms.vec)
      colnames(meta.info) <- nms.vec
      new.nm <- colnames(meta.info)[length(nms.vec)]

     inx1 <- which(names(mSetObj$dataSet$meta.types) == metaNm);
     mSetObj$dataSet$meta.types <- c(mSetObj$dataSet$meta.types, mSetObj$dataSet$meta.types[inx1])
     names(mSetObj$dataSet$meta.types)[length(nms.vec)] <- new.nm

     
     inx2 <- which(names(mSetObj$dataSet$meta.status) == metaNm);
     mSetObj$dataSet$meta.status <- c(mSetObj$dataSet$meta.status, mSetObj$dataSet$meta.status[inx2])
     names(mSetObj$dataSet$meta.status)[length(nms.vec)] <- new.nm


     inx3 <- which(names(mSetObj$dataSet$types.cls.lbl) == metaNm);
     mSetObj$dataSet$types.cls.lbl <- c(mSetObj$dataSet$types.cls.lbl, mSetObj$dataSet$types.cls.lbl[inx3]);
     names(mSetObj$dataSet$types.cls.lbl)[length(nms.vec)] <- new.nm

      mSetObj$dataSet$meta.info <- meta.info;
  }
  return(.set.mSet(mSetObj));
}

GetMetaDataGroups <- function(){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$dataSet$meta.info)
}

UpdateMetaType <-function(mSetObj=NA, metadata="NA", type="disc"){
  mSetObj <- .get.mSet(mSetObj);
  mSetObj$dataSet$meta.types[metadata] = type;
  return(.set.mSet(mSetObj));
}

GetMetaTypes <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(unname(mSetObj$dataSet$meta.types));
}

SetMetaTypes <- function(mSetObj=NA, metaTypes.vec){
  mSetObj <- .get.mSet(mSetObj);
  names(metaTypes.vec) <- colnames(mSetObj$dataSet$meta.info)
  mSetObj$dataSet$meta.types <- metaTypes.vec;
  return(.set.mSet(mSetObj));
}

UpdateMetaOrder <- function(mSetObj=NA, metaName){
  mSetObj <- .get.mSet(mSetObj);
  if(exists('meta.ord.vec')){
    metadata <- mSetObj$dataSet$meta.info[,metaName];
    mSetObj$dataSet$meta.info[,metaName] <- factor(as.character(metadata), levels=meta.ord.vec)
  }
    return(.set.mSet(mSetObj));
}

GetUniqueMetaNames <-function(mSetObj=NA, metadata){
  mSetObj <- .get.mSet(mSetObj);
  #save.image("unique.RData");
  data.type <- mSetObj[["dataSet"]][["meta.types"]][metadata];
  
  if(is.null(data.type) || data.type == "cont"){
    return("NA");
  } else {
    return(levels(mSetObj$dataSet$meta.info[,metadata]));
  }
}


#' Indices of QC / BLANK samples within a factor
#' @description In untargeted LC-MS these are process-control injections, not study
#'   samples: BLANK measures background and QC measures analytical drift. They belong
#'   in processing (blank subtraction, drift correction) and in the data OVERVIEW, but
#'   never in a comparison -- a QC level entering a model is analysed as if it were a
#'   biological condition, which is how a PLS-DA ends up classifying "QC" as a third
#'   group. Matched on the exact level label (case- and whitespace-insensitive), not on
#'   a substring of the sample name: sample-name sniffing is what makes the existing
#'   batch_effect_utils QC detection inconsistent (prefix at one call site, grepl at
#'   another), and a substring rule would also swallow a real group like "QC_treated".
#' @param x a factor or character vector of level labels
#' @return integer indices of control samples (possibly empty)
.ov.control.sample.idx <- function(x) {
  if (is.null(x)) return(integer(0));
  lab <- toupper(trimws(as.character(x)));
  which(lab %in% c("QC", "BLANK"));
}

SetSelectedMetaInfo <- function(dataName="", meta0, meta1, block1){
  # print(c("SetSelectedMetaInfo",meta0,meta1))
  mSetObj <- .get.mSet(mSetObj);
  meta.info <- mSetObj$dataSet$meta.info
  if(meta0 == "NA"){
    return(0)
  }else{
    rmidx <- which(meta.info[, meta0]=="NA" | is.na(meta.info[, meta0]))
    # Drop QC / BLANK from the COMPARISON set, reusing the same rmidx path that
    # already removes samples with missing metadata. This function gates statistics,
    # clustering and classification; the overview plots read the full dataset and so
    # still show the controls, and processing-stage use (blank subtraction, QC-based
    # drift correction) runs earlier and is untouched.
    #
    # Guarded: if removing them would leave fewer than two groups the removal is
    # skipped, so a dataset whose only levels ARE controls still analyses rather than
    # failing with an empty class vector.
    ctrlidx <- .ov.control.sample.idx(meta.info[, meta0]);
    if (length(ctrlidx) > 0) {
      keep.lab <- as.character(meta.info[, meta0])[-unique(c(rmidx, ctrlidx))];
      if (length(unique(keep.lab)) >= 2) {
        rmidx <- unique(c(rmidx, ctrlidx));
      }
    }
    if(meta1 != "NA"){
      rmidx <- c(rmidx,which(meta.info[, meta1]=="NA") | is.na(meta.info[, meta1]))
    }
    if(length(rmidx)>0){
      meta <- meta.info[-rmidx,]
      for(col in 1:ncol(meta)){
        meta[,col]<- droplevels(meta[,col])
      }
     mSetObj$analSet$rmidx <- rmidx;
    }else{
      meta <- meta.info
    }
    cls <- meta[, meta0];
    if(block1 != "NA"){
      block <- meta[, block1];
    }
    if(meta1 != "NA"){
       cls <- interaction(meta[, c(meta0, meta1)], sep = "_", lex.order = TRUE);
    }

if(length(levels(cls))>length(unique(cls))){
  cls <- droplevels(cls)
}
mSetObj$analSet$combFac <- cls;
mSetObj$analSet$combFacdf <- meta;
 .set.mSet(mSetObj);
    return(levels(cls))
  }
}
 

#'Plot compound summary for multi-linear regression tool
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param cmpdNm Input the name of the compound to plot
#'@param format Input the format of the image to create
#'@param dpi Input the dpi of the image to create
#'@param width Input the width of the image to create
#'@param meta Input the metadata to visualize
#'@param meta2 Input the name of a second metadata variable for faceting or coloring. Optional.
#'@param version version
#'@author Jessica Ewald\email{jessica.ewald@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
PlotMultiFacCmpdSummary <- function(mSetObj=NA, cmpdNm, meta,meta2, version, format="png", dpi=default.dpi, width=NA){
  mSetObj <- .get.mSet(mSetObj);
  
  if(.on.public.web){
    load_ggplot()
  }
  
  if(is.na(width)){
    w <- 7.5;
  }else{
    w <- width;
  }
  
  meta.info <- mSetObj$dataSet$meta.info
  sel.cls <- meta.info[,meta]
  cls.type <- unname(mSetObj$dataSet$meta.types[meta])
  xlab = meta;
  h <- 6;
  imgName <- mSetObj$dataSet$url.var.nms[cmpdNm];
  imgName <- paste(imgName, "_", meta, "_", version, "_summary_dpi", dpi, ".", format, sep="");
  
  df.norm <- data.frame(value=mSetObj$dataSet$norm[, cmpdNm], name = sel.cls)
  
  col <- unique(GetColorSchema(sel.cls));
  
  Cairo::Cairo(file = imgName, unit="in", dpi=dpi, width=w, height=h, type=format, bg="white");
  if(cls.type == "disc"){
    p <- ggplot2::ggplot(df.norm, aes(x=name, y=value, fill=name)) + geom_boxplot(outlier.shape = NA, outlier.colour=NA) + theme_bw() + geom_jitter(size=1) 
    p <- p + scale_fill_manual(values=col) + theme(axis.text.x = element_text(angle=90, hjust=1))
    p <- p + ggtitle(cmpdNm) + theme(plot.title = element_text(size = 11, hjust=0.5, face = "bold")) + ylab("Abundance") + xlab(meta)
    p <- p + theme(panel.grid.minor = element_blank(), panel.grid.major = element_blank()) # remove gridlines
    p <- p + theme(plot.margin = margin(t=0.15, r=0.25, b=0.15, l=0.25, "cm"), axis.text = element_text(size=10)) 
  }else{
    p <- ggplot2::ggplot(df.norm, aes(x=name, y=value)) 
    p <- p + geom_point(size=2) + theme_bw()  + geom_smooth(method=lm,se=T)     
    p <- p + theme(axis.text.x = element_text(angle=90, hjust=1)) + guides(size="none")
    p <- p + ggtitle(cmpdNm) + theme(plot.title = element_text(size = 11, hjust=0.5, face = "bold")) + ylab("Abundance") + xlab(meta)
    p <- p + theme(panel.grid.minor = element_blank(), panel.grid.major = element_blank()) # remove gridlines
    p <- p + theme(plot.margin = margin(t=0.15, r=0.25, b=0.15, l=0.25, "cm"), axis.text = element_text(size=10)) 
  }
  print(p)
  dev.off()

  if(.on.public.web){
    return(imgName);
  }else{
    return(.set.mSet(mSetObj));
  }
}

