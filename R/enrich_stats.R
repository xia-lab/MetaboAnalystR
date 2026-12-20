### Various enrichment analysis algorithms
### Jeff Xia \email{jeff.xia@mcgill.ca}
### McGill University, Canada
### License: MIT

# The "significant" top fraction of a ranked list for the permutation-based method. With a
# real per-compound score (Setup.CmpdRankScore) the fraction is taken by |score| — the
# largest changes in EITHER direction, as mummichog picks its significant peaks by
# significance regardless of direction; a signed fold change must not be read as
# "positive first". Without a score, the submitted order is the rank (first = most
# significant). Returns the ordered vector; the caller cuts it.
.rank.for.top.fraction <- function(vec, rank.score.map){
  if(is.null(rank.score.map)) return(vec);
  sc <- rank.score.map[vec];
  sc[!is.finite(sc)] <- -Inf;   # unscored compounds sort last
  vec[order(-abs(sc))];
}

# Which compounds of a COMPLETE ranked list are the "hits" tested for over-representation
# against the whole list (the permutation-based method's "significant" set). `spec` is what
# SetRankedListCutoff stored (mSetObj$paramSet$ranked.cutoff), or NULL when it was never set:
# then the top `default.frac` of the list, which is what the method always did.
#   by = "top"   the top `value` share (a fraction, 0 < value <= 1), ordered by |score| when the
#                list carries a score and by the submitted order when it does not;
#   by = "score" the compounds whose |score| `dir` `value` (dir ">=" or "<="). A p-value list is
#                stored as -log10(p) (Setup.CmpdRankScore), so for score.type "p" the comparison
#                is made on the p-value itself -- what the user typed -- not on its log.
# Returns list(ok, msg) when nothing can be tested, else list(ok = TRUE, hits, by, cutoff, dir,
# n.hits, n.list). The comparison has a relative tolerance of 1e-9: -log10 and back is not
# exact, and a p of exactly 0.05 must stay a hit of "p <= 0.05".
.ranked.list.hits <- function(vec, rank.score.map, score.type, spec, default.frac = 0.10){
  n <- length(vec);
  by <- if(is.null(spec)) "top" else spec$by;
  if(by == "score"){
    if(is.null(rank.score.map)){
      return(list(ok = FALSE, msg = paste0("Your list has no scores, so a score cutoff cannot be applied. ",
                                           "Choose the top percentage instead, or give each compound a score.")));
    }
    is.p <- identical(score.type, "p");
    sc <- as.numeric(rank.score.map[vec]);
    val <- if(is.p) 10^(-sc) else abs(sc);
    dir <- spec$dir;
    cutoff <- spec$value;
    pass <- is.finite(val) & (if(dir == ">=") val >= cutoff * (1 - 1e-9) else val <= cutoff * (1 + 1e-9));
    hits <- unique(vec[pass]);
    if(length(hits) == 0){
      return(list(ok = FALSE, msg = paste0("No compound has |score| ", dir, " ", format(cutoff, digits = 6, trim = TRUE),
                                           " among the ", n, " compounds of your list. Change the cutoff or its direction.")));
    }
    return(list(ok = TRUE, hits = hits, by = "score", cutoff = cutoff, dir = dir, n.hits = length(hits), n.list = n));
  }
  frac <- if(is.null(spec)) default.frac else spec$value;
  sig.n <- floor(n * frac + 1e-9);
  sig.n <- max(1, min(sig.n, n));
  hits <- unique(.rank.for.top.fraction(vec, rank.score.map)[seq_len(sig.n)]);
  list(ok = TRUE, hits = hits, by = "top", cutoff = frac, dir = NA_character_, n.hits = length(hits), n.list = n);
}

# What was tested, in words (the result page, the report): "the top 10% (8) of your 82
# compounds against all 82" / "the 12 compounds with |score| >= 1 of your 82 against all 82".
.ranked.list.cutoff.clause <- function(used){
  if(identical(used$by, "score")){
    paste0("the ", used$n.hits, if(used$n.hits == 1) " compound" else " compounds", " with |score| ", used$dir, " ",
           format(used$cutoff, digits = 6, trim = TRUE), " of your ", used$n.list, " against all ", used$n.list);
  }else{
    paste0("the top ", format(round(used$cutoff * 100, 2), trim = TRUE), "% (", used$n.hits, ") of your ",
           used$n.list, " compounds against all ", used$n.list);
  }
}

#'Over-representation analysis using hypergeometric tests
#'@description Over-representation analysis using hypergeometric tests
#'The probability is calculated from obtaining equal or higher number
#'of hits using 1-phyper. Since phyper is a cumulative probability,
#'to get P(X>=hit.num) => P(X>(hit.num-1))
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param method "hyperg" (default) or "fisher": over-representation test on a
#'significant-hits list. "mummi_like" (permutation-based) or "gsea_like" (preranked
#'GSEA): both need a COMPLETE ranked compound list. For "gsea_like", ranking comes
#'from Setup.CmpdRankScore (a real numeric score per compound -- fold change,
#'signed p-value, etc) when one has been provided; otherwise it falls back to the
#'submitted order (first-listed = most significant), same two input options
#'PeakUploadView.xhtml already offers for the peak-based module ("1 column,
#'ranked by ..." vs "3 columns" with real p-value/t-score). See CalculateOraScore's
#'matching branches in enrich_path_stats.R, which this mirrors for metabolite sets
#'instead of KEGG pathway topology (no Impact/topology column here).
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
CalculateHyperScore <- function(mSetObj=NA, method="hyperg"){
  
  mSetObj <- .get.mSet(mSetObj);

  # --- 1. Prepare Query ---
  rank.score.map <- NULL;
  if(mSetObj$analSet$type=="msetssp"){
    # ssp.cmpd contains selected compound names (HMDB names from ssp.mat column 1)
    # These are in the same format as nm.map$hmdb used for other ORA modes
    ora.vec <- mSetObj$dataSet$ssp.cmpd;
  }else{
    nm.map <- GetFinalNameMap(mSetObj);
    valid.inx <- !(is.na(nm.map$hmdb)| duplicated(nm.map$hmdb));
    ora.vec <- nm.map$hmdb[valid.inx];

    # Optional real-valued rank score (Setup.CmpdRankScore), aligned to the SAME
    # valid.inx mask used for ora.vec above -- i.e. one entry per name in ora.vec,
    # by name (not position), so it survives any later filtering of ora.vec/
    # ora.vec.filtered regardless of how many more subsetting steps happen below.
    if(!is.null(mSetObj$dataSet$cmpd.rank.score) &&
       length(mSetObj$dataSet$cmpd.rank.score) == length(mSetObj$dataSet$cmpd)){
      rank.score.map <- mSetObj$dataSet$cmpd.rank.score[valid.inx];
      names(rank.score.map) <- ora.vec;
    }
  }

  q.size <- length(ora.vec);
  if(all(is.na(ora.vec)) || q.size==0) {
    AddErrMsg("No valid HMDB compound names found!");
    return(0);
  }
  
  # --- 2. Handle KEGG API ---
  if(!.on.public.web & grepl("kegg", mSetObj$analSet$msetlibname)){
    mSetObj$api$oraVec <- ora.vec;
    if(mSetObj$api$filter){
      mSetObj$api$filterData <- mSetObj$dataSet$metabo.filter.kegg
      toSend <- list(mSet = mSetObj, libNm = mSetObj$api$libname, filter = mSetObj$api$filter,
                     oraVec = mSetObj$api$oraVec, filterData = mSetObj$api$filterData,
                     excludeNum = mSetObj$api$excludeNum)
    }else{
      toSend <- list(mSet = mSetObj,libNm = mSetObj$api$libname, 
                     filter = mSetObj$api$filter, oraVec = mSetObj$api$oraVec, excludeNum = mSetObj$api$excludeNum)
    }
    saveRDS(toSend, "tosend.rds")
    return(my.hyperscore.kegg());
  }
  
  # --- 3. Load Library (Memory Safe) ---
  req.lib.name <- mSetObj$analSet$msetlibname
  
  need_reload <- !exists("current.msetlib", envir = .GlobalEnv) || 
                 !exists("current.msetlib.name", envir = .GlobalEnv) || 
                 get("current.msetlib.name", envir = .GlobalEnv) != req.lib.name
  
  if(need_reload){
    if(exists("current.msetlib", envir = .GlobalEnv)){ rm(current.msetlib, envir = .GlobalEnv) }
    gc() 
    
    # Load from disk (which Step 1 repaired)
    loaded_lib <- ov_qs_read("current.msetlib.qs");
    assign("current.msetlib", loaded_lib, envir = .GlobalEnv)
    assign("current.msetlib.name", req.lib.name, envir = .GlobalEnv)
  }
  
  current.msetlib <- get("current.msetlib", envir = .GlobalEnv)
  current.mset <- current.msetlib$member;
  
  # --- 4. Filter Sets ---
  if(mSetObj$dataSet$use.metabo.filter && !is.null(mSetObj$dataSet$metabo.filter.hmdb)){
    current.mset <- lapply(current.mset, function(x){x[x %in% mSetObj$dataSet$metabo.filter.hmdb]})
    mSetObj$dataSet$filtered.mset <- current.mset;
  }

  set.size <- length(current.mset);
  if(set.size <= 1){
    AddErrMsg("Cannot perform enrichment analysis on a single metabolite set! Please re-run the library selection step.");
    return(0);
  }
  
  # --- 5. Stats ---
  my.univ <- unique(unlist(current.mset, use.names=FALSE));
  if(!is.null(mSetObj$dataSet$metabo.filter.hmdb)){
    my.univ <- unique(mSetObj$dataSet$metabo.filter.hmdb);
  }
  uniq.count <- length(my.univ);
  
  ora.vec.filtered <- ora.vec[ora.vec %in% my.univ];
  q.size <- length(ora.vec.filtered);
  
  hits <- lapply(current.mset, function(x){x[x %in% ora.vec.filtered]});  
  hit.num <- unlist(lapply(hits, length), use.names = FALSE);
  
  if(sum(hit.num > 0) == 0){
    AddErrMsg("No match was found to the selected metabolite set library!");
    return(0);
  }
  
  set.num <- unlist(lapply(current.mset, length), use.names = FALSE);
  
  res.mat <- matrix(NA, nrow=set.size, ncol=6);
  rownames(res.mat) <- names(current.mset);
  colnames(res.mat) <- c("total", "expected", "hits", "Raw p", "Holm p", "FDR");

  res.mat[,1] <- set.num
  res.mat[,2] <- q.size * (set.num / uniq.count)
  res.mat[,3] <- hit.num

  # what a ranked-list cutoff selected is recorded by the permutation-based method only
  mSetObj$analSet$ranked.cutoff.used <- NULL;

  if(method == "fisher"){
    res.mat[,4] <- GetFisherPvalue(hit.num, q.size, set.num, uniq.count);
    mSetObj$msgSet$rich.msg <- "The selected metabolite set enrichment method is `Fisher's exact test`.";
  } else if(method == "mummi_like"){
    # Permutation-based, mirroring CalculateOraScore's "mummi_like" branch in
    # enrich_path_stats.R (pathway topology) -- adapted for metabolite sets, which
    # have no Impact/topology column. As with that branch (and per the confirmed
    # design principle that ranked-list methods use the submitted list itself as
    # the background universe, not the full library), the hypergeometric universe
    # here is q.size (the measured/ranked list size), not uniq.count (the full
    # library, which only classical hyperg/fisher above use).
    cut <- .ranked.list.hits(ora.vec.filtered, rank.score.map, mSetObj$dataSet$cmpd.rank.score.type,
                             mSetObj$paramSet$ranked.cutoff);
    if(!cut$ok){
      AddErrMsg(cut$msg);
      return(0);
    }
    sig.vec <- cut$hits;
    sig.n <- length(sig.vec);

    measured.set.num <- unlist(lapply(current.mset, function(x){length(intersect(x, ora.vec.filtered))}), use.names=FALSE);
    obs.hits <- unlist(lapply(current.mset, function(x){length(intersect(x, sig.vec))}), use.names=FALSE);

    res.mat[,2] <- sig.n * (measured.set.num / max(1, q.size));
    res.mat[,3] <- obs.hits;

    obs.p <- rep(1, length(current.mset));
    valid.inx <- which(measured.set.num > 0 & q.size > 0);
    if(length(valid.inx) > 0){
      obs.p[valid.inx] <- phyper(obs.hits[valid.inx]-1, measured.set.num[valid.inx], q.size-measured.set.num[valid.inx], sig.n, lower.tail=FALSE);
    }

    # The permutation p-value is the share of random draws of sig.n compounds from the list that hit the set at least as
    # often, and the hit count of such a draw is hypergeometric: that share IS obs.p. It used to be estimated from 100
    # permutations, which put a floor of 1/101 under every p-value: on the shipped ranked list the TCA cycle (exact p 9e-7)
    # read 0.0099, and no set could pass FDR 0.05. The exact value is the limit of the permutations, with no noise and no floor.
    res.mat[,4] <- obs.p;

    hit.num <- obs.hits;
    hits <- lapply(current.mset, function(x){intersect(x, sig.vec)});
    mSetObj$analSet$ranked.cutoff.used <- c(cut[c("by", "cutoff", "dir", "n.hits", "n.list", "hits")],
                                            list(clause = .ranked.list.cutoff.clause(cut)));
    mSetObj$msgSet$rich.msg <- paste0(
      "The selected metabolite set enrichment method is `Permutation-based (Mummichog-inspired)`.\n\n",
      "- Significant-feature cutoff: ",
      if(cut$by == "score") paste0("`|score| ", cut$dir, " ", format(cut$cutoff, digits = 6, trim = TRUE), "` (",
                                   cut$n.hits, " of ", cut$n.list, " compounds)")
      else paste0("top `", format(round(cut$cutoff * 100, 2), trim = TRUE), "%`",
                  if(!is.null(rank.score.map)) " by |score| (largest change in either direction)" else " by list order"),
      "\n",
      "- P-value: the chance that as many of the set are among the hits when the hits are drawn at random from your list (exact; what permuting the list estimates)"
    );
  } else if(method == "gsea_like"){
    # Preranked GSEA over the COMPLETE submitted list. Two input options, exactly
    # mirroring the peak-based mummichog/GSEA module's "1 column" vs "3 column"
    # upload formats (PeakUploadView.xhtml):
    #  - a real numeric score per compound (Setup.CmpdRankScore -- fold change,
    #    signed p-value, etc, e.g. a vendor differential report) -> real preranked
    #    GSEA, two-tailed ("std") when the scores carry both signs;
    #  - otherwise, submitted order (first-listed = most significant) -> "pos"
    #    one-tailed, since a plain position index has no "opposite direction".
    # "hits"/hit.num above are reused UNCHANGED in both cases -- they already mean
    # "set members present anywhere in the submitted list" for hyperg too, so no
    # separate hit-set definition is needed here the way pathway analysis needed
    # one (mummi_like above uses a different, top-fraction-only hit set; the two
    # branches are independent here, same as in enrich_path_stats.R).
    used.real.score <- FALSE;
    if(!is.null(rank.score.map)){
      ranks <- rank.score.map[ora.vec.filtered];
      ranks <- ranks[is.finite(ranks)];
      ranks <- ranks[!duplicated(names(ranks))];
      used.real.score <- length(ranks) > 0;
    }
    if(!used.real.score){
      ranks <- rev(seq_along(ora.vec.filtered));
      names(ranks) <- ora.vec.filtered;
      ranks <- ranks[!duplicated(names(ranks))];
    }
    score.type <- if(used.real.score && any(ranks < 0)) "std" else "pos";

    if(length(ranks) < 3){
      AddErrMsg("Too few mapped compounds (after removing duplicates) to run GSEA-based enrichment analysis!");
      return(0);
    }

    # Run fgsea in an ISOLATED callr subprocess via run_func_via_microservice -- never
    # call fgsea::fgsea() directly in-process here. See enrich_path_stats.R's
    # "gsea_like" branch for the full explanation: fgsea's BiocParallel backend can
    # fork worker processes, and a fork inside the live Rserve worker can corrupt its
    # open socket to the Java client, breaking every subsequent call on that
    # connection.
    gsea.err <- NULL;
    bridge_in <- paste0(tempdir(), "/mset_gsea_like_", paste0(sample(letters, 6, replace=TRUE), collapse=""), "_in.qs");
    bridge_out <- sub("_in.qs", "_out.qs", bridge_in);
    ov_qs_save(list(pathways=current.mset, ranks=ranks, maxSize=length(ranks),
                    scoreType=score.type, nPermSimple=1000), bridge_in, preset="fast");
    fgsea.res <- tryCatch({
      run_func_via_microservice(
        func = function(bridge_in, bridge_out) {
          require(fgsea);
          input <- ov_qs_read(bridge_in);
          res <- fgsea::fgsea(pathways=input$pathways, stats=input$ranks, minSize=1,
                              maxSize=input$maxSize, eps=0, scoreType=input$scoreType,
                              nPermSimple=input$nPermSimple);
          ov_qs_save(as.data.frame(res), bridge_out, preset="fast");
        },
        args = list(bridge_in=bridge_in, bridge_out=bridge_out),
        timeout_sec = 300
      );
      if(!file.exists(bridge_out)) stop("fgsea subprocess produced no output");
      ov_qs_read(bridge_out);
    }, error=function(e){ gsea.err <<- conditionMessage(e); NULL});
    unlink(c(bridge_in, bridge_out));

    if(is.null(fgsea.res) || nrow(fgsea.res)==0){
      AddErrMsg(paste0("GSEA-based enrichment analysis returned no results",
                        if(!is.null(gsea.err)) paste0(" (", gsea.err, ")") else "", "!"));
      return(0);
    }

    fgsea.res <- as.data.frame(fgsea.res);
    rownames(fgsea.res) <- fgsea.res$pathway;
    fgsea.res <- fgsea.res[names(current.mset), , drop=FALSE];
    # the normalized enrichment score of each set, kept beside the result: the ratio of hits to expected is not a GSEA quantity
    gsea.nes <- stats::setNames(as.numeric(fgsea.res$NES), names(current.mset));

    res.mat[,4] <- fgsea.res$pval;
    mSetObj$msgSet$rich.msg <- paste0(
      "The selected metabolite set enrichment method is `GSEA (preranked)`.\n\n",
      if(used.real.score) "- Ranking: user-provided numeric rank score (fold change / signed p-value / etc)"
      else "- Ranking: submitted list order (first-listed = most significant)"
    );
  } else if(method == "hyperg"){
    res.mat[,4] <- phyper(hit.num - 1, set.num, uniq.count - set.num, q.size, lower.tail = FALSE);
    mSetObj$msgSet$rich.msg <- "The selected metabolite set enrichment method is `Hypergeometric test`.";
  } else {
    AddErrMsg(paste0("Unknown metabolite set enrichment method: ", method));
    return(0);
  }
  res.mat[,5] <- p.adjust(res.mat[,4], "holm");
  res.mat[,6] <- p.adjust(res.mat[,4], "fdr");
  
  res.mat <- res.mat[hit.num > 0, , drop=FALSE];
  ord.inx <- order(res.mat[,4]);
  mSetObj$analSet$ora.mat <- signif(res.mat[ord.inx, , drop=FALSE], 3);
  mSetObj$analSet$ora.hits <- hits;
  mSetObj$analSet$ora.nes <- if(method == "gsea_like") gsea.nes[rownames(res.mat)] else NULL;

  fast.write.csv(mSetObj$analSet$ora.mat, file="msea_ora_result.csv");
  ExportResultMatArrow(mSetObj$analSet$ora.mat, "ora_result");
  # Persist the analSet to the global before invoking the membership
  # companions. Both Export... and PlotORAMembership go through
  # .get.mSet(NA) which fetches the global in .on.public.web mode — if we
  # called them with a local `mSetObj` BEFORE persisting, they would
  # operate on the previous global (no ora.mat yet) and silently no-op.
  # PlotORAMembership additionally calls .set.mSet at its end (returns 1
  # in web mode), so reassigning its return into `mSetObj` would clobber
  # the local list with the integer 1 — the symptom that broke ORA earlier.
  result <- .set.mSet(mSetObj);
  # Pass the object, not NA: on the public web .get.mSet(obj) resolves to the same global
  # just persisted; loaded as a plain package (testthat) .get.mSet(NA) has no global to
  # return and both companions fail on an atomic value.
  ExportOraMembershipJson(mSetObj);
  PlotORAMembership(mSetObj, "mset_membership_0_");
  return(result);
}

#'Rank-based (GSEA) metabolite-set enrichment on a preranked compound list
#'@description The rank-based counterpart to CalculateHyperScore (ORA: needs a
#'significant hit list) and CalculateGlobalTestScore (QEA: needs a per-sample
#'concentration matrix). For a compound list that already carries a per-compound
#'score -- fold change, a signed p-value, etc, e.g. a vendor differential report
#'with no raw per-sample values available -- this runs preranked GSEA (fgsea)
#'against the currently selected metabolite-set library, using every compound
#'in the list rather than only a significant subset. Uses the per-compound score
#'when Setup.CmpdRankScore() supplied one, otherwise the submitted list order
#'(first-listed = most significant). Requires SetCurrentMsetLib() to already have been called, and
#'CrossReferencing(mSetObj, "name") to already have mapped dataSet$cmpd to HMDB
#'names -- the same precondition CalculateHyperScore has. Reports a richer,
#'GSEA-standard table (ES/NES/Leading edge) than CalculateHyperScore's
#'"gsea_like" method, which instead keeps the same 6-column schema hyperg/
#'fisher/mummi_like share so all four can be swapped via one UI control; use
#'whichever output shape the caller needs.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param minSize,maxSize Pathway size bounds, evaluated on member compounds
#'actually present in the ranked list (same convention fgsea itself uses).
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
CalculateGseaScore <- function(mSetObj=NA, minSize=3, maxSize=500){

  mSetObj <- .get.mSet(mSetObj);

  nm.map <- GetFinalNameMap(mSetObj);
  valid.inx <- !(is.na(nm.map$hmdb) | duplicated(nm.map$hmdb));

  # Same two input options as CalculateHyperScore's "gsea_like" branch: a real
  # per-compound score (Setup.CmpdRankScore) when one was supplied, otherwise the
  # submitted list ORDER (first-listed = most significant). The web UI routes every
  # "gsea_like" selection here regardless of which form the ranked list arrived in,
  # so an order-only list must not error out.
  score <- mSetObj$dataSet$cmpd.rank.score;
  used.real.score <- !is.null(score) && length(score) == length(mSetObj$dataSet$cmpd);
  if(used.real.score){
    ranks <- score[valid.inx];
  } else {
    ranks <- rev(seq_len(sum(valid.inx)));
  }
  names(ranks) <- nm.map$hmdb[valid.inx];

  # Drop non-finite scores (e.g. a compound with p==0 -> Inf, or a genuinely
  # missing input value) -- fgsea requires a finite numeric stat per entry, and
  # silently coercing these would let one bad row corrupt the whole ranking.
  finite.inx <- is.finite(ranks);
  if(any(!finite.inx)){
    ranks <- ranks[finite.inx];
  }

  if(length(ranks) < 10){
    AddErrMsg("Too few compounds with both a valid HMDB match and a finite rank score to run GSEA (need at least 10)!");
    return(0);
  }

  if(!exists("current.msetlib", envir = .GlobalEnv)){
    current.msetlib <<- ov_qs_read("current.msetlib.qs");
  }
  current.mset <- current.msetlib$member;

  # Deliberately NOT applying mSetObj$dataSet$use.metabo.filter / metabo.filter.hmdb here
  # (the "reference metabolome" restriction ORA/QEA use to cut their background population
  # down to a platform's measurable compounds). That control answers a question preranked
  # GSEA doesn't have: fgsea::fgsea() already computes each pathway's EFFECTIVE size as the
  # intersection of its members with names(ranks) -- the compounds actually in THIS ranked
  # list -- not the pathway's full library-defined membership, and only that intersection
  # drives the enrichment score, the minSize/maxSize cutoff, and the leading edge. The
  # ranked list the user submitted already IS the complete, correct background universe;
  # additionally filtering current.mset against a separate reference-metabolome list would
  # only ever narrow pathway membership by a second, unrelated criterion, understating a
  # pathway's true (measured) size.

  if(!requireNamespace("fgsea", quietly = TRUE)){
    AddErrMsg("The fgsea package is required for rank-based enrichment but is not installed!");
    return(0);
  }

  # Run fgsea in an ISOLATED callr subprocess via run_func_via_microservice -- never
  # call fgsea::fgsea() directly in-process here. fgsea's BiocParallel backend can
  # fork worker processes, and a fork inside a live Rserve worker can corrupt its open
  # socket to the Java client, breaking every subsequent R call on that connection
  # until the user reconnects. Matches the same pattern CalculateOraScore's /
  # CalculateHyperScore's "gsea_like" branches already use.
  gsea.err <- NULL;
  bridge_in <- paste0(tempdir(), "/cmpd_rank_gsea_", paste0(sample(letters, 6, replace=TRUE), collapse=""), "_in.qs");
  bridge_out <- sub("_in.qs", "_out.qs", bridge_in);
  # Two-tailed ("std") only when the score genuinely carries both directions; a
  # one-signed score (-log10 p, or positional order) has no "down" side, and fgsea
  # warns about exactly that under its default scoreType.
  score.type <- if(used.real.score && any(ranks < 0)) "std" else "pos";
  ov_qs_save(list(pathways=current.mset, ranks=ranks, minSize=minSize, maxSize=maxSize,
                  scoreType=score.type), bridge_in, preset="fast");
  fgseaRes <- tryCatch({
    run_func_via_microservice(
      func = function(bridge_in, bridge_out) {
        require(fgsea);
        input <- ov_qs_read(bridge_in);
        set.seed(123);
        res <- fgsea::fgsea(pathways=input$pathways, stats=input$ranks, minSize=input$minSize,
                            maxSize=input$maxSize, eps=0, scoreType=input$scoreType);
        ov_qs_save(as.data.frame(res), bridge_out, preset="fast");
      },
      args = list(bridge_in=bridge_in, bridge_out=bridge_out),
      timeout_sec = 300
    );
    if(!file.exists(bridge_out)) stop("fgsea subprocess produced no output");
    ov_qs_read(bridge_out);
  }, error=function(e){ gsea.err <<- conditionMessage(e); NULL});
  unlink(c(bridge_in, bridge_out));

  if(is.null(fgseaRes) || nrow(fgseaRes) == 0){
    AddErrMsg(paste0("No metabolite set met the size criteria for GSEA (check minSize/maxSize and the selected library)",
                      if(!is.null(gsea.err)) paste0(" (", gsea.err, ")") else "", "!"));
    return(0);
  }
  fgseaRes <- as.data.frame(fgseaRes);

  fgseaRes <- fgseaRes[order(fgseaRes$pval), ];
  leadingEdge.chr <- vapply(fgseaRes$leadingEdge, paste, character(1), collapse="; ");

  res.mat <- data.frame(
    total = fgseaRes$size,
    ES = signif(fgseaRes$ES, 5),
    NES = signif(fgseaRes$NES, 5),
    `Raw p` = signif(fgseaRes$pval, 5),
    FDR = signif(fgseaRes$padj, 5),
    `Leading edge` = leadingEdge.chr,
    check.names = FALSE,
    row.names = fgseaRes$pathway,
    stringsAsFactors = FALSE
  );

  mSetObj$analSet$gsea.mat <- res.mat;
  mSetObj$analSet$gsea.hits <- setNames(lapply(fgseaRes$leadingEdge, function(x) x), fgseaRes$pathway);

  fast.write.csv(res.mat, file="msea_gsea_result.csv");
  ExportResultMatArrow(res.mat, "gsea_result");

  return(.set.mSet(mSetObj));
}

# Serialize compound x metabolite-set membership for the OraView pathway-map
# viewer. Shape mirrors proteo's enrichment JSON: fun.anot keyed by set name
# (already p-sorted via rownames(ora.mat)), parallel fun.pval/padj/hit.num/
# total/fun.ids arrays, plus input.ids = full HMDB-mapped query so the viewer
# can render absent rows. Read-only on mSetObj. Called from the AjaxCall
# servlet on every viewer load (so the JSON regenerates on restored projects
# and stays in sync with the current ora.mat / ora.hits).
ExportOraMembershipJson <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if (is.null(mSetObj$analSet$ora.mat) || nrow(mSetObj$analSet$ora.mat) == 0) {
    return(invisible(NULL));
  }

  ora.mat  <- mSetObj$analSet$ora.mat;
  ord.sets <- rownames(ora.mat);
  fun.anot <- mSetObj$analSet$ora.hits[ord.sets];

  fun.pval <- as.numeric(ora.mat[, "Raw p"]); if (length(fun.pval) == 1) fun.pval <- matrix(fun.pval);
  fun.padj <- as.numeric(ora.mat[, "FDR"]);   if (length(fun.padj) == 1) fun.padj <- matrix(fun.padj);
  hit.num  <- paste0(ora.mat[, "hits"], "/", ora.mat[, "total"]);
  if (length(hit.num) == 1) hit.num <- matrix(hit.num);
  total    <- as.integer(ora.mat[, "total"]); if (length(total) == 1) total   <- matrix(total);
  fun.ids  <- as.character(ord.sets);         if (length(fun.ids) == 1) fun.ids <- matrix(fun.ids);

  if (isTRUE(mSetObj$analSet$type == "msetssp")) {
    input.ids <- mSetObj$dataSet$ssp.cmpd;
  } else {
    nm.map    <- GetFinalNameMap(mSetObj);
    valid.inx <- !(is.na(nm.map$hmdb) | duplicated(nm.map$hmdb));
    input.ids <- nm.map$hmdb[valid.inx];
  }
  input.ids <- as.character(input.ids);
  input.ids <- input.ids[!is.na(input.ids) & nzchar(input.ids)];
  if (length(input.ids) == 1) input.ids <- matrix(input.ids);

  lib.name <- if (is.null(mSetObj$analSet$msetlibname)) "" else mSetObj$analSet$msetlibname;

  json.res <- list(
    fun.link  = "",
    fun.anot  = fun.anot,
    fun.ids   = fun.ids,
    fun.pval  = fun.pval,
    fun.padj  = fun.padj,
    hit.num   = hit.num,
    total     = total,
    input.ids = input.ids,
    lib.name  = lib.name,
    data.type = "singlelist"
  );

  sink("ora_membership.json");
  cat(rjson::toJSON(json.res));
  sink();
  return(invisible(NULL));
}

#'Quantitative enrichment analysis with globaltest
#'@description Various enrichment analysis algorithms
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param covariates Optional covariates to include in the globaltest model. Default is NA (no covariates).
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
CalculateGlobalTestScore <- function(mSetObj=NA, covariates=NA){

  mSetObj <- .get.mSet(mSetObj);

  if(!exists("current.msetlib")){
    current.msetlib <<- ov_qs_read("current.msetlib.qs");
  }

  # Name mapping and data preparation
  nm.map <- GetFinalNameMap(mSetObj);
  valid.inx <- !(is.na(nm.map$hmdb)| duplicated(nm.map$hmdb));
  nm.map <- nm.map[valid.inx,];
  orig.nms <- nm.map$query;

  hmdb.inx <- match(colnames(mSetObj$dataSet$norm),orig.nms);
  hit.inx <- !is.na(hmdb.inx);
  msea.data <- mSetObj$dataSet$norm[,hit.inx];
  colnames(msea.data) <- nm.map$hmdb[hmdb.inx[hit.inx]];

  if(!.on.public.web & grepl("kegg", mSetObj$analSet$msetlibname)){
    if(!exists("my.qea.kegg")){
      .load.scripts.on.demand("util_api.Rc");
    }
    mSetObj$api$mseaDataColNms <- colnames(msea.data)
    msea.data <- as.matrix(msea.data)
    dimnames(msea.data) = NULL
    mSetObj$api$mseaData <- msea.data;
    mSetObj$api$cls <- mSetObj$dataSet$cls
    if(mSetObj$api$filter){
      mSetObj$api$filterData <- mSetObj$dataSet$metabo.filter.hmdb
      toSend <- list(mSet = mSetObj, libNm = mSetObj$api$libname, filter = mSetObj$api$filter, mseaData = mSetObj$api$mseaData, mseaDataColNms = mSetObj$api$mseaDataColNms,
                     filterData = mSetObj$api$filterData, cls = mSetObj$api$cls, excludeNum = mSetObj$api$excludeNum)
    }else{
      toSend <- list(mSet = mSetObj, libNm = mSetObj$api$libname, filter = mSetObj$api$filter, mseaData = mSetObj$api$mseaData, mseaDataColNms = mSetObj$api$mseaDataColNms,
                     cls = mSetObj$api$cls, excludeNum = mSetObj$api$excludeNum)
    }
    saveRDS(toSend, "tosend.rds")
    return(my.qea.kegg());
  }

  current.mset <- current.msetlib$member;
  if(mSetObj$dataSet$use.metabo.filter && !is.null(mSetObj$dataSet$metabo.filter.hmdb)){
    current.mset <- lapply(current.msetlib$member, function(x){x[x %in% mSetObj$dataSet$metabo.filter.hmdb]})
    mSetObj$dataSet$filtered.mset <- current.mset;
  }

  set.size <- length(current.msetlib);
  if(set.size == 1){
    AddErrMsg("Cannot perform enrichment analysis on a single metabolite sets!");
    return(0);
  }

  hits <- lapply(current.mset, function(x){x[x %in% colnames(msea.data)]});
  phenotype <- mSetObj$dataSet$cls;

  # Build covariate data if provided
  has.cov <- !identical(covariates, NA) && length(covariates) > 0 && !is.na(covariates[1])
  cov.df <- NULL
  if (has.cov && !is.null(mSetObj$dataSet$meta.info)) {
    cov.cols <- intersect(covariates, colnames(mSetObj$dataSet$meta.info))
    if (length(cov.cols) > 0) {
      cov.df <- mSetObj$dataSet$meta.info[rownames(msea.data), cov.cols, drop = FALSE]
      for (cn in colnames(cov.df)) {
        if (is.factor(cov.df[[cn]]) || is.character(cov.df[[cn]])) {
          cov.df[[cn]] <- as.factor(cov.df[[cn]])
        } else {
          cov.df[[cn]] <- as.numeric(cov.df[[cn]])
        }
      }
      message("[MSEA QEA] Covariates included: ", paste(cov.cols, collapse = ", "))
    }
  }

  cov.label <- if (!is.null(cov.df)) paste0("\n- Covariates adjusted for: ```", paste(colnames(cov.df), collapse=", "), "```") else ""
  mSetObj$msgSet$rich.msg <- paste0("The enrichment analysis method is ```Globaltest```.",
    if (!is.null(cov.df)) " Covariates are adjusted within the statistical model, which is statistically more rigorous than adjusting the data separately." else "",
    "\n\n- Enrichment method: ```Globaltest```", cov.label)

  # Run globaltest in isolated subprocess via bridge files
  bridge_in <- paste0(tempdir(), "/bridge_", paste0(sample(letters,6,replace=TRUE), collapse=""), "_in.qs")
  bridge_out <- sub("_in.qs", "_out.qs", bridge_in)
  ov_qs_save(list(cls=phenotype, data=msea.data, subsets=hits, cov.df=cov.df), bridge_in, preset = "fast")
  on.exit(unlink(c(bridge_in, bridge_out)), add = TRUE)

  run_func_via_microservice(
    func = function(wd, bridge_in, bridge_out) {
      setwd(wd)
      require(globaltest)
      input <- ov_qs_read(bridge_in)
      if (!is.null(input$cov.df)) {
        null.mat <- model.matrix(~ ., data = input$cov.df)
        gt.obj <- globaltest::gt(input$cls, input$data, null = null.mat, subsets=input$subsets)
      } else {
        gt.obj <- globaltest::gt(input$cls, input$data, subsets=input$subsets)
      }
      gt.res <- globaltest::result(gt.obj)
      match.num <- gt.res[,5]
      if(sum(match.num>0)==0) { ov_qs_save(NA, bridge_out, preset = "fast"); return(invisible(NULL)) }
      all.cmpds <- unique(unlist(gt.obj@subsets, recursive = TRUE, use.names = FALSE))
      stat.mat <- matrix(0, length(all.cmpds), 5)
      colnames(stat.mat) <- c("p", "S", "ES", "sdS", "ncov")
      rownames(stat.mat) <- all.cmpds
      for(i in 1:length(all.cmpds)){
        stat.mat[i,] <- gt.obj@functions$test(all.cmpds[i])
      }
      ov_qs_save(list(gt.res=gt.res, pvals=stat.mat[,1]), bridge_out, preset = "fast")
    },
    args = list(wd = getwd(), bridge_in = bridge_in, bridge_out = bridge_out),
    timeout_sec = 300
  )

  my.res <- if (file.exists(bridge_out)) ov_qs_read(bridge_out) else NULL

  # Store intermediate data
  set.num <- unlist(lapply(current.mset, length), use.names = FALSE);
  mSetObj$analSet$set.num <- set.num;
  mSetObj$analSet$qea.hits <- hits;
  mSetObj$analSet$msea.data <- msea.data;

  # Process results (what .save.globaltest.score did)
  if(is.null(my.res)){
    AddErrMsg("Globaltest computation failed in isolated subprocess!");
    return(0);
  }
  if(length(my.res)==1 && is.na(my.res)){
    AddErrMsg("No match was found to the selected metabolite set library!");
    return(0);
  }

  mSetObj$analSet$qea.pvals <- my.res$pvals;
  gt.res <- my.res$gt.res;
  # the result of the Global Test is the current one: what a GSEA of the table left (method, note) is not
  mSetObj$analSet$qea.method <- "globaltest";
  mSetObj$analSet$gsea.table.mode <- "";
  mSetObj$analSet$gsea.table.note <- "";

  raw.p <- gt.res[,1];
  bonf.p <- p.adjust(raw.p, "holm");
  fdr.p <- p.adjust(raw.p, "fdr");

  res.mat <- cbind(set.num, gt.res[,5], gt.res[,2], gt.res[,3], raw.p, bonf.p, fdr.p);
  rownames(res.mat) <- rownames(gt.res);
  colnames(res.mat) <- c("Total Cmpd", "Hits", "Statistic Q", "Expected Q", "Raw p", "Holm p", "FDR");

  hit.inx<-res.mat[,2]>0;
  res.mat<-res.mat[hit.inx, , drop = FALSE];
  ord.inx<-order(res.mat[,5]);
  res.mat<-res.mat[ord.inx, , drop = FALSE];
  mSetObj$analSet$qea.mat <- signif(res.mat,5);
  fast.write.csv(mSetObj$analSet$qea.mat, file="msea_qea_result.csv");
  ExportResultMatArrow(mSetObj$analSet$qea.mat, "qea_result");

  return(.set.mSet(mSetObj));
}

#'GSEA for a metabolite concentration table
#'@description Tests every metabolite set of the current library for a coordinated difference between the
#'sample groups of a concentration table, with gene set enrichment analysis (GSEA). The compounds measured in
#'the data are ranked by a per-compound statistic (t statistic for two groups, F statistic for more than two
#'groups, t statistic of the correlation for a continuous outcome), and the enrichment score (ES) of a set is the
#'maximum deviation of the weighted running sum (weight: the absolute statistic). The significance of the ES
#'comes from one of two permutations. With permute = "samples" (the default) the SAMPLE labels are permuted and the
#'statistic of every compound is recomputed for each permutation, so that the correlation between compounds (co-regulated
#'metabolites, adducts) is kept in the null distribution; it needs enough samples, and when a group has fewer than
#'minGroup samples (7) the analysis switches to feature permutation (autoSwitch = TRUE) and says so. With permute =
#'"features" the compounds of the ranking are permuted: the null distribution of a set of k compounds is that of random
#'sets of k measured compounds on the observed ranking, as for a pre-ranked list. The background is the set of compounds
#'measured in the data: a library set is cut to its measured members, and a set with fewer than minSize or more than
#'maxSize measured members is not tested. With two groups or a continuous outcome the ES is two-sided (a set can be
#'enriched among the compounds higher or lower in the first group); with more than two groups the statistic has no sign
#'and only enrichment at the top of the ranking is scored. NES is the ES divided by the mean of the permuted ES of the
#'same sign, the p value is the share of the permuted ES of that sign as large as the observed one (with the observed
#'one counted), and the FDR is the Benjamini-Hochberg adjustment.
#'The table has the layout of the Global Test: its third and fourth columns are the ES and the expected ES (the mean
#'permuted ES of the same sign, with the sign of the ES), so that their ratio, the enrichment ratio of the plots, is
#'the absolute NES; the file of the results has the signed NES as a column.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param nperm Number of permutations (default 1000)
#'@param minSize Smallest number of measured compounds of a set that is tested (default 3)
#'@param maxSize Largest number of measured compounds of a set that is tested (default 300)
#'@param seed Optional integer to make the permutations reproducible
#'@param permute "samples" (default) or "features"
#'@param autoSwitch Switch from "samples" to "features" when a group has fewer than 7 samples (default TRUE)
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
CalculateGseaTableScore <- function(mSetObj=NA, nperm=1000, minSize=3, maxSize=300, seed=NA, permute="samples", autoSwitch=TRUE){

  mSetObj <- .get.mSet(mSetObj);

  if(!exists("current.msetlib")){
    current.msetlib <<- ov_qs_read("current.msetlib.qs");
  }

  # the table with the compound names of the library (as the Global Test reads it)
  nm.map <- GetFinalNameMap(mSetObj);
  valid.inx <- !(is.na(nm.map$hmdb)| duplicated(nm.map$hmdb));
  nm.map <- nm.map[valid.inx,];
  orig.nms <- nm.map$query;

  hmdb.inx <- match(colnames(mSetObj$dataSet$norm), orig.nms);
  hit.inx <- !is.na(hmdb.inx);
  msea.data <- as.matrix(mSetObj$dataSet$norm[,hit.inx, drop=FALSE]);
  colnames(msea.data) <- nm.map$hmdb[hmdb.inx[hit.inx]];

  current.mset <- current.msetlib$member;
  if(mSetObj$dataSet$use.metabo.filter && !is.null(mSetObj$dataSet$metabo.filter.hmdb)){
    current.mset <- lapply(current.msetlib$member, function(x){x[x %in% mSetObj$dataSet$metabo.filter.hmdb]})
    mSetObj$dataSet$filtered.mset <- current.mset;
  }
  if(length(current.mset) < 2){
    AddErrMsg("Cannot perform enrichment analysis on a single metabolite sets!");
    return(0);
  }

  # the background is what was measured: a set keeps its measured members only
  hits <- lapply(current.mset, function(x){x[x %in% colnames(msea.data)]});
  set.num <- unlist(lapply(current.mset, length), use.names = FALSE);

  cls.type <- if(is.null(mSetObj$dataSet$cls.type)) "disc" else mSetObj$dataSet$cls.type;
  cls <- mSetObj$dataSet$cls;
  if(cls.type == "cont"){
    cls <- as.numeric(as.character(cls));
  }else{
    cls <- droplevels(as.factor(cls));
  }

  res <- .gsea.table.engine(msea.data, cls, hits, nperm=nperm, minSize=minSize, maxSize=maxSize, seed=seed,
                            permute=permute, autoSwitch=autoSwitch);
  if(is.character(res)){
    AddErrMsg(res);
    return(0);
  }
  if(nrow(res$table) == 0){
    AddErrMsg(paste0("No metabolite set has between ", minSize, " and ", maxSize, " measured compounds. Choose another library."));
    return(0);
  }

  # what to tell the user when the permutation was not the one asked for, or is weak
  note <- "";
  if(res$switched){
    note <- paste0("Sample size per group is too small (n < ", res$min.group, ") for robust phenotype permutation",
                   if(res$n.distinct < 1000) " (fewer than 1,000 different arrangements of the sample labels exist)" else "",
                   ". Automatically switched to Feature Permutation.");
  }else if(res$mode == "samples" && res$few.perm){
    note <- paste0("Only ", format(res$n.distinct, digits=3), " different arrangements of the sample labels exist, so no p value is smaller than about ",
                   signif(1/res$n.distinct, 2), ".");
  }
  mSetObj$analSet$gsea.table.note <- note;
  mSetObj$analSet$gsea.table.mode <- res$mode;

  stat.nm <- switch(res$design, two = "t statistic of the two groups", multi = "F statistic of the groups",
                    cont = "t statistic of the correlation with the outcome");
  perm.nm <- if(res$mode == "samples") "permutations of the sample labels" else "permutations of the compounds (feature permutation)";
  mSetObj$msgSet$rich.msg <- paste0("The enrichment analysis method is ```GSEA``` with ", if(res$mode == "samples") "permutation of the sample labels." else "permutation of the compounds.",
    "\n\n- Compounds are ranked by the ", stat.nm, ".",
    "\n\n- ", res$nperm, " ", perm.nm, "; the background is the ", ncol(msea.data), " measured compounds.",
    "\n\n- Sets tested: ", nrow(res$table), " (", minSize, " to ", maxSize, " measured compounds each).",
    if(nzchar(note)) paste0("\n\n- ", note) else "");

  set.names <- rownames(res$table);
  mSetObj$analSet$set.num <- set.num;
  mSetObj$analSet$qea.hits <- hits;
  mSetObj$analSet$msea.data <- msea.data;
  mSetObj$analSet$qea.pvals <- res$cmpd.p;
  mSetObj$analSet$qea.method <- "gsea";

  # The table has the layout of the Global Test (statistic and expected value in the third and fourth columns),
  # so that the bar chart, the dot plot and the network read it as they do there: the ratio of the two is the
  # enrichment ratio, and here it is the NES (ES divided by the mean permuted ES of the same sign).
  tab <- res$table;
  raw.p <- tab$p;
  exp.es <- tab$ES / abs(tab$NES);   # the sign of the ES, so that ES / expected ES is the positive |NES|
  bad <- !is.finite(exp.es) | exp.es == 0;
  exp.es[bad] <- tab$ES[bad];
  res.mat <- cbind(set.num[match(set.names, names(hits))], tab$size, tab$ES, exp.es, raw.p,
                   p.adjust(raw.p, "holm"), p.adjust(raw.p, "fdr"));
  rownames(res.mat) <- set.names;
  colnames(res.mat) <- c("Total Cmpd", "Hits", "ES", "Expected ES", "Raw p", "Holm p", "FDR");
  ord <- order(res.mat[,5], -abs(res.mat[,3] / res.mat[,4]));
  res.mat <- res.mat[ord, , drop = FALSE];
  mSetObj$analSet$qea.mat <- signif(res.mat, 5);
  fast.write.csv(cbind(mSetObj$analSet$qea.mat, NES = signif(tab$NES[ord], 5)), file="msea_qea_result.csv");
  ExportResultMatArrow(mSetObj$analSet$qea.mat, "qea_result");

  return(.set.mSet(mSetObj));
}

#'The note of the last GSEA of a table
#'@description What the last GSEA of a concentration table has to tell the user: the switch to feature permutation
#'for a small group, or the few arrangements of the sample labels. Empty when there is nothing to tell.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetGseaTableNote <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  note <- mSetObj$analSet$gsea.table.note;
  if(is.null(note)) "" else note;
}

#'The method of the current result of the quantitative enrichment of a table ("gsea", "globaltest", or "" when there is none)
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetQeaMethod <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  if(is.null(mSetObj$analSet$qea.mat)) return("");
  m <- mSetObj$analSet$qea.method;
  if(is.null(m)) "globaltest" else m;
}

#'The permutation used by the last GSEA of a table ("samples" or "features")
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetGseaTableMode <- function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  mode <- mSetObj$analSet$gsea.table.mode;
  if(is.null(mode)) "" else mode;
}

# The numbers of CalculateGseaTableScore, with no session around them.
# data: samples x compounds (numeric matrix, column names are the compound names of the sets);
# cls: a factor (two or more groups) or a numeric outcome; sets: a named list of compound names.
# Returns an error message (a character), or list(table, design, mode, nperm, cmpd.p, ...) where table has one
# row per tested set: size (measured members), ES, NES, p.
.gsea.table.engine <- function(data, cls, sets, nperm=1000, minSize=3, maxSize=300, seed=NA, permute="samples",
                               autoSwitch=TRUE, minGroup=7){

  permute <- match.arg(permute, c("samples", "features"));
  n <- nrow(data);
  m <- ncol(data);
  if(is.null(colnames(data)) || m < 3){
    return("Too few compounds with a matched name to run GSEA!");
  }
  if(length(cls) != n){
    return("The outcome does not match the samples of the data!");
  }
  continuous <- is.numeric(cls);
  if(continuous){
    design <- "cont";
    if(n < 4 || stats::sd(cls) == 0){
      return("The outcome is constant or has too few samples for GSEA!");
    }
  }else{
    cls <- droplevels(as.factor(cls));
    k <- nlevels(cls);
    if(k < 2){
      return("GSEA needs at least two groups!");
    }
    if(any(table(cls) < 2)){
      return("Every group needs at least two samples for GSEA!");
    }
    design <- if(k == 2) "two" else "multi";
  }
  signed <- design != "multi";

  nperm <- max(round(nperm), 10);
  if(!is.na(seed)){
    set.seed(seed);
  }

  # how many different arrangements of the labels there are, and whether a group is too small to permute them
  if(continuous){
    n.distinct <- exp(lgamma(n + 1));
    small.group <- n < minGroup;
    min.group <- n;
  }else{
    gs <- as.numeric(table(cls));
    n.distinct <- exp(lgamma(n + 1) - sum(lgamma(gs + 1)));
    small.group <- any(gs < minGroup);
    min.group <- min(gs);
  }
  few.perm <- n.distinct < nperm;

  mode <- permute;
  switched <- FALSE;
  if(permute == "samples" && autoSwitch && small.group){
    mode <- "features";
    switched <- TRUE;
  }
  out <- list(design=design, mode=mode, switched=switched, nperm=nperm, few.perm=few.perm, n.distinct=n.distinct,
              small.group=small.group, min.group=minGroup);

  # the sets: the measured members, within the size limits
  idx <- lapply(sets, function(x){ unique(stats::na.omit(match(x, colnames(data)))) });
  size <- lengths(idx);
  keep <- size >= minSize & size <= maxSize;
  idx <- idx[keep];
  if(length(idx) == 0){
    out$table <- data.frame(size=integer(0), ES=numeric(0), NES=numeric(0), p=numeric(0));
    out$cmpd.p <- numeric(0);
    return(out);
  }

  obs.stat <- .gsea.table.stat(data, cls, design);
  obs.es <- .gsea.table.es(obs.stat, idx, signed);

  # the null distribution of the ES of each set
  if(mode == "samples"){
    null.es <- matrix(0, nrow=length(idx), ncol=nperm);
    for(b in seq_len(nperm)){
      perm.cls <- cls[sample.int(n)];
      null.es[,b] <- .gsea.table.es(.gsea.table.stat(data, perm.cls, design), idx, signed);
    }
    null.of <- function(i) null.es[i,];
  }else{
    # random sets of the same size on the observed ranking
    by.size <- list();
    for(sz in unique(lengths(idx))){
      rand <- lapply(seq_len(nperm), function(b) sample.int(m, sz));
      by.size[[as.character(sz)]] <- .gsea.table.es(obs.stat, rand, signed);
    }
    null.of <- function(i) by.size[[as.character(length(idx[[i]]))]];
  }

  nes <- p <- numeric(length(idx));
  for(i in seq_along(idx)){
    nl <- null.of(i);
    if(obs.es[i] >= 0){
      same <- nl[nl >= 0];
      ref <- mean(same);
      nes[i] <- if(length(same) > 0 && ref > 0) obs.es[i] / ref else NA_real_;
      p[i] <- (1 + sum(same >= obs.es[i])) / (1 + length(same));
    }else{
      same <- nl[nl < 0];
      ref <- -mean(same);
      nes[i] <- if(length(same) > 0 && ref > 0) obs.es[i] / ref else NA_real_;
      p[i] <- (1 + sum(same <= obs.es[i])) / (1 + length(same));
    }
  }

  # the test of each compound by itself (for the compound plots of a set)
  cmpd.p <- switch(design,
    two = 2 * stats::pt(-abs(obs.stat), df = max(n - 2, 1)),
    cont = 2 * stats::pt(-abs(obs.stat), df = max(n - 2, 1)),
    multi = stats::pf(obs.stat, nlevels(cls) - 1, n - nlevels(cls), lower.tail = FALSE));
  names(cmpd.p) <- colnames(data);

  out$table <- data.frame(size=as.integer(lengths(idx)), ES=obs.es, NES=nes, p=p, row.names=names(idx));
  out$cmpd.p <- cmpd.p;
  out$obs.stat <- obs.stat;
  out;
}

# the statistic of every compound (column of X) for the outcome y
.gsea.table.stat <- function(X, y, design){
  n <- nrow(X);
  if(design == "cont"){
    yc <- y - mean(y);
    Xc <- sweep(X, 2, colMeans(X));
    r <- as.vector(crossprod(yc, Xc)) / sqrt(sum(yc^2) * colSums(Xc^2));
    r[!is.finite(r)] <- 0;
    r <- pmax(pmin(r, 1 - 1e-12), -(1 - 1e-12));
    return(r * sqrt((n - 2) / (1 - r^2)));
  }
  g <- as.integer(y);
  k <- max(g);
  if(k == 2){
    i1 <- g == 1;
    X1 <- X[i1, , drop=FALSE];
    X2 <- X[!i1, , drop=FALSE];
    n1 <- nrow(X1); n2 <- nrow(X2);
    m1 <- colMeans(X1); m2 <- colMeans(X2);
    v1 <- colSums(sweep(X1, 2, m1)^2) / (n1 - 1);
    v2 <- colSums(sweep(X2, 2, m2)^2) / (n2 - 1);
    t <- (m1 - m2) / sqrt(v1 / n1 + v2 / n2);
    t[!is.finite(t)] <- 0;
    return(t);
  }
  grand <- colMeans(X);
  ssb <- 0; ssw <- 0;
  for(j in seq_len(k)){
    Xj <- X[g == j, , drop=FALSE];
    mj <- colMeans(Xj);
    ssb <- ssb + nrow(Xj) * (mj - grand)^2;
    ssw <- ssw + colSums(sweep(Xj, 2, mj)^2);
  }
  f <- (ssb / (k - 1)) / (ssw / (n - k));
  f[!is.finite(f)] <- 0;
  f;
}

# the enrichment score of every set (a list of positions in stat): the maximum deviation from zero of the
# running sum, weighted by |stat|. signed = FALSE scores the top of the ranking only.
.gsea.table.es <- function(stat, idx, signed){
  m <- length(stat);
  rk <- integer(m);
  rk[order(stat, decreasing=TRUE)] <- seq_len(m);
  w <- abs(stat);
  vapply(idx, function(ix){
    r <- rk[ix];
    o <- order(r);
    r <- r[o];
    k <- length(r);
    wt <- w[ix][o];
    tot <- sum(wt);
    if(!is.finite(tot) || tot <= 0){
      wt <- rep(1, k);
      tot <- k;
    }
    phit <- cumsum(wt) / tot;
    pmiss <- (r - seq_len(k)) / (m - k);
    up <- max(phit - pmiss);
    if(!signed){
      return(up);
    }
    down <- min(c(0, phit[-k]) - pmiss);
    if(up >= -down) up else down;
  }, numeric(1));
}

#'Single sample profiling to compare with
#'@description reference concentrations stored in the library
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
CalculateSSP<-function(mSetObj=NA){
  
  mSetObj <- .get.mSet(mSetObj);
  
  # first update the compound name to hmdb valid name
  nm.map <- GetFinalNameMap(mSetObj);
  
  valid.inx <- !(is.na(nm.map$hmdb)|duplicated(nm.map$hmdb));
  nm.map <- nm.map[valid.inx,];
  orig.nms <- nm.map$query;
  
  hmdb.inx <- match(mSetObj$dataSet$cmpd, orig.nms);
  match.inx <- !is.na(hmdb.inx);
  
  # note, must use "as.character" since string column from data frame will be converted to factors
  # when they used with numerics, they will be changed to numbers, not string
  ssp.nm <- as.character(nm.map$hmdb[hmdb.inx[match.inx]]);
  ssp.vec <- mSetObj$dataSet$norm[match.inx];
  
  cmpd.db <- .get.my.lib("compound_db.qs");
  
  hit.inx <- match(tolower(ssp.nm), tolower(cmpd.db$name));
  
  # create the result mat
  res.mat<-matrix("NA", nrow=length(ssp.nm), ncol=6);
  colnames(res.mat)<-c("name","conc", "hmdb", "refs", "state", "details");
  
  ssp.lows <- list();
  ssp.highs <- list();
  ssp.means <- list();
  ssp.refs <- list();
  ssp.pmids <- list();
  ssp.notes <- list();
  for(i in 1:length(ssp.nm)){
    inx <- hit.inx[i];
    if(is.na(inx)){ # no match to HMDB ID
      res.mat[i, ]<-c(ssp.nm[i],ssp.vec[i], "--", "--", "--", "");
      ssp.lows[[i]]<-NA;
      ssp.highs[[i]]<-NA;
      ssp.means[[i]]<-NA;
      ssp.refs[[i]]<-NA;
      ssp.pmids[[i]]<-NA;
      ssp.notes[[i]] <- NA;
    }else{
      hits <- Get.ConcRef(mSetObj, ssp.nm[i]);

      if(length(hits)==1 && is.na(hits)){ # no conc info
        res.mat[i, ]<-c(ssp.nm[i], ssp.vec[i], cmpd.db$hmdb[inx], "--", "--", "");
        ssp.lows[[i]]<-NA;
        ssp.highs[[i]]<-NA;
        ssp.means[[i]]<-NA;
        ssp.refs[[i]]<-NA;
        ssp.pmids[[i]]<-NA;
        ssp.notes[[i]] <- NA;
      }else{ # concentration info
        concs<-as.numeric(unlist(strsplit(hits$conc, " - ", fixed=TRUE), use.names = FALSE));
        pmid <- hits$pmid;
        refs <- hits$refs;
        
        low.inx<-seq(1,length(concs)-2, 3);
        mean.inx<-seq(2,length(concs)-1, 3);
        high.inx<-seq(3,length(concs), 3);
        low.conc<-concs[low.inx];
        mean.conc <-concs[mean.inx];
        high.conc<-concs[high.inx];
        conc.show <- paste(mean.conc, " (", low.conc, " - ", high.conc, ")", sep="", collapse="; ");
        
        ssp.lows[[i]]<-low.conc;
        ssp.means[[i]]<-mean.conc;
        ssp.highs[[i]]<-high.conc;
        ssp.refs[[i]]<-hits$refs;
        ssp.pmids[[i]]<-hits$pmid;
        if(length(hits$note)==1 && is.na(hits$note)){
          ssp.notes[[i]] <- NA;
        }else{
          ssp.notes[[i]] <- hits$note;
        }
        state <- NULL;
        if(ssp.vec[i]<min(low.conc)){
          state = "L";
        }else if(ssp.vec[i]>max(high.conc)){
          state = "H";
        }else{
          state = "M";
        }
        res.mat[i, ]<-c(ssp.nm[i], ssp.vec[i], cmpd.db$hmdb[inx], conc.show, state, "View");
      }
    }
  }
  names(ssp.highs) <- names(ssp.lows) <- names(ssp.means) <- names(ssp.refs) <- names(ssp.pmids) <- names(ssp.notes)<- ssp.nm;
  mSetObj$analSet$ssp.highs <- ssp.highs;
  mSetObj$analSet$ssp.lows <- ssp.lows;
  mSetObj$analSet$ssp.means <- ssp.means;
  mSetObj$analSet$ssp.refs <- ssp.refs;
  mSetObj$analSet$ssp.pmids <- ssp.pmids;
  mSetObj$analSet$ssp.notes <- ssp.notes;
  mSetObj$analSet$ssp.mat <- res.mat;
  return(.set.mSet(mSetObj));
}

#'Create a pie chart for compound classes
#'@description This function creates a pie-chart for compound classes
#'in the enrichment analysis if the library is based on chemical ontologies.
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param enrichType enrichType
#'@param imgName Input a name for the plot
#'@param format Select the image format, "png", or "pdf". 
#'@param dpi Input the dpi. If the image format is "pdf", users need not define the dpi. For "png" images, 
#'the default dpi is 72. It is suggested that for high-resolution images, select a dpi of 300.  
#'@param width Numeric, input the width, the default is 8.
#'@param maxClass Numeric, input the maximum number of lipid classes to
#'include in the pie-chart. By default this is set to 15.
#'@param colPal Character, input the preferred R Color Brewer palette to be
#'used for the pie chart. By default this is set to "Set1".
#'@param includeOthers Logical, whether to include an "Others" category for classes beyond maxClass. Default is TRUE.
#'@import ggplot2
PlotEnrichPieChart <- function(mSetObj=NA, enrichType, imgName, format="png", dpi=default.dpi, width=8,
                               maxClass = 15, colPal = "Set1", includeOthers = TRUE){

  mSetObj <- .get.mSet(mSetObj)
  if (.on.public.web) load_ggplot()

  nm.map <- GetFinalNameMap(mSetObj)
  valid.inx <- !(is.na(nm.map$hmdb) | duplicated(nm.map$hmdb))
  ora.vec <- nm.map$hmdb[valid.inx]

  q.size <- length(ora.vec)
  if (all(is.na(ora.vec)) || q.size == 0) {
    AddErrMsg("No valid HMDB compound names found!")
    return(0)
  }

  current.mset <- current.msetlib$member

  # optional metabolome filter
  if (mSetObj$dataSet$use.metabo.filter && !is.null(mSetObj$dataSet$metabo.filter.hmdb)) {
    current.mset <- lapply(current.mset, function(x) x[x %in% mSetObj$dataSet$metabo.filter.hmdb])
    mSetObj$dataSet$filtered.mset <- current.mset
    ora.vec <- ora.vec[ora.vec %in% unique(unlist(current.mset, use.names = FALSE))]
    q.size <- length(ora.vec)
  }

  if (length(current.mset) == 1) {
    AddErrMsg("Cannot create pie-chart for a single metabolite set!")
    return(0)
  }

  hits     <- lapply(current.mset, function(x) x[x %in% ora.vec])
  hit.num  <- vapply(hits, length, integer(1))
  if (sum(hit.num > 0) == 0) {
    AddErrMsg("No matches were found to the selected metabolite set library!")
    return(0)
  }
  hit.members <- vapply(hits, function(x) paste(x, collapse = "; "), character(1))

  ## IMPORTANT: build data.frame WITHOUT cbind(), preserve numeric types
  pie.data <- data.frame(
    Group   = names(hits),
    Hits    = as.integer(hit.num),
    Members = hit.members,
    stringsAsFactors = FALSE
  )
  pie.data <- pie.data[pie.data$Hits > 0L, , drop = FALSE]

  # Order by descending hits
  pie.data <- pie.data[order(pie.data$Hits, decreasing = TRUE), , drop = FALSE]

  # Keep top N and optionally add "Others"
  if (nrow(pie.data) > maxClass) {
    if (isTRUE(includeOthers)) {
      others.sum <- sum(pie.data$Hits[(maxClass+1):nrow(pie.data)])
      pie.data <- rbind(pie.data[1:maxClass, ],
                        data.frame(Group="Others", Hits=others.sum, Members="", stringsAsFactors=FALSE))
    } else {
      pie.data <- pie.data[1:maxClass, ]
    }
  }

  # Compute percentages from the EXACT rows being plotted/exported
  total <- sum(pie.data$Hits)
  pie.data$Percent <- if (total > 0) pie.data$Hits / total * 100 else 0

  # lock factor order for plotting + color mapping
  pie.data$Group <- factor(pie.data$Group, levels = pie.data$Group)

  mSetObj$analSet$enrich.pie.data <- pie.data

  # Colors
  if (nrow(pie.data) > 9) {
    col.fun <- grDevices::colorRampPalette(RColorBrewer::brewer.pal(8, colPal))
    group_colors <- col.fun(nrow(pie.data))
  } else {
    group_colors <- RColorBrewer::brewer.pal(8, colPal)[1:nrow(pie.data)]
  }
  names(group_colors) <- as.character(pie.data$Group)
  mSetObj$analSet$enrich.pie.cols <- group_colors

  # Plot
  p <- ggplot(pie.data, aes(x = "", y = Hits, fill = Group)) +
    geom_bar(stat = "identity", width = 1, color = "white") +
    coord_polar("y", start = 0) + theme_void() +
    scale_fill_manual(values = group_colors) +
    theme(plot.margin = unit(c(5, 7.5, 2.5, 5), "pt"),
          legend.text  = element_text(size = 12),
          legend.title = element_text(size = 13))

  # Record this call (original imgName, before the dpi/ext suffix) so the
  # dashboard's per-figure "Refine" can resolve the figure (gallery key =
  # imgName base) back to its producing command. After the early-return guards
  # so we only record when a PNG is written. Append to the LOCAL mSetObj$cmdSet
  # (committed by the final .set.mSet), not via RecordRCommand()'s return value
  # (which is 1 on the public web).
  mSetObj$cmdSet <- c(mSetObj$cmdSet, paste0('PlotEnrichPieChart(mSet, "', enrichType, '", "', imgName, '", "', format, '", ', dpi, ')'))

  img.file <- paste0(imgName, "dpi", dpi, ".", format)
  # size heuristic
  long.name <- max(nchar(as.character(pie.data$Group)))
  if (is.infinite(long.name)) long.name <- 0
  if (long.name > 25) { w <- 10; h <- 7 } else { h <- width - 1; w <- width }

  ggsave(filename = img.file, plot = p, dpi = dpi, width = w, height = h, limitsize = FALSE)

  # Export EXACT data PF should use (numeric Hits + Percent)
  fast.write.csv(pie.data, file = "msea_pie_data.csv")

  return(.set.mSet(mSetObj))
}



##############################################
##############################################
########## Utilities for web-server ##########
##############################################
##############################################

GetSSP.Names<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,1]);
}

# measured concentration
GetSSP.Concs<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,2]);
}

GetSSP.HMDB<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,3]);
}

GetSSP.RefConcs<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,4]);
}

GetSSP.States<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,5]);
}

GetSSP.Details<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.mat[,6]);
}

GetSSP.RefConc<-function(mSetObj=NA, nm){
  mSetObj <- .get.mSet(mSetObj);
  if(length(mSetObj$analSet$ssp.means[[nm]]) ==1 && is.na(mSetObj$analSet$ssp.means[[nm]])){
    return ("NA");
  }
  return(paste(mSetObj$analSet$ssp.means[[nm]], " (", mSetObj$analSet$ssp.lows[[nm]], " - ", mSetObj$analSet$ssp.highs[[nm]], ")", sep=""));
}

GetSSP.Refs<-function(mSetObj=NA, nm){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.refs[[nm]]);
}

GetSSP.Pmids<-function(mSetObj=NA, nm){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.pmids[[nm]]);
}

GetSSP.Notes<-function(mSetObj=NA, nm){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ssp.notes[[nm]]);
}

#'Replace the last column of the ssp.mat with the final selection from users
#'@description Replace the last column of the ssp.mat with the final selection from users
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
GetSSPTable<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  ssp.res<-mSetObj$analSet$ssp.mat[,-c(1,3,6)];
  rownames(ssp.res)<-mSetObj$analSet$ssp.mat[,1]
  selected.col<-rep(0, nrow(ssp.res));
  # Use ssp.cmpd which contains user-selected compounds from Update.MapData()
  inx<-match(mSetObj$dataSet$ssp.cmpd, mSetObj$analSet$ssp.mat[,1]);
  selected.col[inx]<-1;
  
  print(xtable::xtable(cbind(ssp.res, selected = selected.col),align="l|l|p{8cm}|c|c", caption="Comparison with Reference Concentrations"),
        tabular.environment = "longtable", caption.placement="top", size="\\scriptsize");
}

#'Given a metset inx, return hmtl highlighted metset cmpds and references
#'@description Given a metset inx, return hmtl highlighted metset cmpds and references
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param msetNm Input the name of the metabolite set
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
GetHTMLMetSet<-function(mSetObj=NA, msetNm){

  mSetObj <- .get.mSet(mSetObj);
  
  hits <- NULL;
  
  if(!is.null(mSetObj$analSet$ora.hits)){
    hits <- mSetObj$analSet$ora.hits;
  }else{
    hits <- mSetObj$analSet$qea.hits;
  }
  
    if(!exists("current.msetlib")){
        current.msetlib <<- ov_qs_read("current.msetlib.qs");
    }

  # highlighting with different colors
  # this is meaningless for very large (>200) metabolite sets (i.e. chemical class)
  mset <- current.msetlib$member[[msetNm]];
  if(length(mset) < 200){
    red.inx <- which(mset %in% hits[[msetNm]]);
  }else{
    mset <- hits[[msetNm]];
    red.inx <- 1:length(mset);
  }

  mset[red.inx] <- paste("<font color=\"red\">", "<b>", mset[red.inx], "</b>", "</font>",sep="");
  if(mSetObj$dataSet$use.metabo.filter && exists('filtered.mset')){
      grey.inx <- which(!(mset %in% filtered.mset[[msetNm]]));
      mset[grey.inx] <- paste("<font color=\"grey\">", "<b>", mset[grey.inx], "</b>", "</font>",sep="");
  }
  # get references
  if(is.null(current.msetlib$name)){
    matched.inx <- match(tolower(msetNm), tolower(names(current.msetlib$member)))[1];
  }else{
    matched.inx <- match(tolower(msetNm), tolower(current.msetlib$name))[1];
  }
  return(cbind(msetNm, paste(mset, collapse="; "), current.msetlib$reference[matched.inx]));
}

#'Given a metset inx, give its name
#'@description Given a metset inx, give its name
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@param msetInx Input the index of the metabolite set
#'@author Jeff Xia \email{jeff.xia@mcgill.ca}
#'McGill University, Canada
#'License: MIT
#'@export
#'
GetMetSetName<-function(mSetObj=NA, msetInx){
  mSetObj <- .get.mSet(mSetObj);
  if(mSetObj$analSet$type=="msetora" || mSetObj$analSet$type=="msetssp"){
    msetNm <- rownames(mSetObj$analSet$ora.mat)[msetInx];
  }else{
    msetNm <- rownames(mSetObj$analSet$qea.mat)[msetInx];
  }
  return (msetNm);
}

GetORA.colorBar<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  len <- nrow(mSetObj$analSet$ora.mat);
  ht.col <- GetMyHeatCols(len);
  rbg.cols <- hex2rgb(ht.col);
  return (rbg.cols);
}

GetORA.rowNames<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  nms <- rownames(mSetObj$analSet$ora.mat);
  if(is.null(nms)){
    return("NA");
  }
  return (nms);
}

GetORA.mat<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$ora.mat);
}

#'Get ORA table
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetORATable<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  res <- mSetObj$analSet$ora.mat;
  if(substr(mSetObj$analSet$type, 0, 4) == 'mset'){
    print(xtable::xtable(mSetObj$analSet$ora.mat,align="p{5cm}|l|l|l|l|l|l", display=c("s","d","f","d","E","E","E"), caption="Result from Over Representation Analysis"),
          tabular.environment = "longtable", caption.placement="top", size="\\scriptsize");
  }else{
    rownames(res)<-GetORA.pathNames(mSetObj);
    print(xtable::xtable(res,align="p{5cm}|l|l|l|l||ll|l|l", display=c("s","d","f","d","E","E", "E","E", "f"),
                         caption="Result from Pathway Analysis"),
          tabular.environment = "longtable", caption.placement="top", size="\\scriptsize");
  }      
}

GetQEA.colorBar<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  len <- nrow(mSetObj$analSet$qea.mat);
  ht.col <- GetMyHeatCols(len);
  return (ht.col);
}

GetQEA.rowNames<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  nms <- rownames(mSetObj$analSet$qea.mat);
  if(is.null(nms)){
    return("NA");
  }
  return (nms);
}

GetQEA.mat<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$qea.mat);
}

#'QEA table
#'@param mSetObj Input the name of the created mSetObj (see InitDataObjects)
#'@export
GetQEATable<-function(mSetObj=NA){
  mSetObj <- .get.mSet(mSetObj);
  res <- mSetObj$analSet$qea.mat;
  if(substr(mSetObj$analSet$type, 0, 4) == 'mset'){
    print(xtable::xtable(res,align="p{4cm}|l|l|l|l|l|l|l", display=c("s","d","d","f","f","E","E","E"),
                         caption="Result from Quantitative Enrichment Analysis"),
          tabular.environment = "longtable", caption.placement="top", size="\\scriptsize");
  }else{
    rownames(res)<- GetQEA.pathNames();
    print(xtable::xtable(res,align="p{5cm}|l|l|l|l|l|l|l", display=c("s","d","d","E","E", "E","E","f"),
                         caption="Result from Pathway Analysis"),
          tabular.environment = "longtable", caption.placement="top", size="\\scriptsize");
  }
}

GetEnrichPieNames <- function(mSetObj = NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$enrich.pie.data$Group)
}

GetEnrichPieHits <- function(mSetObj = NA){
  mSetObj <- .get.mSet(mSetObj);
  return(as.matrix(as.numeric(mSetObj$analSet$enrich.pie.data[,2])))
}

GetEnrichPieColors <- function(mSetObj = NA){
  mSetObj <- .get.mSet(mSetObj);
  return(mSetObj$analSet$enrich.pie.cols)
}


CreatePathwayMemberTableRMD<-function(mSetObj=NA){
    mSetObj <- .get.mSet(mSetObj);

    if(mSetObj$analSet$type == "pathora"){
       res <- mSetObj$analSet$ora.mat;
       hits.query <- mSetObj$analSet$ora.hits;
    }else{
       res <- mSetObj$analSet$qea.mat;
       hits.query <- mSetObj$analSet$qea.hits;
    }

    path.ids <- rownames(res);
    hit.inx <- match(path.ids, current.kegglib$path.ids);
    path.nms <- names(current.kegglib$path.ids)[hit.inx];

    n <- length(path.ids);
    hit.path.col <- character(n);
    hit.id.col <- character(n);
    hit.nm.col <- character(n);

    mtable <- mSetObj$dataSet$map.table;

    hit.path.ids  <- names(hits.query);

    for (i in 1:n){

        path.id <- path.ids[i];
        hit.path.col[i] <- as.character(path.nms[i]);

        phits <- unique(hits.query[[path.id]]);

        # remove the prefix
        #phits <- substr(phits, 5, nchar(phits));
        # ID col
        hit.id.col[i] <- paste(phits, collapse="; ");

        # name col, col 5 is KEGG
        mhits <- mtable[,5] %in% phits;
        msybls <- mtable[mhits,2];

        hit.nm.col[i] <- paste(msybls, collapse="; ");
    }

    my.table <- data.frame(Pathway = hit.path.col,
                           `Hit IDs` = hit.id.col,
                           `Hit Names` = hit.nm.col,
                           check.names = FALSE,
                           stringsAsFactors = FALSE);
    return(my.table);

}
