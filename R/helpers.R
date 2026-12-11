## File for Internal Helpers

remote_url_base <- "https://mghp.osn.xsede.org/bir190004-bucket01/BiocBuildReports/"

## r-universe package history published by the bioc-registry
## (https://github.com/seandavi/bioc-infrastructure, packages/registry/docs/api.md).
## NOTE: the registry documents that this hostname will change; update here.
ru_url_base <- "https://bioc-registry.seandavi.workers.dev/data/history/"

## The raw history is one row per change to a package's r-universe record; the
## record itself is JSON text. get_bioc_table() reshapes it into the same columns
## as the BBS build_summary / info tables (following the registry's
## scripts/bbs_views.sql), so it can be used on its own or stacked with the BBS
## tables by get_combined_table() / get_package_history().

ru_api_base <- "https://bioc-registry.seandavi.workers.dev/"


## tables that are not read from the BBS bucket: name -> remote url
ru_tables <- c(package_changes = paste0(ru_url_base, "package_changes.parquet"))

.remoteUrl <- function(tblname){
    if (tblname %in% names(ru_tables))
        ru_tables[[tblname]]
    else
        paste0(remote_url_base, tblname, ".parquet")
}

.getCacheLocation <- function(){
    tools::R_user_dir(package = "BiocBuildReporter", which = "cache")
}

.makeLocalCache <- function(){
    cache <- .getCacheLocation()
    bfc <- BiocFileCache::BiocFileCache(cache)
}

.checkInCache <- function(bfc, tblname){
    res <- bfcquery(bfc, query=tblname, field="rname")
    as.logical(nrow(res))
}

.addToCache <- function(bfc, tblname){
    fpath <- .remoteUrl(tblname)
    bfcadd(bfc, rname=tblname, fpath=fpath)
}

.getCacheId  <- function(bfc, tblname){
    res <- bfcquery(bfc, query=tblname, field="rname")
    bfcrid(res)
}

.getUrl <- function(tblname, useLocal, updateLocal){

    if(useLocal){
        bfc <- .makeLocalCache()
        fnd <- .checkInCache(bfc, tblname)
        if(fnd){
            message(sprintf("Reading local file for '%s'", tblname))
            rid <- .getCacheId(bfc, tblname)
            url <- ifelse(updateLocal,
                          bfcdownload(bfc, rid=rid, ask=FALSE),
                          bfcpath(bfc, rids=rid))  
        }else{
            message(sprintf("Local file for '%s' Not Found. Downloading...", tblname))
            url <- .addToCache(bfc, tblname)
        }
        
    }else if (tblname %in% names(ru_tables)){

        ## served over https with Range support; arrow reads the url directly
        message(sprintf("reading '%s' parquet file...", tblname))
        url <- .remoteUrl(tblname)

    }else{

        message(sprintf("reading '%s' parquet file...\n", tblname),
                "    Initial read may take a few minutes\n",
                "    Subsequent access through cache will be instantaneous.")
        
        s3fs <- S3FileSystem$create(
                                 anonymous = TRUE,
                                 endpoint_override = "https://mghp.osn.xsede.org"
                             )
        file_path <- paste0("bir190004-bucket01/BiocBuildReports/", tblname, ".parquet")
        url <- s3fs$OpenInputFile(file_path)

    }
    url
}


## internal helpers for registry related functions 

## registry table ("build_summary" or "info") in BBS shape, optionally for one
## package; the full tables are kept per session as bioc_build_summary/bioc_info
.getRegistryTable <- function(tblname, packagename=NULL, useLocal=TRUE,
                              updateLocal=FALSE){
    key <- paste0("bioc_", tblname)

    if (updateLocal || !useLocal)
        suppressWarnings(rm(list = c("ru_changes", "bioc_build_summary", "bioc_info"),
                            envir = .bbs_cache))
    if (is.null(packagename) && exists(key, envir = .bbs_cache)) {
        message(sprintf("Using cached table '%s'", key))
        return(get(key, envir = .bbs_cache))
    }

    changes <- .ruChanges(useLocal, updateLocal)
    if (is.null(changes))
        return(NULL)

    if (!is.null(packagename)) {
        if (!(packagename %in% changes$package)) {
            message(sprintf("Package: '%s' Not Found in r-universe history.\n  Please check spelling and capitalization",
                            packagename))
            return(NULL)
        }
        changes <- changes[changes$package == packagename, ]
        return(.ruReshape(changes)[[key]])
    }

    tbls <- .ruReshape(changes)
    assign("bioc_build_summary", tbls$bioc_build_summary, envir = .bbs_cache)
    assign("bioc_info", tbls$bioc_info, envir = .bbs_cache)
    tbls[[key]]
}

## history rows still present (not removals), with git_branch; kept per session
.ruChanges <- function(useLocal=TRUE, updateLocal=FALSE){
    if (exists("ru_changes", envir = .bbs_cache) && !updateLocal && useLocal)
        return(get("ru_changes", envir = .bbs_cache))
    hist <- get_bioc_history(useLocal = useLocal, updateLocal = updateLocal)
    if (is.null(hist))
        return(NULL)
    hist$git_branch <- .ruBranch(hist)
    changes <- hist[!hist$removed, ]
    assign("ru_changes", changes, envir = .bbs_cache)
    changes
}

## top-level string field of each JSON record, NA when absent
.jsonField <- function(json, field){
    pattern <- sprintf('"%s"\\s*:\\s*"([^"]*)"', field)
    m <- regmatches(json, regexec(pattern, json, perl = TRUE))
    vapply(m, function(x) if (length(x)) x[2L] else NA_character_, "")
}

## git branch of each history row (registry's bbs_views.sql rule): RemoteRef
## (HEAD = devel); without it, devel in 'bioc' and the universe's last known
## ref (else its first) in 'bioc-release'. Computed over the whole history so
## results do not depend on which packages are selected.
.ruBranch <- function(hist){
    ref <- .jsonField(hist$record, "RemoteRef")
    ref[ref %in% "HEAD"] <- "devel"
    ref[is.na(ref) & hist$universe == "bioc"] <- "devel"
    ord <- order(hist$universe, hist$obs_ts)
    for (u in unique(hist$universe)) {
        i <- ord[hist$universe[ord] == u]
        r <- ref[i]
        known <- !is.na(r)
        if (!any(known) || all(known))
            next
        carried <- c(NA_character_, r[known])[cumsum(known) + 1L]
        carried[is.na(carried)] <- r[known][1L]
        ref[i] <- carried
    }
    ref
}

.str1 <- function(x) if (is.null(x)) NA_character_ else as.character(x)[1L]
.num1 <- function(x) if (is.null(x)) NA_real_ else as.numeric(x)[1L]

## parse records once; build BBS-shaped build_summary and info
.ruReshape <- function(changes){
    recs <- lapply(changes$record, jsonlite::parse_json)
    list(bioc_build_summary = .ruBuildSummary(changes, recs),
         bioc_info = .ruInfo(changes, recs))
}

.ruBuildSummary <- function(changes, recs){
    jobLists <- lapply(recs, function(r) r[["_jobs"]])
    failJobs <- lapply(recs, function(r) r[["_failure"]][["job"]])
    failVers <- vapply(recs, function(r) .str1(r[["_failure"]][["version"]]), "")
    hasFail <- !vapply(failJobs, is.null, NA)
    nJobs <- lengths(jobLists)

    row <- c(rep(seq_along(recs), nJobs), which(hasFail))
    jobs <- c(unlist(jobLists, recursive = FALSE), failJobs[hasFail])
    field <- function(name, fun, type)
        vapply(jobs, function(j) fun(j[[name]]), type)

    tbl <- tibble(
        universe = changes$universe[row],
        obs_ts = changes$obs_ts[row],
        package = changes$package[row],
        version = c(rep(changes$version, nJobs), failVers[hasFail]),
        git_branch = changes$git_branch[row],
        record_md5 = changes$record_md5[row],
        job = field("job", .num1, 0),
        time = field("time", .num1, 0),
        config = field("config", .str1, ""),
        r_version = field("r", .str1, ""),
        check = field("check", .str1, "")
    )
    if (nrow(tbl) == 0L)
        return(.ruEmptyBuildSummary())

    ## a record repeats its jobs until rerun: keep each job once, where first seen
    tbl <- tbl |>
        arrange(universe, job, obs_ts, is.na(version)) |>
        distinct(universe, job, .keep_all = TRUE)

    tbl |>
        mutate(
            node = config,
            stage = case_when(
                config == "source" ~ "buildsrc",
                config == "bioc-checks" ~ "bioccheck",
                startsWith(config, "wasm-") ~ "buildbin",
                .default = "checksrc"),
            status = case_when(
                check %in% c("OK", "NOTE") ~ "OK",
                check %in% "WARNING" ~ "WARNINGS",
                .default = "ERROR"),
            startedat = obs_ts - ifelse(is.na(time), 0, time),
            endedat = obs_ts,
            command = NA_character_,
            report_md5 = record_md5,
            source = "r-universe",
            log_url = paste0(ru_api_base, "logs/", universe, "/",
                             sprintf("%.0f", job))
        ) |>
        select(package, node, stage, version, status, startedat, endedat,
               command, report_md5, source, universe, git_branch, check,
               r_version, job, log_url) |>
        arrange(package, endedat)
}

.ruEmptyBuildSummary <- function(){
    tibble(package = character(), node = character(), stage = character(),
           version = character(), status = character(),
           startedat = as.POSIXct(character(), tz = "UTC"),
           endedat = as.POSIXct(character(), tz = "UTC"),
           command = character(), report_md5 = character(),
           source = character(), universe = character(),
           git_branch = character(), check = character(),
           r_version = character(), job = numeric(), log_url = character())
}

.ruInfo <- function(changes, recs){
    maint <- vapply(recs, function(r) .str1(r[["Maintainer"]]), "")
    hasEmail <- grepl("<[^>]*>", maint)
    email <- ifelse(hasEmail, sub("^[^<]*<([^>]*)>.*$", "\\1", maint), NA_character_)
    version <- vapply(recs, function(r)
        .str1(if (is.null(r[["Version"]])) r[["_failure"]][["version"]]
              else r[["Version"]]), "")
    commitId <- vapply(recs, function(r) .str1(r[["_commit"]][["id"]]), "")
    commitTime <- vapply(recs, function(r) .num1(r[["_commit"]][["time"]]), 0)

    tibble(
        Package = changes$package,
        Version = version,
        Maintainer = trimws(sub("<.*$", "", maint)),
        MaintainerEmail = gsub("@", " at ", email, fixed = TRUE),
        git_url = paste0("https://git.bioconductor.org/packages/", changes$package),
        git_branch = changes$git_branch,
        git_last_commit = substr(commitId, 1L, 7L),
        git_last_commit_date = as.POSIXct(commitTime, tz = "UTC"),
        report_md5 = changes$record_md5,
        source = "r-universe",
        universe = changes$universe,
        obs_ts = changes$obs_ts
    ) |>
        arrange(Package, obs_ts) |>
        distinct(universe, Package, report_md5, .keep_all = TRUE)
}
