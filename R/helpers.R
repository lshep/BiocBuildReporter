## File for Internal Helpers

remote_url_base <- "https://mghp.osn.xsede.org/bir190004-bucket01/BiocBuildReports/"

## Bioconductor registry API
## (https://github.com/seandavi/bioc-infrastructure, packages/registry/docs/api.md).
## The package history file is read from the API and reshaped in R into the BBS
## table shape, following the registry's scripts/bbs_views.sql.
## NOTE: the registry documents that this hostname will change; update here.
registry_api_base <- "https://bioc-registry.seandavi.workers.dev/"

## tables that are not read from the BBS bucket: name -> remote url
registry_tables <- c(package_changes = paste0(registry_api_base,
                                              "data/history/package_changes.parquet"))

.remoteUrl <- function(tblname){
    if (tblname %in% names(registry_tables))
        registry_tables[[tblname]]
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
        
    }else if (tblname %in% names(registry_tables)){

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


## internal helpers for the Bioconductor registry source

## registry table ("build_summary" or "info") in the BBS shape. Looked up in
## the session cache, then (when useLocal) in the tables saved on disk next to
## the cached history file, and only otherwise built from the history; kept for
## the session as "registry:<table>"
.getRegistryTable <- function(tblname, useLocal=TRUE, updateLocal=FALSE){
    if (tblname == "propagation_status")
        stop("the registry has no propagation_status table yet", call. = FALSE)
    key <- paste0("registry:", tblname)
    if (updateLocal || !useLocal)
        .clearRegistryTables()
    if (exists(key, envir = .bbs_cache)) {
        message(sprintf("Using cached registry table '%s'", tblname))
        return(get(key, envir = .bbs_cache))
    }

    if (updateLocal)
        get_bioc_history(useLocal = useLocal, updateLocal = TRUE)
    tbls <- if (useLocal) .readRegistryTables() else NULL
    if (is.null(tbls)) {
        changes <- .registryChanges(useLocal, updateLocal = FALSE)
        if (is.null(changes))
            return(NULL)
        message("building registry build_summary and info tables...")
        tbls <- .registryReshape(changes)
        if (useLocal)
            .writeRegistryTables(tbls)
    }
    assign("registry:build_summary", tbls$build_summary, envir = .bbs_cache)
    assign("registry:info", tbls$info, envir = .bbs_cache)
    tbls[[tblname]]
}

## reshaped registry tables saved next to the cached history file, with the
## md5 of the history file they were built from
.registryTableFiles <- function(){
    dir <- file.path(.getCacheLocation(), "registry_tables")
    list(dir = dir,
         build_summary = file.path(dir, "build_summary.parquet"),
         info = file.path(dir, "info.parquet"),
         stamp = file.path(dir, "history.md5"))
}

## md5 of the locally cached history file (downloaded if not yet cached)
.historyStamp <- function(){
    path <- suppressMessages(.getUrl("package_changes", useLocal = TRUE,
                                     updateLocal = FALSE))
    unname(tools::md5sum(path))
}

## saved tables, or NULL if missing or built from a different history file
.readRegistryTables <- function(){
    files <- .registryTableFiles()
    if (!all(file.exists(unlist(files[c("build_summary", "info", "stamp")]))))
        return(NULL)
    if (!identical(readLines(files$stamp, warn = FALSE), .historyStamp()))
        return(NULL)
    message("Reading saved registry build_summary and info tables")
    tryCatch(
        list(build_summary = arrow::read_parquet(files$build_summary),
             info = arrow::read_parquet(files$info)),
        error = function(e) NULL)
}

.writeRegistryTables <- function(tbls){
    files <- .registryTableFiles()
    tryCatch({
        dir.create(files$dir, recursive = TRUE, showWarnings = FALSE)
        arrow::write_parquet(tbls$build_summary, files$build_summary)
        arrow::write_parquet(tbls$info, files$info)
        writeLines(.historyStamp(), files$stamp)
    }, error = function(e)
        warning("could not save registry tables: ", conditionMessage(e),
                call. = FALSE))
    invisible(NULL)
}

## tables derived from the history file; cleared when the history is re-read
.clearRegistryTables <- function(){
    suppressWarnings(rm(list = c("registry:changes", "registry:build_summary",
                                 "registry:info", "all:build_summary",
                                 "all:info"), envir = .bbs_cache))
}

## history rows still present (not removals), with git_branch; kept per session
.registryChanges <- function(useLocal=TRUE, updateLocal=FALSE){
    if (exists("registry:changes", envir = .bbs_cache) && !updateLocal && useLocal)
        return(get("registry:changes", envir = .bbs_cache))
    hist <- get_bioc_history(useLocal = useLocal, updateLocal = updateLocal)
    if (is.null(hist))
        return(NULL)
    hist$git_branch <- .registryBranch(hist)
    changes <- hist[!hist$removed, ]
    assign("registry:changes", changes, envir = .bbs_cache)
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
.registryBranch <- function(hist){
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
.registryReshape <- function(changes){
    recs <- lapply(changes$record, jsonlite::parse_json)
    list(build_summary = .registryBuildSummary(changes, recs),
         info = .registryInfo(changes, recs))
}

.registryBuildSummary <- function(changes, recs){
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
        return(.registryEmptyBuildSummary())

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
            log_url = paste0(registry_api_base, "logs/", universe, "/",
                             sprintf("%.0f", job))
        ) |>
        select(package, node, stage, version, status, startedat, endedat,
               command, report_md5, source, universe, git_branch, check,
               r_version, job, log_url) |>
        arrange(package, endedat)
}

.registryEmptyBuildSummary <- function(){
    tibble(package = character(), node = character(), stage = character(),
           version = character(), status = character(),
           startedat = as.POSIXct(character(), tz = "UTC"),
           endedat = as.POSIXct(character(), tz = "UTC"),
           command = character(), report_md5 = character(),
           source = character(), universe = character(),
           git_branch = character(), check = character(),
           r_version = character(), job = numeric(), log_url = character())
}

.registryInfo <- function(changes, recs){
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

## BBS and registry tables stacked, with source "BBS" on the BBS rows (the
## registry tables already carry their own source column)
## The stacked table is kept for the session as "all:<table>", so the two
## sources are combined once; it is dropped when either source is re-read.
.getAllTable <- function(tblname, useLocal, updateLocal,
                         registryUpdate = updateLocal){
    key <- paste0("all:", tblname)
    if (tblname != "propagation_status" && exists(key, envir = .bbs_cache) &&
        useLocal && !updateLocal && !registryUpdate) {
        message(sprintf("Using cached table '%s'", key))
        return(get(key, envir = .bbs_cache))
    }
    bbs <- get_bbs_table(tblname, useLocal = useLocal,
                         updateLocal = updateLocal, source = "bbs")
    if (tblname == "propagation_status") {
        message("propagation_status is only available from the BBS; ",
                "returning the BBS table")
        return(bbs)
    }
    registry <- get_bbs_table(tblname, useLocal = useLocal,
                              updateLocal = registryUpdate, source = "registry")
    if (!is.null(bbs))
        bbs <- bbs |> mutate(source = "BBS")
    tbl <- bind_rows(bbs, registry)
    if (useLocal && !is.null(bbs) && !is.null(registry))
        assign(key, tbl, envir = .bbs_cache)
    tbl
}

## valid build data sources; the first is not a default, see get_build_source()
.sources <- c("registry", "bbs", "all")

.checkSource <- function(source){
    stopifnot(is.character(source), length(source) == 1L)
    match.arg(source, .sources)
}

## message used by every query function, so it can be silenced with
## suppressMessages()
.sourceMessage <- function(source = get_build_source()){
    message(sprintf("Using build data source '%s' (see set_build_source())",
                    source))
}
