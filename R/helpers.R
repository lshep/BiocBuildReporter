## File for Internal Helpers

remote_url_base <- "https://mghp.osn.xsede.org/bir190004-bucket01/BiocBuildReports/"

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
    fpath <- paste0(remote_url_base, tblname, ".parquet")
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

## Bioconductor registry build results (currently r-universe builds), in the
## BBS table shape. The views are SQL over one public parquet file, maintained
## with the registry that publishes it:
## https://github.com/seandavi/bioc-infrastructure/blob/main/packages/registry/docs/api.md
runiverse_views_url <- "https://raw.githubusercontent.com/seandavi/bioc-infrastructure/main/packages/registry/scripts/bbs_views.sql"

.getRegistryTable <- function(tblname, updateLocal){
    if (tblname == "propagation_status")
        stop("the registry has no propagation_status table yet", call. = FALSE)
    key <- paste0("registry:", tblname)
    if (exists(key, envir = .bbs_cache) && !updateLocal) {
        message(sprintf("Using cached registry table '%s'", tblname))
        return(get(key, envir = .bbs_cache))
    }
    if (!requireNamespace("duckdb", quietly = TRUE) ||
        !requireNamespace("DBI", quietly = TRUE))
        stop("source = 'registry' needs the duckdb and DBI packages", call. = FALSE)

    message(sprintf("reading registry '%s' table...", tblname))
    con <- DBI::dbConnect(duckdb::duckdb())
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    ## the R client does not autoload extensions
    for (e in c("httpfs", "json", "icu"))
        DBI::dbExecute(con, sprintf("INSTALL %s; LOAD %s", e, e))
    sql <- paste(readLines(runiverse_views_url, warn = FALSE), collapse = "\n")
    for (s in strsplit(sql, ";\\s*\n")[[1]])
        if (nzchar(trimws(s))) DBI::dbExecute(con, s)

    tbl <- as_tibble(DBI::dbGetQuery(con, sprintf("FROM %s", tblname)))
    assign(key, tbl, envir = .bbs_cache)
    tbl
}

## BBS and registry tables stacked, with source "BBS" on the BBS rows (the
## registry views already carry their own source column)
.getAllTable <- function(tblname, useLocal, updateLocal){
    bbs <- get_bbs_table(tblname, useLocal = useLocal,
                         updateLocal = updateLocal, source = "bbs")
    if (tblname == "propagation_status") {
        message("propagation_status is only available from the BBS; ",
                "returning the BBS table")
        return(bbs)
    }
    registry <- get_bbs_table(tblname, useLocal = useLocal,
                              updateLocal = updateLocal, source = "registry")
    if (!is.null(bbs))
        bbs <- bbs |> mutate(source = "BBS")
    bind_rows(bbs, registry)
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
