#' @title Custom Environment to store downloaded parquet tibbles.
#'
#' @rdname bbs_cache
#' @name bbs_cache
#' 
#' @description A custom environment to store remotely read parquet files of
#' Bioconductor build reports. Once one of the three valid parquet files are
#' read in, the table is cached in this environment for quick easy reference
#' either to use ad hocly by the user or to be used within pre-defined queries
#' provided by this package.
#'
#' @aliases .bbs_cache
#'
#' @format An environment
.bbs_cache <- new.env(parent = emptyenv())


#' @import arrow
#' @import BiocFileCache
#'
#' @title Retrieve a remotely read parquet file of Bioconductor build data
#'
#' @description Bioconductor Build results are at times cumbersome to work with and
#' interrogate. Parquet files of condensed reports are provided remotely. These
#' functions read the remote parquet files using the arrow package and return a
#' tibble. Once retrieved the table is stored in a custom environment for easy
#' quick reference either to use ad hocly or within pre-defined queries provided
#' by this package. If useLocal is chosen, the remote parquet files are
#' downloaded locally and cached using BiocFileCache. If already downloaded, the
#' local file is utilized unless updateLocal is also TRUE in which case the file
#' will be redownloaded to the local location before reading into the
#' session. If useLocal is FALSE, the files will be read remotely.
#'
#' @details The get_bbs_table returns a tibble but is also saved in a custom
#' environment for quick easy subsequent reference. There are three tables
#' available and can be specified in get_bbs_table: build_summary, info, or
#' propagation_status. build_summary returns a tibble with the results of each
#' stage of the Bioconductor build process. info returns a tibble with
#' information regarding the package maintainer and git commit
#' status. propagation_status returns a tibble with data on if a package
#' propagated to the community.
#'
#' @param tblname A valid parquet file name. Currently available: build_summary,
#' info, or propagation_status.
#'
#' @param useLocal A logical indicating if files should be read/downloaded
#' locally or read remotely. 
#'
#' @param updateLocal A logical indicating if using locally cached files, if the
#' files should be re-downloaded/updated. Theorically build reports are updated
#' daily so the local data may be out of date if not updated.
#'
#' @param source Where build results come from:
#' \describe{
#'   \item{"registry"}{the Bioconductor registry build history (currently
#'     r-universe builds), reshaped into the same table shape (see
#'     \code{get_bioc_history} for the raw history). The history file is
#'     cached locally like the BBS files, and the reshaped tables are saved
#'     next to it and rebuilt only when it changes. There is no
#'     propagation_status table.}
#'   \item{"bbs"}{the legacy Bioconductor Build System parquet files.}
#'   \item{"all"}{both stacked into one table, with a \code{source} column
#'     (\code{"BBS"} for BBS rows), kept for the session once stacked;
#'     propagation_status returns the BBS table.}
#' }
#' Defaults to the current source, \code{get_build_source()}, which is
#' \code{"registry"} unless changed with \code{set_build_source()}.
#'
#' @return returns a tibble. 
#'
#' @author Lori Shepherd
#'
#' @aliases get_bbs_table
#'
#' @seealso get_all_bbs_tables, set_build_source
#' 
#' @examples
#' info <- get_bbs_table("info")
#' info
#'
#' library(dplyr)
#' # all the package Lori Shepherd maintains
#' info |> filter(Maintainer == "Lori Shepherd") |> distinct(Package)
#'
#' # the same table from the Bioconductor registry
#' registry_info <- get_bbs_table("info", source = "registry")
#'
#' @export
get_bbs_table <- function(tblname=c("build_summary", "info",
                                    "propagation_status"),
                          useLocal=TRUE,
                          updateLocal=FALSE,
                          source=get_build_source()){
    
    tblname <- match.arg(tblname)
    source <- .checkSource(source)
    stopifnot(is.logical(useLocal), length(useLocal)==1L,
              is.logical(updateLocal), length(updateLocal)==1L)

    if (source == "registry")
        return(.getRegistryTable(tblname, useLocal, updateLocal))
    if (source == "all")
        return(.getAllTable(tblname, useLocal, updateLocal))

    .readTable(tblname, useLocal, updateLocal)
}

## read a parquet file (session cache, then BiocFileCache, then remote);
## shared by the BBS tables and get_bioc_history()
.readTable <- function(tblname, useLocal, updateLocal){

    if (exists(tblname, envir = .bbs_cache) & !updateLocal & useLocal) {
        message(sprintf("Using cached table '%s'", tblname))
        return(get(tblname, envir = .bbs_cache))
    }  
    
    url <- .getUrl(tblname, useLocal, updateLocal)
    
    tbl <-
        tryCatch(
            arrow::read_parquet(url),
            error = function(e){
                warning(
                    sprintf("Could not read '%s' from location (%s)",
                            tblname, conditionMessage(e)),
                    call. = FALSE
                )
                    return(NULL)
            })
    
    if (!is.null(tbl)) {
        assign(tblname, tbl, envir = .bbs_cache)
        ## a stacked "all" table built from the old copy is now stale
        suppressWarnings(rm(list = paste0("all:", tblname), envir = .bbs_cache))
    }
  
    tbl
}

#' @title Retrieve all available Bioconductor build system parquet files
#'
#' @description Retrieve all available parquet tables at once.
#'
#' @param assign_to_global logical(1) indicating if downloaded tables should be
#' assigned to the current global environment for access. Default is FALSE and
#' only assigned to custom environment through call to get_bbs_table.
#'
#' @param useLocal A logical indicating if files should be read/downloaded from
#' a local file or read remotely. 
#'
#' @param updateLocal A logical indicating if using locally cached files, if the
#' files should be re-downloaded/updated. Theorically build reports are updated
#' daily so the local data may be out of date if not updated.
#'
#' @param source "registry", "bbs" or "all"; see get_bbs_table. There is no
#' propagation_status table for "registry", so only build_summary and info are
#' returned for it.
#'
#' @return invisible. tables are cached to custom environment unless
#' assign_to_global is TRUE.
#'
#' @aliases get_all_bbs_tables
#'
#' @details This function is a quick wrapper around get_bbs_table to download
#' all available parquet files as tibbles.  By default no value is returned and
#' the tibbles are stored to the custom environment and can be easily accessed
#' through a call to get_bbs_table. If useLocal and updateLocal are TRUE, this
#' also becomes an easy helper to update/redownloaded all files to the locally
#' downloaded location.
#' 
#' @author Lori Shepherd
#'
#' @seealso get_bbs_table
#' 
#' @examples
#' get_all_bbs_tables()
#'
#' # Now that all are downloaded. Retrieve cached build_summary tibble
#' build_summary <- get_bbs_table("build_summary")
#' 
#' library(stringr)
#' library(dplyr)
#' # find the times the package BiocFileCache failed on linux nebbiolo builders
#' \donttest{
#' build_summary |> 
#'   filter(
#'     package == "BiocFileCache", 
#'     status %in% c("TIMEOUT", "ERROR"), 
#'     str_starts(node, "nebbiolo")
#'   ) 
#' }
#' @export 
get_all_bbs_tables <- function(assign_to_global = FALSE,
                               useLocal=TRUE,
                               updateLocal=FALSE,
                               source=get_build_source()) {

    stopifnot(is.logical(assign_to_global), length(assign_to_global)==1L,
              is.logical(useLocal), length(useLocal)==1L,
              is.logical(updateLocal), length(updateLocal)==1L)
    
    source <- .checkSource(source)
    table_names <- c("build_summary", "info", "propagation_status")
    if (source == "registry") # no propagation data yet
        table_names <- c("build_summary", "info")
    tables <- list()

    ## both registry tables come from one history file: refresh it once here
    ## rather than once per table
    registryUpdate <- updateLocal
    if (updateLocal && source != "bbs") {
        get_bioc_history(useLocal = useLocal, updateLocal = TRUE)
        registryUpdate <- FALSE
    }
  
    for (tblname in table_names) {
        tbl <- switch(source,
            bbs = get_bbs_table(tblname, useLocal=useLocal,
                                updateLocal=updateLocal, source="bbs"),
            registry = get_bbs_table(tblname, useLocal=useLocal,
                                     updateLocal=registryUpdate,
                                     source="registry"),
            all = .getAllTable(tblname, useLocal, updateLocal, registryUpdate))
        tables[[tblname]] <- tbl
        
        if (assign_to_global && !is.null(tbl)) {
            assign(tblname, tbl, envir = .GlobalEnv)
            message(sprintf("Table '%s' assigned to global environment", tblname))
        }
    }
    
    invisible(tables)    
}



