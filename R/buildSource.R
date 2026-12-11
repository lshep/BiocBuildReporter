#' @title Get or set the source of build data used by the package
#'
#' @description Build results can come from the Bioconductor registry
#' (currently r-universe builds), the Bioconductor Build System (BBS), or both.
#' \code{set_build_source} chooses the source used by every function in this
#' package and loads that source's tables into the session cache;
#' \code{get_build_source} returns the current source.
#'
#' @details The source is stored in the \code{BiocBuildReporter.source}
#' option, so it can be changed at any time. It is used as the default
#' \code{source} of \code{get_bbs_table} and \code{get_all_bbs_tables}, and
#' through them by every query function (for example
#' \code{get_failing_packages} or \code{package_error_count}); each query
#' function reports the source it is using in a message, which can be silenced
#' with \code{suppressMessages()}. Until it is set, the source is
#' \code{"registry"}.
#'
#' Most users only need \code{"registry"}, the current build history; packages
#' added to Bioconductor after August 2026 have no BBS history. The legacy BBS
#' tables (a much larger download) are for a full historical view.
#'
#' The sources are:
#' \describe{
#'   \item{"registry"}{the Bioconductor registry build history, in the same
#'     table shape as the BBS tables. There is no propagation_status table.}
#'   \item{"bbs"}{the legacy Bioconductor Build System tables.}
#'   \item{"all"}{both stacked, with a \code{source} column telling them
#'     apart. The stacked tables are kept for the session.}
#' }
#'
#' After changing the source, \code{set_build_source} loads the tables for it
#' with \code{get_all_bbs_tables}, so the session cache holds them. Tables
#' already in the cache are reused unless \code{updateLocal = TRUE}, which
#' re-downloads them.
#'
#' @param source "registry", "bbs" or "all"
#' @param updateLocal logical(1); re-read the tables for the new source rather
#' than reuse cached copies
#'
#' @return \code{set_build_source}: the previous source, invisibly.
#' \code{get_build_source}: the current source.
#'
#' @author Lori Shepherd
#'
#' @aliases set_build_source get_build_source
#'
#' @seealso get_bbs_table, get_all_bbs_tables
#'
#' @examples
#' get_build_source()
#'
#' \donttest{
#' old <- set_build_source("registry")
#' get_package_release_info("BiocFileCache")
#' set_build_source(old)
#' }
#'
#' @export
set_build_source <- function(source, updateLocal = FALSE){

    source <- .checkSource(source)
    stopifnot(is.logical(updateLocal), length(updateLocal) == 1L)

    old <- get_build_source()
    options(BiocBuildReporter.source = source)
    message(sprintf("Build data source set to '%s'; loading its tables", source))
    get_all_bbs_tables(source = source, updateLocal = updateLocal)
    invisible(old)
}

#' @rdname set_build_source
#' @export
get_build_source <- function(){
    .checkSource(getOption("BiocBuildReporter.source", "registry"))
}
