## Bioconductor registry build history. get_bbs_table(source = "registry")
## reshapes it into the BBS table shape (see the registry helpers in helpers.R).

#' @title Retrieve the Bioconductor registry package build history
#'
#' @description Retrieve the build history of every Bioconductor package as
#' published by the Bioconductor registry. Builds are currently
#' run on r-universe. This is a separate
#' data source from the historical Bioconductor Build System (BBS) tables returned by
#' \code{get_bbs_table} and can be used on its own.
#'
#' @details The table has one row each time a package's r-universe record
#' changed (a new version, a new commit, a rerun of a build job, ...) or the
#' package disappeared, for both the devel (\code{universe = "bioc"}) and
#' release (\code{universe = "bioc-release"}) universes. Columns:
#' \describe{
#'   \item{universe}{\code{"bioc"} (devel) or \code{"bioc-release"}}
#'   \item{obs_ts}{when the change was first seen}
#'   \item{package, version, sha256}{the package, its version and source
#'     tarball digest}
#'   \item{record_md5}{md5 of \code{record}}
#'   \item{removed}{TRUE if the package is absent at \code{obs_ts}}
#'   \item{record}{the whole r-universe record as JSON text. Its content is
#'     r-universe's format and may change; parse it with
#'     \code{jsonlite::fromJSON()}.}
#' }
#' The file is rebuilt daily. As with \code{get_bbs_table}, it is cached
#' locally with BiocFileCache when \code{useLocal = TRUE}; use
#' \code{updateLocal = TRUE} to refresh it. Use
#' \code{get_bbs_table(tblname, source = "registry")} for the history in
#' the shape of the BBS tables.
#'
#' @param useLocal A logical indicating if the file should be read/downloaded
#' locally or read remotely.
#'
#' @param updateLocal A logical indicating if using the locally cached file, if
#' the file should be re-downloaded/updated.
#'
#' @return a tibble, or NULL if the file could not be read
#'
#' @author Lori Shepherd
#'
#' @aliases get_bioc_history
#'
#' @seealso get_bbs_table, set_build_source
#'
#' @examples
#' hist <- get_bioc_history()
#' hist
#'
#' library(dplyr)
#' hist |> filter(package == "BiocFileCache") |> select(universe, obs_ts, version)
#'
#' @export
get_bioc_history <- function(useLocal=TRUE, updateLocal=FALSE){

    stopifnot(is.logical(useLocal), length(useLocal)==1L,
              is.logical(updateLocal), length(updateLocal)==1L)

    fromSession <- exists("package_changes", envir = .bbs_cache) &&
        !updateLocal && useLocal
    tbl <- .readTable("package_changes", useLocal, updateLocal)
    if (!fromSession) {
        ## tables derived from an older copy of the history are now stale
        .clearRegistryTables()
    }
    tbl
}
