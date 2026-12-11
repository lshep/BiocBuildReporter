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


#' @title Get the overall build history of a package
#'
#' @description Get every recorded build result for a package from the
#' Bioconductor registry and the Bioconductor Build System (BBS), with the git
#' branch each result belongs to, newest first.
#'
#' @details Registry results carry their own git branch; BBS results get theirs
#' from the BBS info table, by package version. The two systems differ:
#' registry \code{node} values are platform configurations (e.g.
#' \code{linux-devel-x86_64}) and packages are built when they change, while BBS
#' \code{node} values are build machines and packages were built nightly. The
#' registry history starts in August 2026. Use the \code{source} column to tell
#' them apart.
#'
#' @param packagename a single valid Bioconductor package name
#' @param branch optional git branch(es) to keep (eg. 'devel', 'RELEASE_3_24')
#' @param source "all" (default), "registry" or "bbs"
#'
#' @return tibble with columns source, package, version, git_branch, node,
#' stage, status, startedat, endedat, universe, check, r_version, job and
#' log_url (the last five are NA for BBS rows), or NULL if the package is not
#' found
#'
#' @author Lori Shepherd
#'
#' @aliases get_package_history
#'
#' @seealso get_bbs_table, set_build_source, get_package_build_results
#'
#' @examples
#' get_package_history("BiocFileCache")
#' get_package_history("BiocFileCache", branch = "devel", source = "registry")
#'
#' @export
get_package_history <- function(packagename, branch = NULL,
                                source = c("all", "registry", "bbs")){

    stopifnot(is.character(packagename), length(packagename) == 1L)
    stopifnot(is.null(branch) || is.character(branch))
    source <- match.arg(source)
    .sourceMessage(source)

    builds <- list()
    if (source %in% c("all", "registry")) {
        registry <- get_bbs_table("build_summary", source = "registry")
        builds$registry <- registry[registry$package == packagename, ]
    }
    if (source %in% c("all", "bbs")) {
        bbs <- get_bbs_table("build_summary", source = "bbs")
        bbs <- bbs[bbs$package == packagename, ]
        bbsBranch <- get_bbs_table("info", source = "bbs") |>
            filter(Package == packagename) |>
            group_by(Version) |>
            slice_max(git_last_commit_date, n = 1, with_ties = FALSE) |>
            ungroup() |>
            select(version = Version, git_branch)
        builds$bbs <- bbs |>
            mutate(source = "BBS") |>
            left_join(bbsBranch, by = "version")
    }
    builds <- bind_rows(builds)

    if (nrow(builds) == 0L) {
        message(sprintf("Package: '%s' Not Found.\n  Please check spelling and capitalization",
                        packagename))
        return(NULL)
    }
    if (!is.null(branch)) {
        builds <- builds |> filter(git_branch %in% branch)
        if (nrow(builds) == 0L) {
            message(sprintf("No build results for '%s' on branch(es): %s",
                            packagename, paste(branch, collapse = ", ")))
            return(NULL)
        }
    }

    builds |>
        select(source, package, version, git_branch, node, stage, status,
               startedat, endedat, any_of(c("universe", "check", "r_version",
                                            "job", "log_url"))) |>
        arrange(desc(endedat))
}
