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
#' \code{updateLocal = TRUE} to refresh it. Use \code{get_bioc_table} for the
#' history in the shape of the BBS tables.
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
#' @seealso get_bioc_table, get_combined_table, get_package_history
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
        suppressWarnings(rm(list = c("ru_changes", "bioc_build_summary", "bioc_info"),
                            envir = .bbs_cache))
    }
    tbl
}


#' @title Get the Bioconductor registry build history in the shape of the BBS
#' tables
#'
#' @description Reshape the Bioconductor registry package history
#' (\code{get_bioc_history}) into tables with the same columns as the
#' Bioconductor Build System \code{build_summary} and \code{info} tables
#' returned by \code{get_bbs_table}, so the same code can be used on either.
#'
#' @details Two tables are available. They are named \code{bioc_build_summary}
#' and \code{bioc_info} so they never clash with the BBS \code{build_summary}
#' and \code{info} tables: both can be loaded in the same session and kept
#' apart, or stacked with \code{get_combined_table}.
#' \describe{
#'   \item{bioc_build_summary}{one row per r-universe build job (one run of one
#'     platform configuration; a rerun is a new job). Columns as BBS
#'     \code{build_summary}, followed by \code{source} (\code{"r-universe"}),
#'     \code{universe}, \code{git_branch}, the raw r-universe \code{check}
#'     result, \code{r_version}, \code{job} and \code{log_url}.}
#'   \item{bioc_info}{one row per change to a package record. Columns as BBS
#'     \code{info}, followed by \code{source}, \code{universe} and
#'     \code{obs_ts}.}
#' }
#' How r-universe values map to BBS columns:
#' \itemize{
#'   \item \code{node} is the r-universe configuration (e.g.
#'     \code{linux-devel-x86_64}, \code{source}): a platform, not a machine.
#'   \item \code{stage}: \code{source} is \code{buildsrc}, \code{bioc-checks}
#'     is \code{bioccheck} (no BBS equivalent), \code{wasm-*} is
#'     \code{buildbin}, every other configuration is \code{checksrc}.
#'   \item \code{status}: \code{OK} and \code{NOTE} are \code{OK},
#'     \code{WARNING} is \code{WARNINGS}, anything else is \code{ERROR}.
#'   \item \code{startedat}/\code{endedat} are approximate: \code{endedat} is
#'     when the job was first seen, \code{startedat} that minus the job's
#'     duration. \code{command} is NA; see \code{log_url}.
#'   \item \code{git_branch}: the record's \code{RemoteRef} (\code{HEAD} is
#'     \code{devel}); records without one take \code{devel} in the
#'     \code{bioc} universe and the last known release branch in
#'     \code{bioc-release}.
#' }
#' r-universe rebuilds a package when it changes rather than nightly, so there
#' are far fewer runs than on the BBS for the same period, and its history
#' starts in August 2026.
#'
#' @param tblname "bioc_build_summary" or "bioc_info"
#' @param packagename optional single package name to restrict the table to
#' @param useLocal,updateLocal passed to \code{get_bioc_history}
#'
#' @return a tibble, or NULL if \code{packagename} is not found
#'
#' @author Lori Shepherd
#'
#' @aliases get_bioc_table
#'
#' @seealso get_bioc_history, get_combined_table, get_bbs_table
#'
#' @examples
#' get_bioc_table("bioc_build_summary", "BiocFileCache")
#' get_bioc_table("bioc_info", "BiocFileCache")
#'
#' @export
get_bioc_table <- function(tblname=c("bioc_build_summary", "bioc_info"), packagename=NULL,
                         useLocal=TRUE, updateLocal=FALSE){

    tblname <- match.arg(tblname)
    stopifnot(is.null(packagename) ||
              (is.character(packagename) && length(packagename) == 1L))
    key <- tblname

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
        return(.ruReshape(changes)[[tblname]])
    }

    tbls <- .ruReshape(changes)
    assign("bioc_build_summary", tbls$bioc_build_summary, envir = .bbs_cache)
    assign("bioc_info", tbls$bioc_info, envir = .bbs_cache)
    tbls[[tblname]]
}


#' @title Combine BBS and Bioconductor registry build tables
#'
#' @description Stack the Bioconductor Build System (BBS) table from
#' \code{get_bbs_table} and the matching registry table from
#' \code{get_bioc_table}, to get one overall history.
#'
#' @details The result has the BBS columns plus a \code{source} column
#' (\code{"BBS"} or \code{"r-universe"}) and the r-universe only columns
#' (NA for BBS rows). The two systems differ: BBS \code{node} values are
#' build machines and BBS builds nightly, r-universe \code{node} values are
#' platform configurations and builds run when a package changes. Filter or
#' group on \code{source} when comparing them.
#'
#' The full BBS build_summary table is large; giving \code{packagename} keeps
#' the result small.
#'
#' @param tblname "build_summary" or "info": the BBS table of that name is
#' stacked with the r-universe "bioc_build_summary" or "bioc_info" table
#' @param packagename optional single package name to restrict the table to
#' @param useLocal,updateLocal passed to \code{get_bbs_table} and
#' \code{get_bioc_history}
#'
#' @return a tibble, or NULL if \code{packagename} is found in neither source
#'
#' @author Lori Shepherd
#'
#' @aliases get_combined_table
#'
#' @seealso get_bbs_table, get_bioc_table, get_package_history
#'
#' @examples
#' library(dplyr)
#' combined <- get_combined_table("build_summary", "BiocFileCache")
#' combined |> count(source, stage, status)
#'
#' @export
get_combined_table <- function(tblname=c("build_summary", "info"),
                               packagename=NULL, useLocal=TRUE,
                               updateLocal=FALSE){

    tblname <- match.arg(tblname)
    stopifnot(is.null(packagename) ||
              (is.character(packagename) && length(packagename) == 1L))
    pkgcol <- if (tblname == "build_summary") "package" else "Package"

    bbs <- get_bbs_table(tblname, useLocal = useLocal, updateLocal = updateLocal)
    ru <- suppressMessages(
        get_bioc_table(paste0("bioc_", tblname), packagename = packagename,
                     useLocal = useLocal,
                     updateLocal = updateLocal))

    if (!is.null(packagename) && !is.null(bbs))
        bbs <- bbs[bbs[[pkgcol]] == packagename, ]
    if (NROW(bbs) == 0L && NROW(ru) == 0L) {
        if (!is.null(packagename))
            message(sprintf("Package: '%s' Not Found.\n  Please check spelling and capitalization",
                            packagename))
        return(NULL)
    }

    if (!is.null(bbs))
        bbs <- bbs |> mutate(source = "BBS")
    bind_rows(bbs, ru)
}


#' @title Get the overall build history of a package
#'
#' @description Get every recorded build result for a package from the
#' Bioconductor Build System (BBS) and from the Bioconductor registry
#' (currently r-universe builds), with the git branch
#' each result belongs to, newest first.
#'
#' @details Combines \code{get_combined_table("build_summary")} and
#' \code{get_combined_table("info")} for one package. BBS results get their git
#' branch from the BBS info table (by package version); r-universe results
#' carry their own. See \code{get_bioc_table} for how r-universe values map to
#' BBS columns: in particular r-universe \code{node} values are platform
#' configurations rather than build machines, and its history starts in
#' August 2026.
#'
#' @param packagename a single valid Bioconductor package name
#' @param branch optional git branch(es) to keep (eg. 'devel', 'RELEASE_3_24')
#' @param source which build systems to include: "BBS", "r-universe" or both
#' (default)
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
#' @seealso get_combined_table, get_package_build_results
#'
#' @examples
#' get_package_history("BiocFileCache")
#' get_package_history("BiocFileCache", branch = "devel", source = "r-universe")
#'
#' @export
get_package_history <- function(packagename, branch=NULL,
                                source=c("BBS", "r-universe")){

    stopifnot(is.character(packagename), length(packagename) == 1L)
    stopifnot(is.null(branch) || is.character(branch))
    source <- match.arg(source, several.ok = TRUE)
    keepSource <- source

    builds <- get_combined_table("build_summary", packagename)
    if (is.null(builds))
        return(NULL)
    builds <- builds[builds$source %in% keepSource, ]

    if ("BBS" %in% keepSource) {
        infoTbl <- get_bbs_table("info")
        bbsBranch <- infoTbl |>
            filter(Package == packagename) |>
            group_by(Version) |>
            slice_max(git_last_commit_date, n = 1, with_ties = FALSE) |>
            ungroup() |>
            select(version = Version, bbs_branch = git_branch)
        builds <- builds |>
            left_join(bbsBranch, by = "version") |>
            mutate(git_branch = ifelse(source == "BBS", bbs_branch, git_branch)) |>
            select(-bbs_branch)
    }

    if (!is.null(branch))
        builds <- builds |> filter(git_branch %in% branch)

    if (nrow(builds) == 0L) {
        message(sprintf("No build results for '%s' for the given branch/source.",
                        packagename))
        return(NULL)
    }

    builds |>
        select(source, package, version, git_branch, node, stage, status,
               startedat, endedat, universe, check, r_version, job, log_url) |>
        arrange(desc(endedat))
}

