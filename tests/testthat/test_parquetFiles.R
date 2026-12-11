
test_that("get_bbs_table_works", {

    if(exists("info", envir = .bbs_cache)) rm("info", envir = .bbs_cache)
    
    expect_false(exists("info", envir = .bbs_cache))
    info <- get_bbs_table("info")
    expect_true(exists("info", envir = .bbs_cache))
    expect_true(all(c("tbl", "data.frame") %in% class(info)))
    expect_true(all(c("Package", "Version", "git_branch", "git_last_commit", "git_last_commit_date") %in% names(info)))
    expect_error(get_bbs_table("NotValidTable"))
    rm("info", envir = .bbs_cache)
})

test_that("get_all_bbs_tables_work", {

    if(exists("info", envir = .bbs_cache)) rm("info", envir = .bbs_cache)
    if(exists("propagation_status", envir = .bbs_cache)) rm("propagation_status", envir = .bbs_cache)
    if(exists("build_summary", envir = .bbs_cache)) rm("build_summary", envir = .bbs_cache)
    if(exists("info")) rm("info")
    if(exists("build_summary")) rm("build_summary")
    if(exists("propagation_status")) rm("propagation_status")
   
    expect_false(exists("info", envir = .bbs_cache))
    expect_false(exists("propagation_status", envir = .bbs_cache))
    expect_false(exists("build_summary", envir = .bbs_cache))
    expect_false(exists("propagation_status"))
    expect_false(exists("info"))
    expect_false(exists("build_summary"))   
    tmpTbls <- get_all_bbs_tables()
    expect_true(all(c("build_summary", "info", "propagation_status") %in% names(tmpTbls)))
    expect_true(exists("info", envir = .bbs_cache))
    expect_true(exists("propagation_status", envir = .bbs_cache))
    expect_true(exists("build_summary", envir = .bbs_cache))
    expect_error(get_all_bbs_tables("NotValid"))
    get_all_bbs_tables(assign_to_global=TRUE)
    expect_true(exists("propagation_status"))
    expect_true(exists("info"))
    expect_true(exists("build_summary"))
    expect_true(all(c("package", "node", "stage", "version", "status", "startedat", "endedat") %in% names(build_summary)))
   
   
})

test_that("remote_connections_available",{

    remote_url_base <- "https://mghp.osn.xsede.org/bir190004-bucket01/BiocBuildReports/"
    
    url_exists <- function(url) {
        con <- url(url)
        suppressWarnings({
            tryCatch({
                open(con)
                close(con)
                TRUE
            }, error = function(e) {
                try(close(con), silent = TRUE)
                FALSE
            })
        })
    }
    expect_error(url_exists("notthere"))
    expect_true(url_exists("https://bioconductor.org"))
    
    tbls <- c("build_summary", "info", "propagation_status")
    for(tbl in tbls){
        url <- paste0(remote_url_base, tbl, ".parquet")
        expect_true(url_exists(url))
    }
    
})

test_that("registry source works", {
    skip_if_offline()
    info <- get_bbs_table("info", source = "registry")
    expect_true(exists("registry:info", envir = .bbs_cache))
    expect_true(all(c("Package", "Version", "git_branch", "git_last_commit",
                      "git_last_commit_date") %in% names(info)))
    expect_error(get_bbs_table("propagation_status", source = "registry"))
    expect_error(get_bbs_table("info", source = "NotValid"))
    expect_error(get_bbs_table("info", source = "r-universe"))
    old <- options(BiocBuildReporter.source = "registry")
    on.exit(options(old))
    # the option switches the default source for every query function
    expect_true(all(get_bbs_table("info")$source == "r-universe"))
    expect_s3_class(get_package_release_info("DESeq2"), "data.frame")
})

test_that("get_bioc_history", {
    skip_if_offline()
    hist <- get_bioc_history()
    expect_true(all(c("universe", "obs_ts", "package", "version", "sha256",
                      "record_md5", "removed", "record") %in% names(hist)))
    expect_true(all(hist$universe %in% c("bioc", "bioc-release")))
    expect_true("BiocFileCache" %in% hist$package)
    expect_error(get_bioc_history(useLocal = "yes"))
})

test_that("registry tables are in the BBS shape", {
    skip_if_offline()
    bs <- get_bbs_table("build_summary", source = "registry")
    expect_identical(names(bs)[1:9],
                     c("package", "node", "stage", "version", "status",
                       "startedat", "endedat", "command", "report_md5"))
    expect_true(all(c("source", "universe", "git_branch", "check",
                      "r_version", "job", "log_url") %in% names(bs)))
    expect_false(anyDuplicated(bs[c("universe", "job")]) > 0)
    expect_true(all(bs$stage %in% c("buildsrc", "checksrc", "buildbin", "bioccheck")))
    expect_true(all(bs$status %in% c("OK", "WARNINGS", "ERROR")))
    expect_false(any(is.na(bs$git_branch)))
    info <- get_bbs_table("info", source = "registry")
    expect_false(any(grepl("\\n", info$Maintainer)))
})

test_that("all source stacks BBS and registry", {
    skip_if_offline()
    bbs <- get_bbs_table("info", source = "bbs")
    registry <- get_bbs_table("info", source = "registry")
    all_info <- get_bbs_table("info", source = "all")
    expect_identical(nrow(all_info), nrow(bbs) + nrow(registry))
    expect_setequal(unique(all_info$source), c("BBS", "r-universe"))
    # BBS table itself is not modified
    expect_false("source" %in% names(get_bbs_table("info", source = "bbs")))
    prop <- suppressMessages(get_bbs_table("propagation_status", source = "all"))
    expect_identical(prop, get_bbs_table("propagation_status", source = "bbs"))
    expect_identical(names(get_all_bbs_tables(source = "registry")),
                     c("build_summary", "info"))
})

test_that("set_build_source and get_build_source", {
    old <- options(BiocBuildReporter.source = NULL)
    on.exit(options(old))
    expect_identical(get_build_source(), "registry")
    expect_error(set_build_source("NotValid"))
    expect_error(set_build_source())

    prev <- set_build_source("bbs")
    expect_identical(prev, "registry")
    expect_identical(get_build_source(), "bbs")
    expect_true(all(c("build_summary", "info", "propagation_status") %in%
                    ls(.bbs_cache)))

    # every query function reports the current source
    expect_message(get_package_release_info("BiocFileCache"),
                   "Using build data source 'bbs'")

    skip_if_offline()
    prev <- set_build_source("registry")
    expect_identical(prev, "bbs")
    expect_identical(get_build_source(), "registry")
    expect_true(all(c("registry:build_summary", "registry:info") %in%
                    ls(.bbs_cache)))
    expect_message(get_package_release_info("BiocFileCache"),
                   "Using build data source 'registry'")
    res <- suppressMessages(get_package_build_results("BiocFileCache"))
    expect_true("linux-devel-x86_64" %in% res$node)
    expect_silent(suppressMessages(list_all_builders()))
    rpt <- suppressMessages(get_build_report("2026-12-01", branch = "devel",
                                             builder = "linux-devel-x86_64"))
    expect_false(any(is.na(rpt$stage)))
    expect_true(all(rpt$git_branch == "devel"))
    fail <- suppressMessages(get_failing_packages("devel", "linux-devel-x86_64"))
    expect_true(all(fail$git_branch == "devel"))
})

test_that("registry tables are saved and reused across sessions", {
    skip_if_offline()
    bs <- suppressMessages(get_bbs_table("build_summary", source = "registry"))
    files <- .registryTableFiles()
    expect_true(all(file.exists(unlist(files[c("build_summary", "info", "stamp")]))))
    expect_identical(readLines(files$stamp), .historyStamp())

    # a new session: nothing in the session cache, tables read from disk
    .clearRegistryTables()
    expect_message(bs2 <- get_bbs_table("build_summary", source = "registry"),
                   "Reading saved registry")
    expect_equal(bs2, bs, ignore_attr = TRUE)

    # tables built from a different history file are not reused
    writeLines("not-the-history-md5", files$stamp)
    .clearRegistryTables()
    expect_null(.readRegistryTables())
    expect_message(get_bbs_table("info", source = "registry"),
                   "building registry")
    expect_identical(readLines(files$stamp), .historyStamp())
})

test_that("get_package_history", {
    skip_if_offline()
    expect_error(get_package_history())
    expect_error(get_package_history(c("BiocFileCache", "AnnotationHub")))
    expect_error(get_package_history("BiocFileCache", source = "bogus"))
    expect_null(suppressMessages(get_package_history("NotAValidPackage")))
    expect_message(get_package_history("BiocFileCache"),
                   "Using build data source 'all'")

    ph <- suppressMessages(get_package_history("BiocFileCache"))
    expect_setequal(unique(ph$source), c("BBS", "r-universe"))
    expect_identical(names(ph)[1:4], c("source", "package", "version", "git_branch"))
    expect_true(all(ph$package == "BiocFileCache"))
    expect_false(any(is.na(ph$git_branch)))
    expect_false(is.unsorted(rev(ph$endedat)))
    expect_true(all(is.na(ph$job[ph$source == "BBS"])))

    reg <- suppressMessages(get_package_history("BiocFileCache", branch = "devel",
                                                source = "registry"))
    expect_true(all(reg$source == "r-universe"))
    expect_true(all(reg$git_branch == "devel"))

    bbs <- suppressMessages(get_package_history("BiocFileCache", source = "bbs"))
    expect_true(all(bbs$source == "BBS"))
    expect_null(suppressMessages(get_package_history("BiocFileCache",
                                                     branch = "NotABranch")))
})

test_that("stacked all tables are kept for the session", {
    skip_if_offline()
    BiocBuildReporter:::.clearRegistryTables()
    a1 <- suppressMessages(get_bbs_table("info", source = "all"))
    expect_true(exists("all:info", envir = BiocBuildReporter:::.bbs_cache))
    expect_message(a2 <- get_bbs_table("info", source = "all"),
                   "Using cached table 'all:info'")
    expect_identical(a1, a2)
    expect_setequal(unique(a2$source), c("BBS", "r-universe"))

    # re-reading either source drops the stacked table
    suppressMessages(get_bbs_table("info", source = "bbs", updateLocal = TRUE))
    expect_false(exists("all:info", envir = BiocBuildReporter:::.bbs_cache))
    suppressMessages(get_bbs_table("info", source = "all"))
    BiocBuildReporter:::.clearRegistryTables()
    expect_false(exists("all:info", envir = BiocBuildReporter:::.bbs_cache))

    # propagation_status is not stacked
    suppressMessages(get_bbs_table("propagation_status", source = "all"))
    expect_false(exists("all:propagation_status",
                        envir = BiocBuildReporter:::.bbs_cache))
})
