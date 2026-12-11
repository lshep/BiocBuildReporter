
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
    skip_if_not_installed("duckdb")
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

test_that("all source stacks BBS and registry", {
    skip_if_not_installed("duckdb")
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
    expect_identical(get_build_source(), "bbs")
    expect_error(set_build_source("NotValid"))
    expect_error(set_build_source())

    prev <- set_build_source("bbs")
    expect_identical(prev, "bbs")
    expect_identical(get_build_source(), "bbs")
    expect_true(all(c("build_summary", "info", "propagation_status") %in%
                    ls(.bbs_cache)))

    # every query function reports the current source
    expect_message(get_package_release_info("BiocFileCache"),
                   "Using build data source 'bbs'")

    skip_if_not_installed("duckdb")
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
})
