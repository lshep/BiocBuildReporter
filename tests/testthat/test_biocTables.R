bs_cols <- c("package", "node", "stage", "version", "status", "startedat",
             "endedat", "command", "report_md5")
info_cols <- c("Package", "Version", "Maintainer", "MaintainerEmail", "git_url",
               "git_branch", "git_last_commit", "git_last_commit_date",
               "report_md5")

test_that("get_bioc_history", {

    hist <- get_bioc_history()
    expect_true(all(c("tbl", "data.frame") %in% class(hist)))
    expect_true(all(c("universe", "obs_ts", "package", "version", "sha256",
                      "record_md5", "removed", "record") %in% names(hist)))
    expect_true(all(hist$universe %in% c("bioc", "bioc-release")))
    expect_true("BiocFileCache" %in% hist$package)
    expect_error(get_bioc_history(useLocal = "yes"))
})

test_that("get_bioc_table", {

    expect_error(get_bioc_table("build_summary"))
    expect_error(get_bioc_table("bioc_info", c("BiocFileCache", "AnnotationHub")))
    expect_null(suppressMessages(get_bioc_table("bioc_info", "NotAValidPackage")))

    bs <- get_bioc_table("bioc_build_summary", "BiocFileCache")
    ## BBS columns first, in BBS order
    expect_identical(names(bs)[seq_along(bs_cols)], bs_cols)
    expect_true(all(c("source", "universe", "git_branch", "check", "r_version",
                      "job", "log_url") %in% names(bs)))
    expect_true(nrow(bs) > 0)
    expect_true(all(bs$package == "BiocFileCache"))
    expect_true(all(bs$source == "r-universe"))
    expect_false(anyDuplicated(bs[c("universe", "job")]) > 0)
    expect_true(all(bs$stage %in% c("buildsrc", "checksrc", "buildbin", "bioccheck")))
    expect_true(all(bs$status %in% c("OK", "WARNINGS", "ERROR")))
    expect_false(any(is.na(bs$git_branch)))
    expect_true(all(bs$startedat <= bs$endedat))

    info <- get_bioc_table("bioc_info", "BiocFileCache")
    expect_identical(names(info)[seq_along(info_cols)], info_cols)
    expect_true(all(info$Package == "BiocFileCache"))
    expect_true("devel" %in% info$git_branch)
    expect_false(any(is.na(info$git_branch)))
})

test_that("get_combined_table", {

    expect_error(get_combined_table("propagation_status"))
    expect_null(suppressMessages(get_combined_table("info", "NotAValidPackage")))

    cb <- get_combined_table("build_summary", "BiocFileCache")
    expect_true(all(c("BBS", "r-universe") %in% cb$source))
    expect_true(all(cb$package == "BiocFileCache"))
    expect_true(all(bs_cols %in% names(cb)))
    expect_true(all(is.na(cb$job[cb$source == "BBS"])))

    ci <- get_combined_table("info", "BiocFileCache")
    expect_true(all(c("BBS", "r-universe") %in% ci$source))
    expect_true(all(info_cols %in% names(ci)))
})

test_that("get_package_history", {

    expect_error(get_package_history())
    expect_error(get_package_history(c("BiocFileCache", "AnnotationHub")))
    expect_error(get_package_history("BiocFileCache", source = "bogus"))
    expect_null(suppressMessages(get_package_history("NotAValidPackage")))

    ph <- get_package_history("BiocFileCache")
    expect_true(all(c("BBS", "r-universe") %in% ph$source))
    expect_identical(names(ph)[1:4], c("source", "package", "version", "git_branch"))
    expect_false(any(is.na(ph$git_branch)))
    expect_false(is.unsorted(rev(ph$endedat)))

    ru <- get_package_history("BiocFileCache", branch = "devel",
                              source = "r-universe")
    expect_true(all(ru$source == "r-universe"))
    expect_true(all(ru$git_branch == "devel"))

    bbs <- get_package_history("BiocFileCache", source = "BBS")
    expect_true(all(bbs$source == "BBS"))
})

test_that("BBS and r-universe tables coexist", {

    bbs <- get_bbs_table("build_summary")
    ru <- get_bioc_table("bioc_build_summary", "BiocFileCache")
    full <- get_bioc_table("bioc_build_summary")
    expect_true(all(c("build_summary", "bioc_build_summary") %in%
                    ls(BiocBuildReporter:::.bbs_cache)))
    ## loading r-universe tables leaves the BBS table untouched
    expect_identical(get_bbs_table("build_summary"), bbs)
    expect_false("source" %in% names(bbs))
    expect_true(all(full$source == "r-universe"))
})

test_that("get_bbs_table source argument", {

    expect_error(get_bbs_table("info", source = "bogus"))
    expect_error(get_bbs_table("info", source = c("bbs", "all")))
    expect_error(get_bbs_table("propagation_status", source = "r-universe"))

    bbs <- get_bbs_table("info", source = "bbs")
    expect_false("source" %in% names(bbs))
    reg <- get_bbs_table("info", source = "r-universe")
    expect_identical(reg, get_bioc_table("bioc_info"))
    all_info <- get_bbs_table("info", source = "all")
    expect_setequal(unique(all_info$source), c("BBS", "r-universe"))
    expect_identical(nrow(all_info), nrow(bbs) + nrow(reg))

    ## "all" falls back to the BBS table for propagation_status
    prop <- suppressMessages(get_bbs_table("propagation_status", source = "all"))
    expect_identical(prop, get_bbs_table("propagation_status", source = "bbs"))

    tbls <- get_all_bbs_tables(source = "r-universe")
    expect_identical(names(tbls), c("build_summary", "info"))
})

test_that("option switches query functions to registry data", {

    old <- options(BiocBuildReporter.source = "r-universe")
    on.exit(options(old))

    expect_true(all(get_bbs_table("info")$source == "r-universe"))
    expect_true("linux-devel-x86_64" %in% list_all_builders())
    expect_true("devel" %in% get_latest_branches())

    rel <- get_package_release_info("BiocFileCache")
    expect_true("devel" %in% rel$git_branch)

    res <- get_package_build_results("BiocFileCache")
    expect_true(nrow(res) > 0)
    expect_true(all(res$git_branch == "devel"))
    expect_true("linux-devel-x86_64" %in% res$node)

    cnt <- package_error_count("BiocFileCache", branch = "devel")
    expect_true(all(cnt$count_total >= cnt$count_error))

    rpt <- get_build_report("2026-12-01", branch = "devel",
                            builder = "linux-devel-x86_64")
    expect_false(any(is.na(rpt$stage)))
    expect_true(all(rpt$git_branch == "devel"))

    fail <- get_failing_packages("devel", "linux-devel-x86_64")
    expect_true(all(fail$node == "linux-devel-x86_64"))
    expect_true(all(fail$git_branch == "devel"))
})

test_that("option 'all' combines BBS and registry in query functions", {

    old <- options(BiocBuildReporter.source = "all")
    on.exit(options(old))

    res <- get_package_build_results("BiocFileCache")
    expect_true(all(c("nebbiolo1", "linux-devel-x86_64") %in% res$node))
    expect_true(all(res$git_branch == "devel"))

    ## get_package_history always reads the BBS info for BBS branches
    ph <- get_package_history("BiocFileCache")
    expect_false(any(is.na(ph$git_branch)))
})
