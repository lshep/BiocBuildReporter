local({
      maxAge <- 7  # days to refresh 
      tbls <- c("build_summary", "info", "propagation_status",
                "package_changes")
      bfc <- BiocFileCache::BiocFileCache(
          tools::R_user_dir("BiocBuildReporter", which = "cache"), ask = FALSE)
      numFiles <- BiocFileCache::bfccount(bfc)
      if (numFiles == 0L){
          return(invisible(NULL))
      }
      paths <- BiocFileCache::bfcinfo(bfc)$rpath
      age <- difftime(Sys.time(), file.info(paths)$mtime, units = "days")
      if (numFiles < length(tbls) || any(is.na(age) | age > maxAge)) {
          message("Refreshing cached BiocBuildReporter tables (older than ",
                  maxAge, " days)")
          suppressMessages({
              get_all_bbs_tables(updateLocal = TRUE, source = "bbs")
              get_bioc_history(updateLocal = TRUE)
          })
      }
  })

## the query tests check BBS builders, branches and dates; tests of the
## registry and "all" sources set their source explicitly
options(BiocBuildReporter.source = "bbs")
