## File for Internal Helpers

remote_url_base <- "https://mghp.osn.xsede.org/bir190004-bucket01/BiocBuildReports/"

## r-universe package history published by the bioc-registry
## (https://github.com/seandavi/bioc-infrastructure, packages/registry/docs/api.md).
## NOTE: the registry documents that this hostname will change; update here.
ru_url_base <- "https://bioc-registry.seandavi.workers.dev/data/history/"

## tables that are not read from the BBS bucket: name -> remote url
ru_tables <- c(package_changes = paste0(ru_url_base, "package_changes.parquet"))

.remoteUrl <- function(tblname){
    if (tblname %in% names(ru_tables))
        ru_tables[[tblname]]
    else
        paste0(remote_url_base, tblname, ".parquet")
}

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
    fpath <- .remoteUrl(tblname)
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
        
    }else if (tblname %in% names(ru_tables)){

        ## served over https with Range support; arrow reads the url directly
        message(sprintf("reading '%s' parquet file...", tblname))
        url <- .remoteUrl(tblname)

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
