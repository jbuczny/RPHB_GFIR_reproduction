## =============================================================================
## download_sources.R
## Download the source material from where its publishers host it, so the
## repository does not need to redistribute it.
##
##   Data:       OSF project pndaw, folder "data" (view-only link given in the
##               article's Data Availability Statement)
##               https://osf.io/pndaw/?view_only=19e04c842d8645a5be77619845b6aaa2
##   Supplement: Taylor & Francis online supplement to the article
##               https://doi.org/10.1080/10810730.2024.2354370
##
## Files that already exist with the expected checksum are not downloaded
## again, so the pipeline also runs offline once the files are in place. Set
## options(gfir.force_download = TRUE) to download them again anyway.
##
## Checks:
##   * Data: MD5 of the downloaded file against (a) the MD5 that OSF reports
##     for the file and (b) the MD5 of the file this reproduction was built
##     on. A mismatch with (b) means the file on OSF has changed since then;
##     the pipeline continues, with a warning, because the comparison tables
##     will show what changed.
##   * Supplement: Taylor & Francis may block scripted downloads. The
##     supplement is only documentation (no script reads it), so a failed
##     download gives a message with manual instructions, not an error.
## =============================================================================

log_msg("Sources: download source material")

src <- list(
  osf_node      = "pndaw",
  osf_view_only = "19e04c842d8645a5be77619845b6aaa2",
  osf_folder    = "data",
  data_file     = "climatechange_students_collective_efficacy.csv",
  data_md5_ref  = "25d020dde12760698935642e7ed56037",
  supp_url      = paste0("https://www.tandfonline.com/action/downloadSupplement?",
                         "doi=10.1080%2F10810730.2024.2354370&file=uhcm_a_2354370_sm6461.docx"),
  supp_md5_ref  = "b3c77f770b3eb18053b17057f8757707"
)
force_download <- isTRUE(getOption("gfir.force_download", FALSE))
old_timeout <- options(timeout = max(300, getOption("timeout")))

dir.create(dirname(paths$raw_data),   recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(paths$supplement), recursive = TRUE, showWarnings = FALSE)

md5 <- function(file) unname(tools::md5sum(file))
have_file <- function(file, md5_ref) file.exists(file) && identical(md5(file), md5_ref)

## Append the view-only key to an OSF URL
with_key <- function(url) {
  paste0(url, if (grepl("\\?", url)) "&" else "?", "view_only=", src$osf_view_only)
}

## GET an OSF API v2 listing (follows pagination) and return its items
osf_list <- function(url) {
  items <- list()
  while (!is.null(url)) {
    tmp <- tempfile(fileext = ".json")
    utils::download.file(with_key(url), tmp, quiet = TRUE, mode = "wb")
    res <- jsonlite::fromJSON(tmp, simplifyVector = FALSE)
    items <- c(items, res$data)
    url <- res$links$`next`
    if (!is.null(url)) url <- sub("[?&]view_only=[^&]*", "", url)
  }
  items
}

download_log <- list()

## ---- Data (OSF) ------------------------------------------------------------------------

if (!force_download && have_file(paths$raw_data, src$data_md5_ref)) {
  log_msg("    data: present, checksum OK (not downloaded again)")
  download_log$data <- data.frame(file = src$data_file, status = "already present",
                                  md5 = src$data_md5_ref, md5_matches_reference = TRUE)
} else {
  data_ok <- tryCatch({
    root_items <- osf_list(sprintf("https://api.osf.io/v2/nodes/%s/files/osfstorage/", src$osf_node))
    folder <- Filter(function(x) x$attributes$kind == "folder" && x$attributes$name == src$osf_folder, root_items)
    if (length(folder) != 1) stop("folder '", src$osf_folder, "' not found in OSF storage")
    files <- Filter(function(x) x$attributes$kind == "file",
                    osf_list(folder[[1]]$relationships$files$links$related$href))
    if (!src$data_file %in% vapply(files, function(x) x$attributes$name, "")) {
      stop("'", src$data_file, "' not found in the OSF folder '", src$osf_folder, "'")
    }
    ## Download every file in the folder; the analysis uses only `data_file`
    for (f in files) {
      dest <- file.path(dirname(paths$raw_data), f$attributes$name)
      utils::download.file(with_key(f$links$download), dest, quiet = TRUE, mode = "wb")
      md5_osf <- f$attributes$extra$hashes$md5
      if (!is.null(md5_osf) && !identical(md5(dest), md5_osf)) {
        stop("download of '", f$attributes$name, "' is incomplete (MD5 differs from OSF's)")
      }
      log_msg("    data: downloaded ", f$attributes$name, " from OSF")
    }
    TRUE
  }, error = function(e) {
    message("    data: OSF download failed: ", conditionMessage(e))
    FALSE
  })
  if (!data_ok && !file.exists(paths$raw_data)) {
    stop("The data file is missing and could not be downloaded.\n",
         "Download '", src$data_file, "' from the 'data' folder of\n  ",
         with_key(sprintf("https://osf.io/%s/", src$osf_node)), "\n",
         "and save it as:\n  ", paths$raw_data, call. = FALSE)
  }
  same <- identical(md5(paths$raw_data), src$data_md5_ref)
  if (!same) {
    warning("The data file differs from the version this reproduction was built on ",
            "(MD5 ", src$data_md5_ref, "). Results may differ from the reported comparison.",
            call. = FALSE)
  }
  download_log$data <- data.frame(file = src$data_file,
                                  status = if (data_ok) "downloaded" else "download failed; existing file used",
                                  md5 = md5(paths$raw_data), md5_matches_reference = same)
}

## ---- Supplement (Taylor & Francis) ------------------------------------------------------

is_docx <- function(file) {
  file.exists(file) && file.size(file) > 0 &&
    identical(readBin(file, "raw", 4), as.raw(c(0x50, 0x4b, 0x03, 0x04))) &&
    "word/document.xml" %in% utils::unzip(file, list = TRUE)$Name
}
if (!force_download && have_file(paths$supplement, src$supp_md5_ref)) {
  log_msg("    supplement: present, checksum OK (not downloaded again)")
  download_log$supp <- data.frame(file = basename(paths$supplement), status = "already present",
                                  md5 = src$supp_md5_ref, md5_matches_reference = TRUE)
} else {
  tmp <- tempfile(fileext = ".docx")
  ok <- tryCatch({
    utils::download.file(src$supp_url, tmp, quiet = TRUE, mode = "wb",
                         headers = c("User-Agent" = paste0("R/", getRversion(), " (reproduction script)")))
    is_docx(tmp)
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (ok) {
    file.copy(tmp, paths$supplement, overwrite = TRUE)
    log_msg("    supplement: downloaded from Taylor & Francis")
  } else {
    message("    supplement: automatic download was refused (publisher sites often block scripts).\n",
            "    It is not needed to run the analysis. To keep a copy, open this link in a browser:\n      ",
            src$supp_url, "\n    and save the file as:\n      ", paths$supplement)
  }
  download_log$supp <- data.frame(
    file = basename(paths$supplement),
    status = if (ok) "downloaded" else if (file.exists(paths$supplement)) "download failed; existing file kept" else "not available",
    md5 = if (file.exists(paths$supplement)) md5(paths$supplement) else NA_character_,
    md5_matches_reference = file.exists(paths$supplement) && identical(md5(paths$supplement), src$supp_md5_ref))
}

dl <- do.call(rbind, download_log)
dl$checked_at <- format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
write.csv(dl, file.path(paths$out_logs, "source_files.csv"), row.names = FALSE)
options(old_timeout)
