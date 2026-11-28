# checksum_helpers.R
# Cross-platform validation of archived text-file checksums.
# Accept only exact byte matches or LF/CRLF equivalents.

validate_text_md5 <- function(path, expected_md5) {

  if (!file.exists(path) || dir.exists(path)) {
    stop("Input file not found: ", path)
  }

  if (length(expected_md5) != 1L ||
      is.na(expected_md5) ||
      !grepl("^[0-9a-fA-F]{32}$", expected_md5)) {
    stop("Invalid expected MD5 checksum.")
  }

  expected_md5 <- tolower(expected_md5)
  actual_md5 <- unname(tools::md5sum(path))

  # First check the original bytes.
  if (identical(actual_md5, expected_md5)) {
    message("MD5 verified: exact byte match.")
    return(invisible(TRUE))
  }

  # Read bytes without automatic newline conversion.
  bytes <- readBin(
    path,
    what = "raw",
    n = file.info(path)$size
  )

  if (any(bytes == as.raw(0L))) {
    stop("Checksum mismatch: file contains null bytes.")
  }

  content <- rawToChar(bytes)

  # Normalize CRLF to LF without changing other content.
  lf_content <- gsub(
    "\r\n", "\n", content,
    fixed = TRUE, useBytes = TRUE
  )

  # Reject unexpected standalone carriage returns.
  if (grepl("\r", lf_content,
            fixed = TRUE, useBytes = TRUE)) {
    stop("Checksum mismatch: unexpected carriage returns.")
  }

  crlf_content <- gsub(
    "\n", "\r\n", lf_content,
    fixed = TRUE, useBytes = TRUE
  )

  # Compute alternative hashes using temporary files.
  hash_text <- function(x) {
    tmp <- tempfile()
    on.exit(unlink(tmp), add = TRUE)
    writeBin(charToRaw(x), tmp)
    unname(tools::md5sum(tmp))
  }

  lf_md5 <- hash_text(lf_content)
  crlf_md5 <- hash_text(crlf_content)

  if (expected_md5 %in% c(lf_md5, crlf_md5)) {
    message("MD5 verified: LF/CRLF equivalent.")
    return(invisible(TRUE))
  }

  stop(
    "Checksum validation failed.\n",
    "File: ", path, "\n",
    "Expected MD5: ", expected_md5, "\n",
    "Actual MD5: ", actual_md5, "\n",
    "LF MD5: ", lf_md5, "\n",
    "CRLF MD5: ", crlf_md5,
    call. = FALSE
  )
}
