# Internal character decoding helpers for RTF control words and escapes.

cw_param <- function(tok) {
  m <- regmatches(tok, regexpr("-?[0-9]+", tok))
  if (length(m) == 0L) {
    NA_integer_
  } else {
    as.integer(m)
  }
}

decode_unicode <- function(n) {
  if (is.na(n)) {
    return("")
  }
  if (n < 0L) {
    n <- n + 65536L # RTF uses signed 16-bit; wrap negatives
  }
  intToUtf8(n)
}

decode_hex <- function(hex2, encoding = "CP1252") {
  raw_byte <- as.raw(strtoi(hex2, base = 16L))
  iconv(rawToChar(raw_byte), from = encoding, to = "UTF-8", sub = "")
}

# Decode a run of bytes (possibly multi-byte characters) from `encoding`.
decode_hex_bytes <- function(bytes, encoding = "CP1252") {
  out <- iconv(rawToChar(bytes), from = encoding, to = "UTF-8", sub = "")
  if (is.na(out)) "" else out
}

# TRUE when iconv knows the encoding.
encoding_supported <- function(enc) {
  ok <- tryCatch(
    {
      iconv("a", from = enc, to = "UTF-8")
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  isTRUE(ok)
}

# Detect the character set declared at the start of the RTF: \ansicpgN (Windows
# code page), or \mac / \pc / \pca. Returns an iconv-compatible encoding
# string. Defaults to CP1252 (RTF spec default for \ansi), also when the
# declared code page is not supported by iconv.
detect_ansicpg <- function(rtf_text) {
  m <- regmatches(rtf_text, regexpr("\\\\ansicpg([0-9]+)", rtf_text, perl = TRUE))
  if (length(m) > 0L) {
    cp <- sub("\\\\ansicpg", "", m)
    enc <- switch(cp,
      "65001" = "UTF-8",
      "10000" = "MACINTOSH",
      paste0("CP", cp)
    )
    return(if (encoding_supported(enc)) enc else "CP1252")
  }
  head_txt <- substr(rtf_text, 1L, 300L)
  if (grepl("^\\s*\\{\\\\rtf[0-9]*\\s*\\\\mac(\\\\|\\s|$)", head_txt, perl = TRUE)) {
    return("MACINTOSH")
  }
  if (grepl("\\\\pca(\\\\|\\s|\\{|$)", head_txt, perl = TRUE)) {
    return("CP850")
  }
  if (grepl("\\\\pc(\\\\|\\s|\\{|$)", head_txt, perl = TRUE)) {
    return("CP437")
  }
  "CP1252"
}
