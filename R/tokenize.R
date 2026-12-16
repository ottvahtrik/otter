#' Tokenize raw RTF text into a flat character vector
#'
#' Splits an RTF string into control words, control symbols, group braces, and
#' plain-text runs. Newlines are not tokenized (they are insignificant whitespace
#' in RTF between tokens).
#'
#' The text is matched by bytes, not characters. Every token boundary is an
#' ASCII character, so the tokens are the same, but one non-ASCII character in a
#' large file (such as a dash in a file with figures) no longer makes the time
#' grow with the square of the file size.
#'
#' @param rtf_text A single character string of raw RTF content.
#' @return A character vector; each element is one RTF token.
#' @keywords internal
rtf_tokenize <- function(rtf_text) {
  stopifnot(is.character(rtf_text), length(rtf_text) == 1L)
  rtf_text <- enc2utf8(rtf_text)
  # 4 backslashes in R string → [\\] in regex → matches 1 literal backslash
  pat <- paste(
    "[\\\\][a-zA-Z]+-?[0-9]*[ \t]?",  # control word: \word, \word123, \word123<sp>
    # control symbol: \' \\ \{ \} \~ \- \_ \* etc. (with all bytes of a UTF-8 character)
    "[\\\\][^a-zA-Z\r\n][\\x80-\\xBF]*",
    "[{}]",                             # group open / close
    "[^\\\\{}\r\n]+",                  # plain text: any run without \ { } newlines
    sep = "|"
  )
  tokens <- regmatches(rtf_text, gregexpr(pat, rtf_text, perl = TRUE, useBytes = TRUE))[[1L]]
  Encoding(tokens) <- "UTF-8"
  tokens
}
