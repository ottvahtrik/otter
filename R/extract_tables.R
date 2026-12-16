# RTF destination groups to skip entirely - these may contain text that must
# not bleed into cell data or titles. Starred destinations (\*) are also
# skipped. Page header/footer groups are not skipped: their text is captured
# as title / footnote lines (see .HEADER_DEST / .FOOTER_DEST).
.KNOWN_DEST <- c( # nolint: object_name_linter
  "\\fonttbl", "\\colortbl", "\\stylesheet",
  "\\info", "\\listtable", "\\listoverridetable",
  "\\rsidtbl", "\\revtbl", "\\pict", "\\object",
  "\\footnote", "\\comment", "\\annotation", "\\fldinst"
)
.HEADER_DEST <- c("\\header", "\\headerl", "\\headerr", "\\headerf") # nolint: object_name_linter
.FOOTER_DEST <- c("\\footer", "\\footerl", "\\footerr", "\\footerf") # nolint: object_name_linter

# Lines that are only page numbering ("Page 1 of 3", "Page  of ", "1 of 3").
# With `bare = TRUE` (page header / footer text) a lone number also counts:
# it is a page-number field. In body text a lone number ("2024", a footnote
# marker "1") is real content.
is_page_number_line <- function(x, bare = FALSE) {
  x <- trimws(x)
  pat <- "^(page\\s*[0-9]*\\s*((of|/)\\s*[0-9]*)?|[0-9]+\\s*(of|/)\\s*[0-9]+)$"
  hit <- grepl(pat, x, ignore.case = TRUE, perl = TRUE)
  if (bare) hit <- hit | grepl("^[0-9]+$", x, perl = TRUE)
  hit
}

# Split text on line breaks, trim, and drop empty and page-number lines.
text_to_lines <- function(text, bare = FALSE) {
  if (length(text) == 0L) {
    return(character(0))
  }
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))
  # Non-breaking spaces (\u00A0) are often used by SAS for blank spacer
  # paragraphs, so they count as whitespace here.
  lines <- gsub("^[[:space:]\u00A0]+|[[:space:]\u00A0]+$", "", lines)
  lines[nzchar(lines) & !is_page_number_line(lines, bare)]
}

# A title line that numbers the output, such as "Table 14.1.1 ...".
is_numbered_title <- function(x) {
  pat <- "^(table|listing|figure|appendix)\\s+([a-z][.-]?)?[0-9]"
  grepl(pat, x, ignore.case = TRUE, perl = TRUE)
}

# Splits title lines that start the same into the shared text (`stem`) and the
# different ends (`rest`). The cut is after the last shared ":" or dash, or
# else after at least three shared words. NULL when there is no such cut.
split_stem <- function(lines) {
  words <- strsplit(lines, "[[:space:]]+")
  # Every line must keep at least one word of its own.
  len <- min(lengths(words)) - 1L
  same <- vapply(seq_len(len), function(i) {
    length(unique(vapply(words, `[[`, "", i))) == 1L
  }, logical(1L))
  n <- sum(cumprod(same))
  head <- words[[1L]][seq_len(n)]
  sep <- grep("(:|^[-\u2013\u2014])$", head)
  if (length(sep) > 0L) {
    n <- max(sep)
  } else if (n < 3L) {
    return(NULL)
  }
  stem <- sub("[[:space:]:,;(\u2013\u2014-]+$", "", paste(head[seq_len(n)], collapse = " "))
  if (!nzchar(stem)) {
    return(NULL)
  }
  rest <- vapply(words, function(w) paste(w[-seq_len(n)], collapse = " "), character(1L))
  list(stem = stem, rest = rest)
}

# A title is often centred, with other lines left-aligned. The title starts at
# the numbered line, or else at the first centred line. Left-aligned lines below
# it are split labels and move to the table's `labels` when `split_labels` is
# TRUE. Lines above it that are not centred are running header lines and are
# dropped.
move_left_labels <- function(tables, centred, left, split_labels) {
  lapply(tables, function(tb) {
    first <- which(is_numbered_title(tb$title))[1L]
    if (is.na(first)) first <- which(tb$title %in% centred)[1L]
    if (is.na(first) || !tb$title[[first]] %in% centred) {
      return(tb)
    }
    own <- split_labels & seq_along(tb$title) > first & tb$title %in% setdiff(left, centred)
    tb$labels <- tb$title[own & !is_continued_line(tb$title)]
    above <- seq_along(tb$title) < first & !tb$title %in% centred
    tb$title <- tb$title[!own & !above]
    tb
  })
}

is_continued_line <- function(x) {
  grepl("^\\(?cont(inued|'d|\\.)?\\)?$", x, ignore.case = TRUE, perl = TRUE)
}

# One output can be split into several tables, for example by type of adverse
# event, with the split label among the title lines. Tables that share a
# title number ("Table 14.3.1"), and tables without any number, are compared: lines found in all of them stay in
# the title, the other lines move to the table's `labels`.
# Of a line that only ends differently, the shared start stays in the title.
move_split_labels <- function(tables) {
  key <- vapply(tables, function(tb) {
    words <- strsplit(tb$title[is_numbered_title(tb$title)][1L], "[[:space:]]+")[[1L]]
    tolower(sub("[:.,-]+$", "", paste(words[1:2], collapse = " ")))
  }, character(1L))
  key[!vapply(tables, function(tb) any(is_numbered_title(tb$title)), logical(1L))] <- ""
  for (k in unique(key)) {
    part <- which(key %in% k)
    if (length(part) < 2L) next
    titles <- lapply(tables[part], `[[`, "title")
    common <- Reduce(intersect, titles)
    own <- lapply(titles, function(x) {
      x <- setdiff(x, common)
      x[!is_continued_line(x)]
    })
    # Lines at the same position in each part can share their start.
    stems <- character(0)
    if (length(unique(lengths(own))) == 1L) {
      for (j in seq_along(own[[1L]])) {
        lines <- vapply(own, `[[`, "", j)
        cut <- split_stem(lines)
        if (is.null(cut)) next
        for (p in seq_along(part)) {
          titles[[p]][titles[[p]] == lines[[p]]] <- cut$stem
          own[[p]][[j]] <- cut$rest[[p]]
        }
        stems <- c(stems, cut$stem)
      }
    }
    # Different numbered lines with no shared start are different outputs.
    numbered <- unlist(own)[is_numbered_title(unlist(own))]
    # Tables with no line in common are different outputs, too.
    if (length(numbered) > 0L || length(c(common, stems)) == 0L) next
    for (p in seq_along(part)) {
      i <- part[[p]]
      tables[[i]]$title <- unique(titles[[p]][titles[[p]] %in% c(common, stems)])
      if (length(own[[p]]) == 0L) next
      tables[[i]]$labels <- c(tables[[i]]$labels, own[[p]])
    }
  }
  tables
}

# Page headers often start with running lines (sponsor, protocol, status) above
# the real title. When a title line is numbered ("Table 14.1.1 ..."), drop the
# page header lines above it. Without a numbered line nothing can be told apart,
# so all lines are kept. `body_lines` (title lines from outside the page header)
# are always kept.
drop_running_header <- function(header_lines, body_lines = character(0)) {
  first <- which(is_numbered_title(header_lines))
  if (length(first) > 0L) {
    header_lines <- header_lines[first[[1L]]:length(header_lines)]
  } else if (any(is_numbered_title(body_lines))) {
    header_lines <- character(0)
  }
  unique(c(header_lines, body_lines))
}

#' Extract table rows, titles and footnotes from a tokenized RTF stream
#'
#' State machine over the token vector produced by [rtf_tokenize()].
#'
#' Text outside tables is collected as paragraphs. Paragraphs before a table
#' become its title, paragraphs after it its footnotes. Text in page header
#' (`\header*`) groups is added to every table's title, without the lines above
#' a numbered title ("Table 1 ..."). Text in page footer (`\footer*`) groups is
#' added to every table's footnotes. Rows that are neither
#' header nor body rows (typically single-cell rows spanning the table width)
#' count as title lines when they come before the table and as footnote lines
#' when they come after its last body row.
#'
#' Rows separated only by formatting, page breaks, or a repeat of the
#' current table's title belong to the same table (pagination). Any other
#' text between rows starts a new table.
#'
#' @param tokens Character vector from [rtf_tokenize()].
#' @param hex_encoding iconv-compatible encoding used to decode `\'XX` hex
#'   escapes. Detected from `\ansicpgN` by `detect_ansicpg()`. **Default:** `"CP1252"`.
#' @param split_labels Logical scalar. If `TRUE`, split labels are moved from the
#'   titles to the `labels` of each table. Always done for figures. **Default:** `FALSE`
#' @return A list with:
#'   * `header_rows` / `body_rows`: lists of character vectors (one per row;
#'     one element per cell) with all tables merged.
#'   * `title` / `footnotes`: character vectors of lines, all tables merged.
#'   * `all_tables`: list of per-table
#'     `list(header_rows, body_rows, title, footnotes)`.
#' @keywords internal
rtf_extract_tables <- function(tokens, hex_encoding = "CP1252", split_labels = FALSE) {
  n <- length(tokens)

  # --- state ---
  state <- "OUTSIDE"
  group_depth <- 0L
  skip_depth <- -1L
  prev_open_brace <- FALSE

  # --- page header / footer capture ---
  hf_depth <- -1L
  hf_kind <- ""
  hf_parts <- character(0)
  header_lines <- character(0)
  footer_lines <- character(0)

  # --- paragraphs outside tables ---
  para_parts <- character(0)
  para_text <- character(0) # one entry per line
  para_after_row <- integer(0) # number of rows completed before the line
  para_page <- integer(0) # page counter when the line was written
  page_no <- 0L

  # --- row-level ---
  in_row_def <- FALSE
  row_is_header <- FALSE
  row_has_vertalb <- FALSE
  row_has_vertalt <- FALSE

  # --- per-cell merge queues ------------------------------------------------
  # Filled during the row definition phase (one entry per \cellx encountered).
  # Consumed in order at each \cell during the content phase.
  # h_merge_q: TRUE = \clmrg horizontal-merge continuation (emit "")
  # v_merge_q: TRUE = \clvmrg vertical-merge continuation (emit "")
  h_merge_q <- logical(0)
  v_merge_q <- logical(0)
  h_pend <- FALSE # pending flag for the cell currently being defined
  v_pend <- FALSE
  cell_out_idx <- 0L # next \cell index (1-based) within current row
  cellx_cur <- integer(0) # right edges (\cellxN) of the current row's cells

  # --- accumulation ---
  cell_parts <- character(0)
  current_row <- list()
  all_rows <- list()
  row_hdr_flags <- logical(0)
  row_cell_counts <- integer(0)
  row_pages <- integer(0)
  row_sects <- integer(0)
  sect_no <- 0L
  sect_header <- list() # page header lines per section number (name = "0", "1", ...)
  sect_footer <- list()

  # --- alignment ---
  align <- "l" # \ql, \qc, \qr or \qj of the current paragraph; \pard resets
  centred_lines <- character(0)
  left_lines <- character(0)
  hf_start <- 1L # first element of hf_parts in the current header paragraph

  # --- pictures (figures) ---
  # For each page with a picture: lines and rows completed before the picture.
  pict_para <- list()
  pict_row <- list()
  pict_sect <- integer(0)

  # --- unicode handling ---
  uc_skip <- 1L
  skip_uc_n <- 0L
  hi_surrogate <- NA_integer_ # pending high half of a surrogate pair
  hex_pending <- FALSE
  hex_drop <- FALSE # pending \'XX is a \uN fallback character: drop it
  hex_buf <- raw(0) # \'XX bytes of the current run, decoded together
  hidden_depth <- -1L # group depth where hidden text (\v) started, or -1

  # Decode the buffered \'XX run in one piece, so multi-byte code pages
  # (e.g. CP932, CP936) get lead and trail byte together.
  take_hex <- function() {
    if (length(hex_buf) == 0L) {
      return(character(0))
    }
    bytes <- hex_buf[hex_buf != as.raw(0L)]
    hex_buf <<- raw(0)
    if (length(bytes) == 0L) {
      return(character(0))
    }
    decode_hex_bytes(bytes, hex_encoding)
  }

  # Decode one text-bearing token into the characters it represents.
  # Returns character(0) for tokens that carry no text (formatting words).
  decode_text <- function(t, trimmed) {
    # A \'XX run ends at the first token that is not part of it.
    if (length(hex_buf) > 0L && !hex_pending && trimmed != "\\'") {
      return(c(take_hex(), decode_text_token(t, trimmed)))
    }
    decode_text_token(t, trimmed)
  }

  decode_text_token <- function(t, trimmed) {
    # Hidden text (\v ... \v0, or until the group ends) is not cell content.
    if (trimmed == "\\v" || trimmed == "\\v1") {
      hidden_depth <<- group_depth
      return(character(0))
    }
    if (trimmed == "\\v0" || trimmed == "\\plain") {
      hidden_depth <<- -1L
      return(character(0))
    }
    if (hidden_depth >= 0L) {
      return(character(0))
    }
    # Nested tables are flattened into the cell that holds them.
    if (trimmed == "\\nestcell") {
      return(" ")
    }
    if (trimmed == "\\nestrow") {
      return("\n")
    }
    special <- switch(trimmed,
      "\\tab" = "\t",
      "\\endash" = "\u2013",
      "\\emdash" = "\u2014",
      "\\bullet" = "\u2022",
      "\\lquote" = "\u2018",
      "\\rquote" = "\u2019",
      "\\ldblquote" = "\u201C",
      "\\rdblquote" = "\u201D",
      "\\\\" = "\\",
      "\\{" = "{",
      "\\}" = "}",
      "\\~" = "\u00A0", # non-breaking space
      "\\_" = "\u2011", # non-breaking hyphen
      "\\-" = "", # optional hyphen
      NULL
    )
    if (!is.null(special)) {
      return(special)
    }
    if (grepl("^\\\\uc[0-9]", trimmed, perl = TRUE)) {
      uc_skip <<- cw_param(trimmed)
      if (is.na(uc_skip)) uc_skip <<- 1L
      return(character(0))
    }
    if (grepl("^\\\\u-?[0-9]", trimmed, perl = TRUE)) {
      skip_uc_n <<- uc_skip
      n <- cw_param(trimmed)
      if (!is.na(n) && n < 0L) n <- n + 65536L
      # Characters above U+FFFF come as a surrogate pair of two \u codes.
      if (!is.na(n) && n >= 55296L && n <= 56319L) {
        hi_surrogate <<- n
        return(character(0))
      }
      if (!is.na(n) && n >= 56320L && n <= 57343L) {
        hi <- hi_surrogate
        hi_surrogate <<- NA_integer_
        if (is.na(hi)) {
          return("")
        }
        return(intToUtf8(65536L + (hi - 55296L) * 1024L + (n - 56320L)))
      }
      hi_surrogate <<- NA_integer_
      return(decode_unicode(n))
    }
    if (trimmed == "\\'" || t == "\\'") {
      hex_pending <<- TRUE
      # A \'XX escape directly after \uN is (part of) its ANSI fallback,
      # which counts as one of the \ucN characters to skip.
      hex_drop <<- skip_uc_n > 0L
      if (hex_drop) skip_uc_n <<- skip_uc_n - 1L
      return(character(0))
    }
    if (startsWith(t, "\\")) {
      return(character(0))
    }
    if (hex_pending) {
      hex_pending <<- FALSE
      drop <- hex_drop
      hex_drop <<- FALSE
      if (nchar(t) >= 2L && grepl("^[0-9A-Fa-f]{2}", t, perl = TRUE)) {
        rest <- substr(t, 3L, nchar(t))
        if (drop) {
          return(rest)
        }
        hex_buf <<- c(hex_buf, as.raw(strtoi(substr(t, 1L, 2L), base = 16L)))
        # Text that follows the two hex digits in the same token comes after
        # the decoded character, so decode the run first.
        if (nzchar(rest)) {
          return(c(take_hex(), rest))
        }
        return(character(0))
      }
      # malformed/split hex escape - silently drop
      return(character(0))
    }
    if (skip_uc_n > 0L) {
      n_chars <- nchar(t)
      out <- if (n_chars > skip_uc_n) substr(t, skip_uc_n + 1L, n_chars) else character(0)
      skip_uc_n <<- max(0L, skip_uc_n - n_chars)
      return(out)
    }
    t
  }

  reset_text_state <- function() {
    hex_pending <<- FALSE
    hex_drop <<- FALSE
    hex_buf <<- raw(0)
    skip_uc_n <<- 0L
    hi_surrogate <<- NA_integer_
  }

  note_alignment <- function(parts) {
    lines <- text_to_lines(paste(parts, collapse = ""))
    if (align == "c") {
      centred_lines <<- c(centred_lines, lines)
    } else if (align == "l") {
      left_lines <<- c(left_lines, lines)
    }
  }

  flush_para <- function() {
    para_parts <<- c(para_parts, take_hex())
    lines <- text_to_lines(paste(para_parts, collapse = ""))
    note_alignment(para_parts)
    if (length(lines) > 0L) {
      para_text <<- c(para_text, lines)
      para_after_row <<- c(para_after_row, rep(length(all_rows), length(lines)))
      para_page <<- c(para_page, rep(page_no, length(lines)))
    }
    para_parts <<- character(0)
    reset_text_state()
  }

  flush_hf <- function() {
    hf_parts <<- c(hf_parts, take_hex())
    note_alignment(hf_parts[seq_along(hf_parts) >= hf_start])
    lines <- text_to_lines(paste(hf_parts, collapse = ""), bare = TRUE)
    key <- as.character(sect_no)
    if (hf_kind == "header") {
      header_lines <<- c(header_lines, lines)
      sect_header[[key]] <<- unique(c(sect_header[[key]], lines))
    } else {
      footer_lines <<- c(footer_lines, lines)
      sect_footer[[key]] <<- unique(c(sect_footer[[key]], lines))
    }
    hf_parts <<- character(0)
    hf_depth <<- -1L
    reset_text_state()
  }

  # TRUE for tokens that carry cell text (not formatting words).
  is_text_token <- function(t, trimmed) {
    if (startsWith(t, "\\")) {
      return(grepl("^\\\\(u-?[0-9]|'|tab$|endash$|emdash$|bullet$|lquote$|rquote$|ldblquote$|rdblquote$|[\\\\{}~_])", trimmed, perl = TRUE))
    }
    nzchar(trimws(t))
  }

  end_row_def <- function() {
    in_row_def <<- FALSE
    # r2rtf heuristic: header rows use \clvertalb, body rows use \clvertalt
    if (!row_is_header && row_has_vertalb && !row_has_vertalt) {
      row_is_header <<- TRUE
    }
  }

  start_row_def <- function() {
    in_row_def <<- TRUE
    row_is_header <<- FALSE
    row_has_vertalb <<- FALSE
    row_has_vertalt <<- FALSE
    h_merge_q <<- logical(0)
    v_merge_q <<- logical(0)
    h_pend <<- FALSE
    v_pend <<- FALSE
    cell_out_idx <<- 0L
    cellx_cur <<- integer(0)
  }

  for (i in seq_len(n)) {
    t <- tokens[[i]]
    trimmed <- sub("[ \t]+$", "", t, perl = TRUE)

    # -- Group depth ----------------------------------------------------------
    if (t == "{") {
      group_depth <- group_depth + 1L
      prev_open_brace <- TRUE
      next
    }
    if (t == "}") {
      if (hidden_depth >= 0L && group_depth == hidden_depth) hidden_depth <- -1L
      if (skip_depth >= 0L && group_depth == skip_depth) skip_depth <- -1L
      if (hf_depth >= 0L && group_depth == hf_depth) flush_hf()
      group_depth <- group_depth - 1L
      prev_open_brace <- FALSE
      next
    }

    # -- Named destination detection (retroactive group skip) -----------------
    if (prev_open_brace && skip_depth < 0L) {
      if (hf_depth < 0L && trimmed %in% c(.HEADER_DEST, .FOOTER_DEST)) {
        hf_depth <- group_depth
        hf_kind <- if (trimmed %in% .HEADER_DEST) "header" else "footer"
        hf_parts <- character(0)
        hf_start <- 1L
        prev_open_brace <- FALSE
        next
      }
      if (trimmed %in% .KNOWN_DEST) skip_depth <- group_depth
    }
    prev_open_brace <- FALSE

    if (hf_depth < 0L && trimmed %in% c("\\pict", "\\shppict")) {
      if (state == "OUTSIDE") flush_para()
      key <- as.character(page_no)
      if (is.null(pict_para[[key]])) {
        pict_para[[key]] <- length(para_text)
        pict_row[[key]] <- length(all_rows)
        pict_sect <- c(pict_sect, sect_no)
      }
    }
    # Some writers put \pict after other words in its group. The picture data
    # fills the rest of the group and is never text.
    if (trimmed == "\\pict" && skip_depth < 0L && group_depth > 1L) skip_depth <- group_depth

    if (trimmed == "\\*") {
      # {\*\dest ...}: skip the group that was just opened
      if (skip_depth < 0L) skip_depth <- group_depth
      next
    }

    if (skip_depth >= 0L && group_depth >= skip_depth) next

    if (trimmed == "\\pard") {
      align <- "l"
    } else if (trimmed %in% c("\\ql", "\\qc", "\\qr", "\\qj")) {
      align <- substr(trimmed, 3L, 3L)
    }

    # -- Page header / footer text --------------------------------------------
    if (hf_depth >= 0L) {
      if (trimmed %in% c("\\par", "\\line", "\\cell", "\\row")) {
        hf_parts <- c(hf_parts, take_hex())
        note_alignment(hf_parts[seq_along(hf_parts) >= hf_start])
        hf_parts <- c(hf_parts, "\n")
        hf_start <- length(hf_parts) + 1L
      } else {
        hf_parts <- c(hf_parts, decode_text(t, trimmed))
      }
      next
    }

    # -- OUTSIDE --------------------------------------------------------------
    if (state == "OUTSIDE") {
      if (trimmed == "\\trowd") {
        flush_para()
        state <- "IN_ROW"
        start_row_def()
        cell_parts <- character(0)
        current_row <- list()
      } else if (trimmed == "\\par") {
        flush_para()
      } else if (trimmed == "\\line") {
        para_parts <- c(para_parts, take_hex(), "\n")
      } else if (trimmed == "\\page" || trimmed == "\\sect") {
        flush_para()
        page_no <- page_no + 1L
        if (trimmed == "\\sect") sect_no <- sect_no + 1L
      } else {
        para_parts <- c(para_parts, decode_text(t, trimmed))
      }
      next
    }

    # -- IN_ROW ---------------------------------------------------------------

    if (in_row_def) {
      # Row definition phase: collect cell properties. The phase ends at
      # \pard or \intbl, or at the first cell text, \cell or \row (some
      # writers put cell text directly after the last \cellx). Word also
      # repeats the row properties just before \row, so \row can come in
      # this phase.
      ends_def <- trimmed %in% c("\\pard", "\\intbl", "\\cell", "\\row") ||
        is_text_token(t, trimmed)
      if (ends_def) {
        end_row_def()
        if (trimmed %in% c("\\pard", "\\intbl")) next
        # fall through to the cell content phase below
      }
    }
    if (in_row_def) {
      if (trimmed == "\\trhdr") {
        row_is_header <- TRUE
      } else if (trimmed == "\\clvertalb") {
        row_has_vertalb <- TRUE
      } else if (trimmed == "\\clvertalt") {
        row_has_vertalt <- TRUE
      } else if (trimmed == "\\clmgf") {
        h_pend <- FALSE
      } else if (trimmed == "\\clmrg") {
        h_pend <- TRUE
      } else if (trimmed == "\\clvmgf") {
        v_pend <- FALSE
      } else if (trimmed == "\\clvmrg") {
        v_pend <- TRUE
      } else if (grepl("^\\\\cellx", trimmed, perl = TRUE)) {
        # \cellxN marks the right boundary of the current cell definition.
        # Commit the pending merge flags and reset for the next cell.
        cellx_cur <- c(cellx_cur, cw_param(trimmed))
        h_merge_q <- c(h_merge_q, h_pend)
        v_merge_q <- c(v_merge_q, v_pend)
        h_pend <- FALSE
        v_pend <- FALSE
      } else if (trimmed == "\\trowd") {
        # Repeated \trowd in row definition block -- restart the row
        # properties. Cells already collected (Word repeats the row
        # definition after the cells) are kept.
        start_row_def()
      }
    } else {
      # Cell content phase

      if (trimmed == "\\cell") {
        cell_out_idx <- cell_out_idx + 1L
        is_cont <- (cell_out_idx <= length(h_merge_q) && h_merge_q[[cell_out_idx]]) ||
          (cell_out_idx <= length(v_merge_q) && v_merge_q[[cell_out_idx]])
        cell_parts <- c(cell_parts, take_hex())
        # Hidden text ends with the cell, so one missing \v0 cannot hide
        # the cells that follow.
        hidden_depth <- -1L
        cell_text <- trimws(paste(cell_parts, collapse = ""))
        # A cell that holds only (non-breaking) spaces is empty.
        if (!nzchar(gsub("[\\s\\x{00A0}]", "", cell_text, perl = TRUE))) {
          cell_text <- ""
        }
        note_alignment(cell_text)
        if (is_cont) {
          current_row <- c(current_row, list(""))
        } else {
          current_row <- c(current_row, list(cell_text))
        }
        cell_parts <- character(0)
        reset_text_state()
      } else if (trimmed == "\\row") {
        # Keep the cell edges, so spanning header cells can be placed on the
        # body grid (see rtf_to_df()).
        attr(current_row, "cellx") <- cellx_cur
        all_rows <- c(all_rows, list(current_row))
        row_hdr_flags <- c(row_hdr_flags, row_is_header)
        row_cell_counts <- c(row_cell_counts, length(current_row))
        row_pages <- c(row_pages, page_no)
        row_sects <- c(row_sects, sect_no)
        current_row <- list()
        cell_out_idx <- 0L
        state <- "OUTSIDE"
      } else if (trimmed == "\\trowd") {
        # New row definition mid-content (Word repeats the row definition
        # before \row). Keep header flags found so far.
        keep_hdr <- row_is_header
        keep_b <- row_has_vertalb
        keep_t <- row_has_vertalt
        start_row_def()
        row_is_header <- keep_hdr
        row_has_vertalb <- keep_b
        row_has_vertalt <- keep_t
      } else if (trimmed == "\\par" || trimmed == "\\line") {
        cell_parts <- c(cell_parts, take_hex(), "\n")
      } else {
        cell_parts <- c(cell_parts, decode_text(t, trimmed))
      }
      # All other control words (formatting: \fs, \f, \b, \i, \qc, \li, \ri,
      # \sb, \sa, \fi, \cf, \intbl, \pard, \plain, \clvertalb, etc.) -> skip
    }
  }
  if (hf_depth >= 0L) flush_hf()
  flush_para()
  if (state == "IN_ROW" && length(current_row) > 0L) {
    warning(
      "The RTF ends inside a table row; the last, incomplete row is ignored.",
      call. = FALSE
    )
  }

  header_lines <- unique(header_lines)
  footer_lines <- unique(footer_lines)

  n_rows <- length(all_rows)
  # A figure is a picture with no table around it: no row has two cells or
  # more. Its title is the text before the picture, its footnotes the text after.
  is_figure <- length(pict_para) > 0L && all(row_cell_counts <= 1L)

  # Header/footer lines in force for section `s`: the latest definition made in
  # section `s` or earlier.
  eff_lines <- function(lst, s) {
    keys <- as.integer(names(lst))
    keys <- keys[keys <= s]
    if (length(keys) == 0L) {
      return(character(0))
    }
    lst[[as.character(max(keys))]]
  }

  if (n_rows == 0L || is_figure) {
    after <- character(0)
    figures <- list(list(title = drop_running_header(header_lines)))
    if (is_figure) {
      cells <- lapply(all_rows, function(r) text_to_lines(as.character(unlist(r))))
      text <- c(para_text, unlist(cells))
      pos <- c(para_after_row + 0.5, rep(seq_len(n_rows), lengths(cells)))
      page <- as.character(c(para_page, rep(row_pages, lengths(cells))))
      # Position of the page's picture; text on a page without one is title.
      cut <- vapply(page, function(p) {
        if (is.null(pict_row[[p]])) Inf else pict_row[[p]] + 0.5
      }, numeric(1L))
      is_before <- pos < cut
      # A line in the same gap as the picture: compare with the line count.
      para <- seq_along(para_text)
      tie <- which(pos[para] == cut[para])
      is_before[tie] <- tie <= unlist(pict_para[page[tie]])
      order_pos <- order(pos)
      before <- text[order_pos][is_before[order_pos]]
      after <- text[order_pos][!is_before[order_pos]]
      # One title per page with a picture, so that split labels can be compared
      # as for tables. Text on a page without a picture belongs to the next
      # picture, or is a part of its own after the last one.
      before_page <- as.integer(page[order_pos][is_before[order_pos]])
      part <- findInterval(before_page - 1L, as.integer(names(pict_row))) + 1L
      n_parts <- max(length(pict_row), part)
      part_sect <- c(pict_sect, sect_no)
      figures <- lapply(seq_len(n_parts), function(p) {
        list(title = drop_running_header(eff_lines(sect_header, part_sect[[p]]), before[part == p]))
      })
    }
    # A figure has no rows, so its labels never need a column: always split.
    split_labels <- split_labels || is_figure
    figures <- move_left_labels(figures, centred_lines, left_lines, split_labels)
    if (split_labels) figures <- move_split_labels(figures)
    return(list(
      header_rows = list(), body_rows = list(),
      title = unique(unlist(lapply(figures, `[[`, "title"))),
      footnotes = unique(c(after, footer_lines)),
      labels = unique(unlist(lapply(figures, `[[`, "labels"))),
      all_tables = list()
    ))
  }

  # -- Post-loop: split rows into tables -------------------------------------
  # Text lines sitting between row k-1 and row k form the "gap" before row k.
  # When a page break falls inside the gap, lines before the break belong to
  # the previous page (footnotes) and lines after it to the next (title).
  # A gap whose title part is empty or repeats the current table's title is a
  # page continuation; otherwise row k starts a new table.
  row_group <- integer(n_rows)
  group_title_text <- list()
  # Text items with document positions: lines between rows get position
  # after_row + 0.5 so that they sort between the surrounding rows.
  title_items <- list() # per group: data.frame-like list(pos, text)
  foot_items <- list()

  add_items <- function(items, g, pos, text) {
    if (length(text) == 0L) {
      return(items)
    }
    if (length(items) < g || is.null(items[[g]])) {
      items[[g]] <- list(pos = numeric(0), text = character(0))
    }
    items[[g]]$pos <- c(items[[g]]$pos, rep_len(pos, length(text)))
    items[[g]]$text <- c(items[[g]]$text, text)
    items
  }

  group_lines <- function(lst, idx) {
    unique(unlist(lapply(unique(row_sects[idx]), function(s) eff_lines(lst, s))))
  }

  g <- 1L
  first_gap <- para_after_row == 0L
  group_title_text[[1L]] <- para_text[first_gap]
  title_items <- add_items(title_items, 1L, rep(0.5, sum(first_gap)), para_text[first_gap])
  row_group[[1L]] <- 1L

  for (k in seq_len(n_rows)[-1L]) {
    in_gap <- para_after_row == (k - 1L)
    gap_text <- para_text[in_gap]
    gap_page <- para_page[in_gap]
    pos <- rep(k - 0.5, length(gap_text))
    if (row_pages[[k]] > row_pages[[k - 1L]]) {
      is_title_part <- gap_page >= row_pages[[k]]
    } else {
      is_title_part <- rep(TRUE, length(gap_text))
    }
    title_part <- gap_text[is_title_part]
    foot_part <- gap_text[!is_title_part]

    # A new section with different page header text (SAS ODS RTF writes one
    # \header per table) starts a new table even with no text between rows.
    hdr_changed <- row_sects[[k]] > row_sects[[k - 1L]] &&
      length(eff_lines(sect_header, row_sects[[k]])) > 0L &&
      !identical(
        eff_lines(sect_header, row_sects[[k]]),
        eff_lines(sect_header, row_sects[[k - 1L]])
      )
    text_changed <- length(title_part) > 0L &&
      !identical(title_part, group_title_text[[g]])
    if (text_changed || hdr_changed) {
      g <- g + 1L
      group_title_text[[g]] <- title_part
      title_items <- add_items(title_items, g, pos[is_title_part], title_part)
    }
    # Footnote lines of the previous page stay with the table they follow.
    foot_items <- add_items(
      foot_items, row_group[[k - 1L]], pos[!is_title_part], foot_part
    )
    row_group[[k]] <- g
  }
  n_groups <- g

  trailing <- para_after_row == n_rows
  foot_items <- add_items(
    foot_items, n_groups, rep(n_rows + 0.5, sum(trailing)), para_text[trailing]
  )

  classify_rows <- function(idx) {
    hdr_flags <- row_hdr_flags[idx]
    cell_counts <- row_cell_counts[idx]
    non_hdr <- cell_counts[!hdr_flags]
    if (length(non_hdr) == 0L) {
      return(list(header_idx = idx[hdr_flags], body_idx = integer(0)))
    }
    # Under a header with several columns, one-cell rows (group labels,
    # footnotes) do not count, even when they outnumber the data rows.
    if (any(cell_counts[hdr_flags] > 1L) && any(non_hdr > 1L)) {
      non_hdr <- non_hdr[non_hdr > 1L]
    }
    freq_table <- table(non_hdr)
    max_freq <- max(freq_table)
    candidates <- as.integer(names(freq_table)[freq_table == max_freq])
    body_n <- max(candidates)
    list(
      header_idx = idx[hdr_flags],
      body_idx   = idx[!hdr_flags & cell_counts == body_n]
    )
  }

  row_lines <- function(r) {
    text_to_lines(as.character(unlist(all_rows[[r]])))
  }

  collect_lines <- function(items) {
    if (is.null(items)) {
      return(character(0))
    }
    unique(items$text[order(items$pos)])
  }

  all_tables <- vector("list", n_groups)
  for (gi in seq_len(n_groups)) {
    idx <- which(row_group == gi)
    cls <- classify_rows(idx)
    main_idx <- c(cls$header_idx, cls$body_idx)
    other_idx <- setdiff(idx, main_idx)
    last_body <- if (length(cls$body_idx) > 0L) max(cls$body_idx) else max(main_idx)
    first_main <- min(main_idx)

    for (r in other_idx[other_idx < first_main]) {
      title_items <- add_items(title_items, gi, r, row_lines(r))
    }
    for (r in other_idx[other_idx > last_body]) {
      foot_items <- add_items(foot_items, gi, r, row_lines(r))
    }

    # Rows with fewer cells inside the table (spanning group labels, such as
    # r2rtf `page_by` rows or SAS SOC rows) are body rows. Rows at a page
    # edge (footnote at the foot of a page, title at the top of the next)
    # are page furniture and go to the footnotes / title instead.
    body_idx <- cls$body_idx
    mid <- other_idx[other_idx >= first_main & other_idx <= last_body]
    row_key <- function(r) paste(row_lines(r), collapse = "\n")
    next_pg <- function(r) r < n_rows && row_pages[[r + 1L]] > row_pages[[r]]
    top_pg <- function(r) {
      r > 1L && r < n_rows && row_pages[[r]] > row_pages[[r - 1L]] &&
        row_hdr_flags[[r + 1L]]
    }
    # A row at a page edge is page furniture only when the same text also
    # sits elsewhere in the table's furniture (a footnote repeated on every
    # page ends up after the last body row on the last page). A lone
    # one-cell row at a page edge is more likely a group label.
    foot_keys <- vapply(other_idx[other_idx > last_body], row_key, character(1L))
    title_keys <- vapply(other_idx[other_idx < first_main], row_key, character(1L))
    mid_foot <- mid[vapply(mid, next_pg, logical(1L))]
    mid_title <- mid[vapply(mid, top_pg, logical(1L))]
    for (r in mid) {
      key <- row_key(r)
      others_foot <- c(foot_keys, vapply(setdiff(mid_foot, r), row_key, character(1L)))
      others_title <- c(title_keys, vapply(setdiff(mid_title, r), row_key, character(1L)))
      if (r %in% mid_foot && key %in% others_foot) {
        foot_items <- add_items(foot_items, gi, r, row_lines(r))
      } else if (r %in% mid_title && key %in% others_title) {
        title_items <- add_items(title_items, gi, r, row_lines(r))
      } else {
        body_idx <- c(body_idx, r)
      }
    }
    body_idx <- sort(body_idx)

    all_tables[[gi]] <- list(
      header_rows = all_rows[cls$header_idx],
      body_rows = all_rows[body_idx],
      title = drop_running_header(
        group_lines(sect_header, idx),
        collect_lines(if (length(title_items) >= gi) title_items[[gi]])
      ),
      footnotes = unique(c(
        collect_lines(if (length(foot_items) >= gi) foot_items[[gi]]),
        group_lines(sect_footer, idx)
      ))
    )
  }

  all_tables <- move_left_labels(all_tables, centred_lines, left_lines, split_labels)
  if (split_labels) all_tables <- move_split_labels(all_tables)
  all_tables <- lapply(all_tables, function(tb) {
    if (length(tb$labels) > 0L) {
      tb$body_rows <- lapply(tb$body_rows, `attr<-`, "label", paste(tb$labels, collapse = " "))
    }
    tb
  })

  # Global result (all tables merged) -- used when table_index is NULL.
  # Tables are merged when they have the same column count; tables with a
  # different count are left out and reported.
  widths <- vapply(all_tables, function(tb) {
    w <- vapply(tb$body_rows, length, integer(1L))
    if (length(w) == 0L) 0L else max(w)
  }, integer(1L))
  nrows_t <- vapply(all_tables, function(tb) length(tb$body_rows), integer(1L))
  keep_w <- NA_integer_
  if (any(widths > 0L)) {
    tot <- tapply(nrows_t[widths > 0L], widths[widths > 0L], sum)
    keep_w <- max(as.integer(names(tot)[tot == max(tot)]))
  }
  keep <- widths == keep_w
  keep[is.na(keep)] <- FALSE
  dropped_widths <- sort(unique(widths[widths > 0L & !keep]))

  list(
    header_rows = unlist(lapply(all_tables[keep], `[[`, "header_rows"), recursive = FALSE),
    body_rows   = unlist(lapply(all_tables[keep], `[[`, "body_rows"), recursive = FALSE),
    title       = unique(unlist(lapply(all_tables, `[[`, "title"))),
    footnotes   = unique(unlist(lapply(all_tables, `[[`, "footnotes"))),
    all_tables  = all_tables,
    dropped_widths = dropped_widths,
    kept_width  = keep_w
  )
}
