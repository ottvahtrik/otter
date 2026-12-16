#' Parse an RTF file and extract table body cells into a data frame
#'
#' Reads an RTF file and returns a `data.frame` of the body cell values, with
#' the table's title and footnotes attached as attributes.
#'
#' Header rows are detected automatically via `\trhdr` (explicit; Word/SAS) or via
#' cell vertical-alignment hints (`\clvertalb` / `\clvertalt`) used by [\{r2rtf\}](https://merck.github.io/r2rtf/).
#'
#' When `include_header = TRUE` and no header rows are auto-detected, the first
#' body row is promoted to column names and removed from the data (analogous to
#' `read.csv(header = TRUE)`).
#' Footnote and source rows are excluded by their cell count (they span the full
#' table width as a single cell).
#'
#' When an RTF file contains multiple logically distinct tables (separated by
#' paragraph text), use `table_index` to select a specific one. The default
#' (`NULL`) merges all tables into a single data frame, which is the correct
#' behaviour for paginated single-table outputs. Rows separated only by page
#' breaks, formatting, or a repeat of the table's title are treated as one
#' table.
#'
#' @section Title and footnotes:
#' The title and footnotes are returned as the `"title"` and `"footnotes"`
#' attributes of the data frame, read with `attr(df, "title")` and
#' `attr(df, "footnotes")`. Each is a character vector with one element per
#' line, or `character(0)` when none is found. They are collected from:
#'
#' * **Title:** text paragraphs before the table (as written by r2rtf or by
#'   SAS with `BODYTITLE`), page header text (SAS default), and single-cell
#'   rows above the column header.
#' * **Footnotes:** single-cell rows after the last body row (r2rtf
#'   footnotes), text paragraphs after the table (r2rtf source lines), and
#'   page footer text.
#'
#' Lines repeated on every page are kept once, and page-numbering lines such
#' as "Page 1 of 3" are dropped. With `table_index`, the attributes hold that
#' table's own title and footnotes; otherwise they combine those of all
#' tables. Page header and footer text applies to every table.
#'
#' Page headers can hold other lines above the title, such as the sponsor or
#' the protocol. When the title is numbered ("Table 14.1.1", "Listing 2",
#' "Figure 3", "Appendix A1"), the page header lines above it are left out.
#' Without a numbered title, all page header lines are returned.
#'
#' @section Split tables:
#' By default, split labels stay in the `"title"` attribute. With
#' `group_column = TRUE`, they are moved from the title to a new first column,
#' `group`, so each row keeps its label. They are found in two ways.
#'
#' A left-aligned line below a centred title (such as `r2rtf::rtf_subline()`
#' below `rtf_title()`) is a split label. This also works for a single table, and
#' it applies to any such line, for example a left-aligned "Safety Population".
#' The title starts at the numbered line, or else at the first centred line.
#' Lines above it that are not centred are left out.
#'
#' Then the parts are compared. One output can be split into several tables, for example by type of adverse
#' event, with a split label next to the title. When two or more tables share
#' the same title number (such as "Table 14.3.1"), title lines found in all of
#' them stay in the `"title"` attribute, and the other lines go to `group`. This
#' also applies with `table_index`. Tables without a title number are compared
#' with each other when they have at least one title line in common.
#'
#' A line that only ends differently, such as "Adverse Events - Cardiac", is cut:
#' the shared start stays in the title and the end goes to `group`. The cut is
#' after the last shared colon or dash, or else after at least three shared
#' words.
#'
#' @section Figures:
#' A file with a picture and no table gives an empty data frame (with a warning)
#' that still has the `"title"` and `"footnotes"` attributes. Text before the
#' picture is the title, and text after it is the footnotes. Split labels are
#' always in the `"group"` attribute and not in the title, whatever the value of
#' `group_column`, because there are no rows. They are found as for split tables:
#' each page with a picture is one part.
#'
#' @section Limitations:
#' `rtf_to_df()` reads the text of the table cells. It does not read the
#' layout or the formatting. Keep these points in mind:
#'
#' * **Text only.** Bold, italic, colours, borders and font changes are
#'   dropped. Cell values are always character strings.
#' * **Merged cells.** Cells merged with `\clmrg` or `\clvmrg` give empty
#'   cells after the first cell. A header label that spans several
#'   columns (a wider `\cellx`, as in r2rtf and SAS) goes to the first column
#'   it covers; the other columns of the span get the default names `V<n>`.
#' * **Rows with fewer cells.** Rows inside a table that have fewer cells than
#'   the body (group labels, such as r2rtf `page_by` or SAS group rows) are
#'   kept as body rows. The label is in the first column, and the other
#'   columns are empty. Rows above the header, and rows after the last body
#'   row, are read as title and footnote lines.
#' * **Page edges.** A one-cell row at the end or start of a page is a
#'   footnote or title only when the same text is repeated elsewhere in the
#'   table. A footnote that occurs once in the middle of a table is read as a
#'   body row.
#' * **Several tables.** With `table_index = NULL`, only the tables with the
#'   most common column count are merged. Other tables are left out, and a
#'   warning says so. Use `table_index` for those tables. A new table starts
#'   when the text between rows changes (not for page breaks or repeated
#'   titles), or when a new section has a different page header.
#' * **Header detection.** Header rows must carry `\trhdr`, or the r2rtf
#'   `\clvertalb` marker. Other files get no header rows. With
#'   `include_header = TRUE`, the first body row becomes the column names.
#' * **Nested tables, hidden text, fields.** A nested table is joined into the
#'   cell that holds it, as flat text. Hidden text (`\v`) is dropped, and
#'   hidden text ends at the end of its cell. Field codes (`\fldinst`) are
#'   dropped. Only the field result is kept.
#' * **Pictures and objects** (`\pict`, `\object`), footnotes of the RTF
#'   itself (`\footnote`) and comments are ignored.
#' * **Characters.** `\'XX` escapes use the code page from `\ansicpgN`
#'   (or `\mac`, `\pc`, `\pca`). If R cannot read that code page, CP1252 is
#'   used. Per-font character sets (`\fcharset`) are not used. Characters in
#'   the file itself must be in `encoding`. Writers that do not escape `{`,
#'   `}` or `\` in cell text (r2rtf 1.3.x) give wrong text for those
#'   characters, because the RTF file is already damaged.
#' * **Damaged files.** A file that ends inside a table row loses the last
#'   row, and a warning says so.
#' * **Titles and footnotes.** Lines are found by their position, not by
#'   their meaning. Page-number lines ("Page 1 of 3") are dropped, and so are
#'   lone numbers in page headers and footers. Check the `"title"` and
#'   `"footnotes"` attributes when the exact text matters.
#'
#' @param path Character scalar. Path to the `.rtf` file. The path must end with
#'   `.rtf` (in any letter case), or the function stops with an error.
#' @param include_header Logical scalar. If `TRUE`, column names
#'   are taken from the detected header row. When no header row is auto-detected,
#'   the first body row is used as column names and dropped from the data. **Default:** `FALSE`
#' @param header_row Integer scalar. Which header row to use as
#'   column names when `include_header = TRUE` and there are multiple detected header
#'   rows. Defaults to the last header row. Use `1L` for the first header row.
#'   A value larger than the number of header rows is an error, and a value
#'   with no detected header rows gives a warning. **Default:** `NULL`
#' @param encoding Character scalar. Encoding of the RTF file: `"UTF-8"` or
#'   `"latin1"`, in any letter case. Any other value is an error. Use `"latin1"`
#'   for older SAS RTF that is not UTF-8. It also reads Windows-1252 characters,
#'   such as long dashes and curly quotes. The five bytes that Windows-1252 does
#'   not define (81, 8D, 8F, 90, 9D) can appear as text such as `<81>`.
#'   **Default:** `"UTF-8"`
#' @param table_index Integer scalar. Index of the table to
#'   extract when the RTF contains multiple distinct tables. `1L` selects the
#'   first table, `2L` the second, etc. `NULL` merges all tables. **Default:** `NULL`
#' @param drop_empty_rows Logical scalar. If `TRUE`, body rows in which every
#'   cell is empty (such as blank spacer rows between groups) are removed.
#'   Rows with at least one non-empty cell are always kept. Rows are removed
#'   before the first body row is promoted to column names. Keep `FALSE` to
#'   preserve blank rows and the row positions of the original table.
#'   **Default:** `FALSE`
#' @param empty_as_na Logical scalar. If `TRUE`, empty cells are returned as
#'   `NA` instead of `""`. Column names are not affected. **Default:** `FALSE`
#' @param group_column Logical scalar. If `TRUE`, split labels are returned in a
#'   first column `group` instead of the `"title"` attribute (see the *Split
#'   tables* section). It has no effect on figures (see the *Figures* section).
#'   **Default:** `FALSE`
#'
#' @return A `data.frame` with one row per body row and one column per cell, plus
#'   a first column `group` for split tables when `group_column = TRUE`. All
#'   values are character strings; empty cells are returned as `""`, or as `NA`
#'   when `empty_as_na = TRUE`. Column names are `V1`, `V2`, ... unless
#'   `include_header = TRUE`. The `"title"` and `"footnotes"` attributes hold
#'   the table's title and footnote lines (see the *Title and footnotes*
#'   section).
#'
#' @examples
#' path <- system.file("extdata", "example.rtf", package = "otter")
#' rtf_to_df(path)
#' rtf_to_df(path, include_header = TRUE)
#'
#' ae_path <- system.file("extdata", "example_ae_tables.rtf", package = "otter")
#' ae <- rtf_to_df(ae_path, include_header = TRUE, table_index = 1L)
#' attr(ae, "title")
#' attr(ae, "footnotes")
#'
#' multi_path <- system.file("extdata", "multi_table_example.rtf", package = "otter")
#' rtf_to_df(multi_path, include_header = TRUE, table_index = 2L)
#'
#' @export
rtf_to_df <- function(path,
                      include_header = FALSE,
                      header_row = NULL,
                      encoding = "UTF-8",
                      table_index = NULL,
                      drop_empty_rows = FALSE,
                      empty_as_na = FALSE,
                      group_column = FALSE) {
  if (!is.character(path) || length(path) != 1L) {
    stop("`path` must be a single character string.", call. = FALSE)
  }
  if (!file.exists(path)) {
    stop("File not found: ", path, call. = FALSE)
  }
  if (!grepl("\\.rtf$", path, ignore.case = TRUE)) {
    stop("`path` must end with the .rtf file extension: ", path, call. = FALSE)
  }
  if (!is.logical(include_header) || length(include_header) != 1L || is.na(include_header)) {
    stop("`include_header` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(table_index)) {
    if (!is.numeric(table_index) || length(table_index) != 1L || is.na(table_index) ||
      table_index != round(table_index)) {
      stop("`table_index` must be NULL or a single whole number.", call. = FALSE)
    }
  }
  if (!is.null(header_row)) {
    if (!is.numeric(header_row) || length(header_row) != 1L || is.na(header_row) ||
      header_row != round(header_row) || header_row < 1) {
      stop("`header_row` must be NULL or a single whole number >= 1.", call. = FALSE)
    }
  }
  if (!is.logical(drop_empty_rows) || length(drop_empty_rows) != 1L || is.na(drop_empty_rows)) {
    stop("`drop_empty_rows` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(empty_as_na) || length(empty_as_na) != 1L || is.na(empty_as_na)) {
    stop("`empty_as_na` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(group_column) || length(group_column) != 1L || is.na(group_column)) {
    stop("`group_column` must be TRUE or FALSE.", call. = FALSE)
  }

  # readLines() silently ignores any other encoding name.
  supported <- c("UTF-8", "latin1")
  encoding_index <- if (is.character(encoding) && length(encoding) == 1L) {
    match(tolower(encoding), tolower(supported))
  } else {
    NA_integer_
  }
  if (is.na(encoding_index)) {
    stop(
      "`encoding` must be \"UTF-8\" or \"latin1\". For Windows-1252 files, use \"latin1\".",
      call. = FALSE
    )
  }
  encoding <- supported[encoding_index]

  lines <- readLines(path, encoding = encoding, warn = FALSE)
  if (encoding == "UTF-8") {
    invalid <- which(!validUTF8(lines))
    if (length(invalid) > 0L) {
      stop(
        "File '", path, "' contains invalid UTF-8 bytes (first on line ", invalid[1L],
        "). Try `encoding = \"latin1\"`.",
        call. = FALSE
      )
    }
  }
  rtf_text <- paste(lines, collapse = "\n")

  # r2rtf writes {line} as a literal group for line breaks inside column header
  # text. Convert to the standard \line control word before tokenizing.
  rtf_text <- gsub("{line}", "\\line ", rtf_text, fixed = TRUE)

  hex_encoding <- detect_ansicpg(rtf_text)
  tokens <- rtf_tokenize(rtf_text)
  extracted <- rtf_extract_tables(tokens, hex_encoding = hex_encoding, split_labels = group_column)

  if (!is.null(table_index)) {
    ti <- as.integer(table_index)
    n_tables <- length(extracted$all_tables)
    if (ti < 1L || ti > n_tables) {
      stop("`table_index` ", ti, " is out of range: file contains ",
        n_tables, " table(s).",
        call. = FALSE
      )
    }
    selected <- extracted$all_tables[[ti]]
  } else {
    selected <- extracted
    if (length(extracted$dropped_widths) > 0L) {
      warning(
        "The file holds tables with different column counts. Only the tables with ",
        extracted$kept_width, " column(s) are returned; tables with ",
        paste(extracted$dropped_widths, collapse = ", "),
        " column(s) are left out. Use `table_index` to select one table.",
        call. = FALSE
      )
    }
  }
  header_rows <- selected$header_rows
  body_rows <- selected$body_rows
  title <- selected$title
  footnotes <- selected$footnotes

  # Remove body rows whose content exactly matches a detected header row.
  # This handles repeated page column-headers that were not classified via
  # alignment markers (\clvertalb / \trhdr).
  if (length(header_rows) > 0L && length(body_rows) > 0L) {
    row_key <- function(r) paste(as.character(unlist(r)), collapse = "\x01")
    hdr_keys <- vapply(header_rows, row_key, character(1L))
    body_keys <- vapply(body_rows, row_key, character(1L))
    body_rows <- body_rows[!body_keys %in% hdr_keys]
  }

  # Drop body rows in which every cell is empty (e.g. blank spacer rows).
  if (drop_empty_rows && length(body_rows) > 0L) {
    is_empty_row <- vapply(
      body_rows,
      function(r) all(!nzchar(gsub("[[:space:]\u00A0]", "", as.character(unlist(r))))),
      logical(1L)
    )
    body_rows <- body_rows[!is_empty_row]
  }

  # When include_header = TRUE but no header rows were auto-detected, promote
  # the first body row to column names (like read.csv(header = TRUE)).
  promoted_header <- NULL
  if (include_header && length(header_rows) == 0L && length(body_rows) > 0L) {
    promoted_header <- body_rows[[1L]]
    body_rows <- body_rows[-1L]
  }

  if (length(body_rows) == 0L) {
    warning("No table body rows found in '", path, "'.", call. = FALSE)
    df <- add_title_footnotes(data.frame(), title, footnotes)
    # With no rows (a figure), split labels have no column to go to.
    if (length(selected$labels) > 0L) attr(df, "group") <- selected$labels
    return(df)
  }

  n_cols <- max(vapply(body_rows, length, integer(1L)))

  rows_padded <- lapply(body_rows, function(r) {
    r <- as.character(unlist(r))
    length(r) <- n_cols
    r[is.na(r)] <- "" # cells missing from a shorter row are empty
    r
  })
  df <- as.data.frame(
    do.call(rbind, rows_padded),
    stringsAsFactors = FALSE
  )

  if (empty_as_na) {
    df[] <- lapply(df, function(x) {
      x[x == ""] <- NA_character_
      x
    })
  }

  default_names <- paste0("V", seq_len(n_cols))
  col_names <- default_names

  if (include_header) {
    hdr_source <- if (!is.null(promoted_header)) {
      promoted_header
    } else if (length(header_rows) > 0L) {
      if (!is.null(header_row) && header_row > length(header_rows)) {
        stop("`header_row` ", header_row, " is out of range: ",
          length(header_rows), " header row(s) detected.",
          call. = FALSE
        )
      }
      use_row <- if (is.null(header_row)) length(header_rows) else as.integer(header_row)
      header_rows[[use_row]]
    } else {
      NULL
    }
    if (!is.null(header_row) && (!is.null(promoted_header) || length(header_rows) == 0L)) {
      warning("`header_row` is ignored: no header rows were detected.", call. = FALSE)
    }

    if (!is.null(hdr_source)) {
      hdr_vals <- as.character(unlist(hdr_source))
      if (length(hdr_vals) < n_cols) {
        hdr_vals <- place_on_grid(hdr_vals, attr(hdr_source, "cellx"), attr(body_rows[[1L]], "cellx"), n_cols)
      }
      length(hdr_vals) <- n_cols
      blank <- is.na(hdr_vals) | !nzchar(trimws(hdr_vals))
      hdr_vals[blank] <- default_names[blank]
      hdr_vals <- gsub("\n", " ", hdr_vals, fixed = TRUE)
      col_names <- make.unique(hdr_vals, sep = "_")
    }
  }

  names(df) <- col_names

  # Split labels (see move_split_labels()) become the first column.
  labels <- vapply(body_rows, function(r) {
    label <- attr(r, "label")
    if (is.null(label)) "" else label
  }, character(1L))
  if (any(nzchar(labels))) {
    if (empty_as_na) labels[!nzchar(labels)] <- NA_character_
    df <- cbind(group = labels, df, stringsAsFactors = FALSE)
    names(df) <- make.unique(names(df), sep = "_")
  }

  add_title_footnotes(df, title, footnotes)
}

# A header row with fewer cells than the body (a label spanning several
# columns, written with a wider \cellx) is placed on the body grid: each label
# goes to the first body column it covers.
place_on_grid <- function(vals, hdr_cellx, body_cellx, n_cols) {
  if (length(hdr_cellx) != length(vals) || length(body_cellx) != n_cols) {
    return(vals)
  }
  out <- rep(NA_character_, n_cols)
  left <- c(-Inf, hdr_cellx[-length(hdr_cellx)])
  for (j in seq_along(vals)) {
    k <- which(body_cellx > left[[j]] + 2)[1L]
    if (!is.na(k) && is.na(out[[k]])) out[[k]] <- vals[[j]]
  }
  out
}

add_title_footnotes <- function(df, title, footnotes) {
  attr(df, "title") <- as.character(title)
  attr(df, "footnotes") <- as.character(footnotes)
  df
}
