test_that("explicit \\trhdr header is detected and include_header works", {
  path <- test_path("fixtures", "trhdr_table.rtf")

  df_no_header <- rtf_to_df(path)
  expect_equal(names(df_no_header), c("V1", "V2"))
  expect_equal(df_no_header$V1, c("Alice", "Bob"))
  expect_equal(df_no_header$V2, c("10", "20"))

  df_header <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df_header), c("Name", "Value"))
  expect_equal(df_header$Name, c("Alice", "Bob"))
})

test_that("r2rtf-style vertical-alignment header hints are detected", {
  path <- test_path("fixtures", "r2rtf_style_table.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df), c("Treatment", "N"))
  expect_equal(df$Treatment, c("Placebo", "Drug"))
  expect_equal(df$N, c("50", "48"))
})

test_that("first body row is promoted to header when none is auto-detected", {
  path <- test_path("fixtures", "no_header_table.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df), c("Col1", "Col2"))
  expect_equal(nrow(df), 1L)
  expect_equal(df$Col1, "X")
})

test_that("multiple tables are merged by default and selectable via table_index", {
  path <- test_path("fixtures", "multi_table.rtf")

  df_merged <- rtf_to_df(path, include_header = TRUE)
  expect_equal(nrow(df_merged), 2L)

  df_t1 <- rtf_to_df(path, include_header = TRUE, table_index = 1L)
  expect_equal(names(df_t1), c("A", "B"))
  expect_equal(df_t1$A, "1")

  df_t2 <- rtf_to_df(path, include_header = TRUE, table_index = 2L)
  expect_equal(names(df_t2), c("C", "D"))
  expect_equal(df_t2$C, "3")
})

test_that("header_row selects among multiple detected header rows", {
  path <- test_path("fixtures", "multi_table.rtf")

  df_first <- rtf_to_df(path, include_header = TRUE, header_row = 1L)
  expect_equal(names(df_first), c("A", "B"))

  df_last <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df_last), c("C", "D"))
})

test_that("encoding argument controls how non-UTF-8 bytes are decoded", {
  path <- test_path("fixtures", "latin1_table.rtf")

  expect_error(rtf_to_df(path), "invalid UTF-8 bytes.*latin1")

  df <- rtf_to_df(path, include_header = TRUE, encoding = "latin1")
  expect_equal(df$Value, "5")
  expect_equal(df$Name, "Caf\u00e9")
})

test_that("encoding accepts only UTF-8 and latin1, in any letter case", {
  path <- test_path("fixtures", "latin1_table.rtf")

  for (enc in list("windows-1252", "Latin-1", "UTF8", "unknown", "", NA_character_, NULL, 1, c("UTF-8", "latin1"))) {
    expect_error(rtf_to_df(path, encoding = enc), "`encoding` must be \"UTF-8\" or \"latin1\"")
  }
  expect_error(rtf_to_df(path, encoding = "utf-8"), "invalid UTF-8 bytes")
  expect_equal(rtf_to_df(path, encoding = "LATIN1"), rtf_to_df(path, encoding = "latin1"))
})

test_that("latin1 reads Windows-1252 characters", {
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  writeBin(
    c(
      charToRaw("{\\rtf1\\ansi\n\\trowd\\cellx1000\\cellx2000\\intbl A"), as.raw(0x96),
      charToRaw("B\\cell 5\\cell\\row\n}")
    ),
    f
  )

  expect_error(rtf_to_df(f), "first on line 2")
  expect_equal(rtf_to_df(f, encoding = "latin1")[[1]], "A\u2013B")
})

test_that("a file with no table rows warns and returns an empty data frame", {
  path <- test_path("fixtures", "no_table.rtf")

  expect_warning(df <- rtf_to_df(path), "No table body rows found")
  expect_equal(nrow(df), 0L)
  expect_equal(ncol(df), 0L)
  expect_identical(attr(df, "title"), character(0))
  expect_identical(attr(df, "footnotes"), character(0))
})

test_that("invalid arguments are rejected", {
  expect_error(rtf_to_df(123), "`path` must be a single character string")
  expect_error(rtf_to_df("does-not-exist.rtf"), "File not found")

  path <- test_path("fixtures", "trhdr_table.rtf")
  expect_error(rtf_to_df(path, include_header = "yes"), "`include_header` must be TRUE or FALSE")
  expect_error(
    rtf_to_df(test_path("fixtures", "multi_table.rtf"), table_index = 5L),
    "out of range"
  )
})

test_that("title and footnotes are empty character vectors when absent", {
  df <- rtf_to_df(test_path("fixtures", "trhdr_table.rtf"))
  expect_s3_class(df, "data.frame")
  expect_identical(attr(df, "title"), character(0))
  expect_identical(attr(df, "footnotes"), character(0))
})

test_that("r2rtf title, footnotes and source are returned for a paginated table", {
  path <- test_path("fixtures", "r2rtf_paginated_title_footnote.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df), c("Treatment", "N"))
  expect_equal(nrow(df), 6L)
  expect_equal(
    attr(df, "title"),
    c("Table 14.1 Subjects by Treatment", "Safety Population")
  )
  expect_equal(
    attr(df, "footnotes"),
    c("N = number of subjects.", "Dummy data.", "Source: dummy")
  )

  # The title repeated on every page must not split the table in two.
  df_t1 <- rtf_to_df(path, include_header = TRUE, table_index = 1L)
  expect_equal(df_t1, df)
  expect_error(rtf_to_df(path, table_index = 2L), "out of range")
})

test_that("page header and footer text become title and footnotes", {
  path <- test_path("fixtures", "sas_header_footer.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(df$Parameter, c("Systolic BP", "Diastolic BP", "HR"))
  # Page-number lines are dropped.
  expect_equal(attr(df, "title"), c("Table 2.1 Vital Signs", "Safety Population"))
  expect_equal(attr(df, "footnotes"), c("BP = blood pressure.", "HR = heart rate."))
})

test_that("page header lines above a numbered title are left out of the title", {
  path <- test_path("fixtures", "page_header_running_lines.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_identical(attr(df, "title"), "Table 14.1.1 Vital Signs")
  expect_identical(attr(rtf_to_df(path, table_index = 1L), "title"), "Table 14.1.1 Vital Signs")
  expect_equal(df$Parameter, "Systolic BP")
  expect_equal(attr(df, "footnotes"), "BP = blood pressure.")
})

test_that("drop_running_header() keeps subtitles, body lines and unnumbered titles", {
  expect_equal(
    drop_running_header(c("Sponsor", "LISTING A.1 Labs", "Safety Population")),
    c("LISTING A.1 Labs", "Safety Population")
  )
  # Title in a paragraph below a page header that has only running lines.
  expect_equal(drop_running_header(c("Sponsor", "Protocol"), c("Intro", "Table 1 Demog")), c("Intro", "Table 1 Demog"))
  # No numbered title: nothing is dropped.
  expect_equal(drop_running_header(c("Sponsor", "Vital Signs")), c("Sponsor", "Vital Signs"))
  expect_equal(
    drop_running_header(c("Sponsor", "Table of results"), "Vital Signs"),
    c("Sponsor", "Table of results", "Vital Signs")
  )
  expect_length(drop_running_header(NULL), 0L)
})

test_that("starred destinations inside cells are skipped", {
  df <- rtf_to_df(test_path("fixtures", "sas_header_footer.rtf"))
  expect_false(any(grepl("IDX", unlist(df), fixed = TRUE)))
})

test_that("titles and footnotes repeated on each page are deduplicated", {
  path <- test_path("fixtures", "bodytitle_paginated.rtf")

  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(df$Test, c("ALT", "AST"))
  expect_equal(attr(df, "title"), "Listing 3 Lab Results")
  expect_equal(attr(df, "footnotes"), "Values in U/L.")
})

test_that("each table in a multi-table file has its own title and footnotes", {
  path <- system.file("extdata", "example_ae_tables.rtf", package = "otter")

  df1 <- rtf_to_df(path, include_header = TRUE, table_index = 1L)
  expect_equal(nrow(df1), 5L)
  expect_equal(
    attr(df1, "title"),
    c("Table 1: Adverse Events by Treatment Group (dummy data)", "Safety population")
  )
  expect_equal(attr(df1, "footnotes"), "Dummy data for testing. Values are n (%).")

  df2 <- rtf_to_df(path, include_header = TRUE, table_index = 2L)
  expect_equal(nrow(df2), 3L)
  expect_equal(attr(df2, "title"), "Table 2: Demographics by Treatment Group (dummy data)")
  expect_equal(attr(df2, "footnotes"), "Dummy data for testing.")

  multi <- rtf_to_df(test_path("fixtures", "multi_table.rtf"), table_index = 2L)
  expect_equal(attr(multi, "title"), "Some text between tables")
})

test_that("fully empty rows are kept by default and dropped on request", {
  path <- test_path("fixtures", "empty_rows_table.rtf")

  df_default <- rtf_to_df(path, include_header = TRUE)
  expect_equal(nrow(df_default), 6L)
  expect_equal(
    df_default,
    rtf_to_df(path, include_header = TRUE, drop_empty_rows = FALSE)
  )

  df <- rtf_to_df(path, include_header = TRUE, drop_empty_rows = TRUE)
  expect_equal(nrow(df), 4L)
  expect_equal(
    df$Group,
    c("Cardiac disorders", "Tachycardia", "Gastric disorders", "Nausea")
  )
  # Rows with at least one non-empty cell stay, even with empty cells.
  expect_equal(df$Value[1L], "")

  expect_true(all(unlist(df_default[1L, ]) == ""))
})

test_that("a blank first row is not promoted to column names", {
  path <- test_path("fixtures", "empty_rows_no_header.rtf")

  df <- rtf_to_df(path, include_header = TRUE, drop_empty_rows = TRUE)
  expect_equal(names(df), c("Name", "Value"))
  expect_equal(df$Name, "A")
})

test_that("drop_empty_rows is validated", {
  path <- test_path("fixtures", "trhdr_table.rtf")
  expect_error(rtf_to_df(path, drop_empty_rows = NA), "`drop_empty_rows` must be TRUE or FALSE")
  expect_error(rtf_to_df(path, drop_empty_rows = "yes"), "`drop_empty_rows` must be TRUE or FALSE")
})

test_that("paragraphs between rows do not split a SAS-style table", {
  path <- test_path("fixtures", "sas_split_header.rtf")

  # Blank paragraphs (\par, non-breaking-space spacers) between the header
  # rows and body rows must not turn each piece into its own table.
  df <- rtf_to_df(path, include_header = TRUE)
  expect_equal(names(df), c("Parameter", "Mean"))
  expect_equal(df$Parameter, c("Systolic BP", "Diastolic BP"))

  df_first_hdr <- rtf_to_df(path, include_header = TRUE, header_row = 1L)
  expect_equal(names(df_first_hdr)[2L], "Treatment")

  df_t1 <- rtf_to_df(path, include_header = TRUE, table_index = 1L)
  expect_equal(df_t1, df)
  expect_error(rtf_to_df(path, table_index = 2L), "out of range")
  expect_equal(attr(df, "title"), "Table 3 Vital signs")
})

# Helper: write an RTF string to a temp file.
rtf_tmp <- function(body) {
  f <- tempfile(fileext = ".rtf")
  writeLines(paste0("{\\rtf1\\ansi\\ansicpg1252{\\fonttbl{\\f0 Arial;}}", body, "}"), f)
  f
}
rtf_row <- function(...) {
  cells <- c(...)
  paste0(
    "\\trowd", paste0("\\cellx", seq_along(cells) * 1000, collapse = ""),
    "\\pard\\intbl ", paste0(cells, "\\cell ", collapse = ""), "\\row"
  )
}

test_that("Word-style rows (row definition repeated before \\row) are read", {
  f <- rtf_tmp(paste0(
    "\\trowd\\cellx1000\\cellx2000\\pard\\intbl A\\cell B\\cell\\pard\\intbl{\\trowd\\cellx1000\\cellx2000\\row}",
    "\\trowd\\cellx1000\\cellx2000\\pard\\intbl C\\cell D\\cell\\pard\\intbl{\\trowd\\cellx1000\\cellx2000\\row}"
  ))
  expect_equal(rtf_to_df(f)$V1, c("A", "C"))

  # Cell text directly after \cellx, with no \pard.
  f2 <- rtf_tmp(paste0(
    "\\trowd\\cellx1000\\cellx2000 A\\cell B\\cell\\row ",
    "\\trowd\\cellx1000\\cellx2000 C\\cell D\\cell\\row"
  ))
  expect_equal(rtf_to_df(f2)$V2, c("B", "D"))
})

test_that("\\uN fallback characters are not decoded twice", {
  f <- rtf_tmp(rtf_row("Caf\\u233\\'e9", "\\u8804\\'3f 5"))
  df <- rtf_to_df(f)
  expect_equal(df$V1, "Café")
  expect_equal(df$V2, "≤ 5")
})

test_that("rows with fewer cells inside a table stay as body rows", {
  f <- rtf_tmp(paste0(
    "\\trowd\\trhdr\\cellx1000\\cellx2000\\pard\\intbl Term\\cell N\\cell\\row",
    rtf_row("Cardiac"), rtf_row("Tachycardia", "3"),
    rtf_row("Gastro"), rtf_row("Nausea", "2")
  ))
  df <- rtf_to_df(f, include_header = TRUE)
  expect_equal(df$Term, c("Cardiac", "Tachycardia", "Gastro", "Nausea"))
  expect_equal(df$N, c("", "3", "", "2"))
})

test_that("SAS sections with different page headers are separate tables", {
  f <- rtf_tmp(paste0(
    "{\\header\\pard Table 1 Demog\\par}", rtf_row("a", "1"),
    "\\sect{\\header\\pard Table 2 AE\\par}", rtf_row("x", "y", "z")
  ))
  t1 <- rtf_to_df(f, table_index = 1L)
  expect_equal(t1$V1, "a")
  expect_equal(attr(t1, "title"), "Table 1 Demog")
  t2 <- rtf_to_df(f, table_index = 2L)
  expect_equal(t2$V3, "z")
  expect_equal(attr(t2, "title"), "Table 2 AE")
})

test_that("a warning names tables left out because of a different column count", {
  f <- rtf_tmp(paste0(
    "\\pard Table A\\par", rtf_row("a", "1"), rtf_row("b", "2"),
    "\\pard Table B\\par", rtf_row("x", "y", "z")
  ))
  expect_warning(df <- rtf_to_df(f), "different column counts")
  expect_equal(nrow(df), 2L)
  expect_no_warning(rtf_to_df(f, table_index = 2L))
})

test_that("empty and blank header cells fall back to default names", {
  f <- rtf_tmp(paste0(
    "\\trowd\\trhdr\\cellx1000\\cellx2000\\cellx3000\\pard\\intbl \\cell A\\cell \\cell\\row",
    rtf_row("x", "1", "2")
  ))
  expect_equal(names(rtf_to_df(f, include_header = TRUE)), c("V1", "A", "V3"))
})

test_that("table_index, header_row and include_header are validated", {
  f <- test_path("fixtures", "trhdr_table.rtf")
  for (bad in list(NA, "x", c(1L, 2L), 1.7)) {
    expect_error(rtf_to_df(f, table_index = bad), "`table_index` must be")
  }
  expect_error(rtf_to_df(f, include_header = NA), "`include_header` must be")
  expect_error(rtf_to_df(f, include_header = TRUE, header_row = NA), "`header_row` must be")
  expect_error(rtf_to_df(f, include_header = TRUE, header_row = 99L), "out of range")
})

test_that("non-breaking-space cells count as empty", {
  f <- rtf_tmp(paste0(rtf_row("a", "1"), rtf_row("\\~", "\\~"), rtf_row("b", "2")))
  expect_equal(nrow(rtf_to_df(f)), 3L)
  expect_equal(rtf_to_df(f, drop_empty_rows = TRUE)$V1, c("a", "b"))
  expect_true(all(unlist(rtf_to_df(f)[2L, ]) == ""))
})

test_that("multi-byte code pages are decoded as whole characters", {
  f <- tempfile(fileext = ".rtf")
  writeLines(paste0(
    "{\\rtf1\\ansi\\ansicpg932{\\fonttbl{\\f0\\fcharset128 MS Mincho;}}",
    rtf_row("\\'93\\'fa\\'96\\'7b", "x"), "}"
  ), f)
  expect_equal(rtf_to_df(f)$V1, "日本")
})

test_that("field instructions, hidden text and nested tables do not leak", {
  f <- rtf_tmp(paste0(
    "{\\header\\pard Title {\\field{\\fldinst PAGE}{\\fldrslt 1}}\\par}",
    rtf_row("a{\\v HIDDEN}b", "1")
  ))
  df <- rtf_to_df(f)
  expect_equal(df$V1, "ab")
  expect_false(any(grepl("PAGE", attr(df, "title"))))

  nested <- rtf_tmp(paste0(
    "\\trowd\\cellx1000\\cellx2000\\pard\\intbl A\\cell",
    "\\pard\\intbl\\itap2 n1\\nestcell n2\\nestcell{\\*\\nesttableprops\\trowd\\cellx500\\nestrow}",
    "\\pard\\intbl\\itap1 B\\cell\\row"
  ))
  expect_equal(rtf_to_df(nested)$V2, "n1 n2 B")
})

test_that("a lone number in body text is kept, but not in page headers", {
  f <- rtf_tmp(paste0(
    "{\\header\\pard Table 1\\par\\pard 3\\par}",
    "\\pard 2024\\par", rtf_row("a", "1"), "\\pard 1\\par\\pard Page 1 of 3\\par"
  ))
  df <- rtf_to_df(f)
  expect_equal(attr(df, "title"), c("Table 1", "2024"))
  expect_equal(attr(df, "footnotes"), "1")
})

test_that("surrogate pairs decode to one character", {
  f <- rtf_tmp(rtf_row("x\\u-10179?\\u-8704?y", "\\u-10179?"))
  df <- rtf_to_df(f)
  expect_equal(df$V1, "x\U0001F600y")
  # A lone high surrogate gives no text, not "NA".
  expect_equal(df$V2, "")
})

test_that("text after a hex escape keeps its order", {
  f <- rtf_tmp(rtf_row("\\'e9t\\'e9", "Caf\\'e9 au lait"))
  df <- rtf_to_df(f)
  expect_equal(df$V1, "été")
  expect_equal(df$V2, "Café au lait")
})

test_that("unknown code pages fall back to CP1252, and \\mac, \\pc, \\pca are used", {
  mk <- function(head, cell) {
    f <- tempfile(fileext = ".rtf")
    writeLines(paste0("{\\rtf1", head, rtf_row(cell), "}"), f)
    rtf_to_df(f)$V1
  }
  expect_equal(mk("\\ansi\\ansicpg99999", "\\'e9"), "é")
  expect_equal(mk("\\ansi\\ansicpg65001", "\\'c3\\'a9"), "é")
  expect_equal(mk("\\mac", "\\'8e"), "é")
  expect_equal(mk("\\pc", "\\'82"), "é")
  expect_equal(mk("\\pca", "\\'82"), "é")
})

test_that("a lone one-cell row at a page edge is a body row, repeated ones are footnotes", {
  hdr <- "\\trowd\\trhdr\\cellx1000\\cellx2000\\pard\\intbl T\\cell N\\cell\\row"
  f <- rtf_tmp(paste0(hdr, rtf_row("Group A"), "\\page", hdr, rtf_row("x", "1")))
  df <- rtf_to_df(f, include_header = TRUE)
  expect_equal(df$T, c("Group A", "x"))

  f2 <- rtf_tmp(paste0(
    hdr, rtf_row("a", "1"), rtf_row("Note: n"), "\\page",
    hdr, rtf_row("b", "2"), rtf_row("Note: n")
  ))
  df2 <- rtf_to_df(f2, include_header = TRUE)
  expect_equal(df2$T, c("a", "b"))
  expect_equal(attr(df2, "footnotes"), "Note: n")
})

test_that("hidden text ends with its cell", {
  f <- rtf_tmp("\\trowd\\cellx1000\\cellx2000\\pard\\intbl a\\v hid\\cell b\\cell\\row")
  expect_equal(unlist(rtf_to_df(f)[1L, ], use.names = FALSE), c("a", "b"))
})

test_that("header_row warns when no header rows exist, and truncated rows warn", {
  f <- test_path("fixtures", "no_header_table.rtf")
  expect_warning(rtf_to_df(f, include_header = TRUE, header_row = 1L), "header_row")
  f2 <- rtf_tmp(paste0(rtf_row("a", "1"), "\\trowd\\cellx1000\\pard\\intbl b\\cell"))
  expect_warning(df <- rtf_to_df(f2), "incomplete row")
  expect_equal(df$V1, "a")
})

test_that("header cells that span several columns are placed on the body grid", {
  f <- tempfile(fileext = ".rtf")
  writeLines(paste0(
    "{\\rtf1\\ansi",
    "\\trowd\\trhdr\\cellx2000\\cellx4000\\pard\\intbl Placebo\\cell Drug\\cell\\row",
    "\\trowd\\trhdr\\cellx1000\\cellx2000\\cellx3000\\cellx4000\\pard\\intbl a\\cell b\\cell c\\cell d\\cell\\row",
    "\\trowd\\cellx1000\\cellx2000\\cellx3000\\cellx4000\\pard\\intbl 1\\cell 2\\cell 3\\cell 4\\cell\\row}"
  ), f)
  expect_equal(
    names(rtf_to_df(f, include_header = TRUE, header_row = 1L)),
    c("Placebo", "V2", "Drug", "V4")
  )
  expect_equal(names(rtf_to_df(f, include_header = TRUE)), c("a", "b", "c", "d"))
})

test_that("empty cells stay empty by default and become NA with empty_as_na", {
  # The second row is a group label with one cell: its missing cell is empty too.
  f <- rtf_tmp(paste0(rtf_row("a", ""), rtf_row("Group"), rtf_row("", "2")))

  df <- rtf_to_df(f)
  expect_identical(df$V1, c("a", "Group", ""))
  expect_identical(df$V2, c("", "", "2"))

  df_na <- rtf_to_df(f, empty_as_na = TRUE)
  expect_identical(df_na$V1, c("a", "Group", NA))
  expect_identical(df_na$V2, c(NA, NA, "2"))

  expect_error(rtf_to_df(f, empty_as_na = NA), "`empty_as_na` must be TRUE or FALSE")
})

test_that("split labels move from the title to a group column", {
  hdr <- "\\trowd\\trhdr\\cellx1000\\cellx2000\\pard\\intbl Term\\cell N\\cell\\row"
  head_of <- function(label) {
    paste0("{\\header\\pard Table 1 AE\\par Safety Population\\par ", label, "\\par}")
  }
  f <- rtf_tmp(paste0(
    head_of("Cardiac"), hdr, rtf_row("Tachycardia", "3"),
    "\\sect", head_of("Gastro"), hdr, rtf_row("Nausea", "2"), rtf_row("Vomiting", "1")
  ))

  df <- rtf_to_df(f, include_header = TRUE, group_column = TRUE)
  expect_equal(names(df), c("group", "Term", "N"))
  expect_equal(df$group, c("Cardiac", "Gastro", "Gastro"))
  expect_equal(attr(df, "title"), c("Table 1 AE", "Safety Population"))

  t2 <- rtf_to_df(f, table_index = 2L, group_column = TRUE)
  expect_equal(names(t2), c("group", "V1", "V2"))
  expect_equal(t2$group, c("Gastro", "Gastro"))
  expect_equal(attr(t2, "title"), c("Table 1 AE", "Safety Population"))
})

test_that("tables with different numbered titles get no group column", {
  path <- system.file("extdata", "example_ae_tables.rtf", package = "otter")
  expect_false("group" %in% names(rtf_to_df(path, table_index = 1L, group_column = TRUE)))
})

test_that("title lines that end differently keep their shared start in the title", {
  hdr <- "\\trowd\\trhdr\\cellx1000\\cellx2000\\pard\\intbl Term\\cell N\\cell\\row"
  two_parts <- function(first, second) {
    head_of <- function(x) paste0("{\\header", paste0("\\pard ", x, "\\par", collapse = ""), "}")
    rtf_tmp(paste0(head_of(first), hdr, rtf_row("x", "1"), "\\sect", head_of(second), hdr, rtf_row("y", "2")))
  }

  df <- rtf_to_df(two_parts(c("Table 1 AE", "Organ Class: Cardiac disorders"), c("Table 1 AE", "Organ Class: Eye")), group_column = TRUE)
  expect_equal(df$group, c("Cardiac disorders", "Eye"))
  expect_equal(attr(df, "title"), c("Table 1 AE", "Organ Class"))

  df <- rtf_to_df(two_parts("Table 14.3.1 Adverse Events - Cardiac", "Table 14.3.1 Adverse Events - Eye"), group_column = TRUE)
  expect_equal(df$group, c("Cardiac", "Eye"))
  expect_equal(attr(df, "title"), "Table 14.3.1 Adverse Events")

  # Same number, but nothing to cut: the titles are left as they are.
  df <- rtf_to_df(two_parts("Table 1 Demography", "Table 1 Exposure"), group_column = TRUE)
  expect_false("group" %in% names(df))
})

test_that("left-aligned lines below a centred numbered title move to the group column", {
  line <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  body <- rtf_row("x", "1")
  centred <- paste0(line("Table 1 AE", "qc"), line("Safety Population", "qc"))

  f <- rtf_tmp(paste0(centred, line("Organ Class: Eye", "ql"), body))
  df <- rtf_to_df(f, group_column = TRUE)
  expect_equal(df$group, "Organ Class: Eye")
  expect_equal(attr(df, "title"), c("Table 1 AE", "Safety Population"))

  # The same in a page header.
  f <- rtf_tmp(paste0("{\\header ", centred, line("Eye", "ql"), "}", body))
  expect_equal(rtf_to_df(f, group_column = TRUE)$group, "Eye")

  # A left-aligned title leaves left-aligned lines where they are.
  f <- rtf_tmp(paste0(line("Table 1 AE", "ql"), line("Eye", "ql"), body))
  df <- rtf_to_df(f, group_column = TRUE)
  expect_false("group" %in% names(df))
  expect_equal(attr(df, "title"), c("Table 1 AE", "Eye"))
})

test_that("alignment also separates a title without a number", {
  line <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  header <- paste0(line("Sponsor", "ql"), line("Draft", "qr"), line("Adverse Events", "qc"), line("Eye", "ql"))
  df <- rtf_to_df(rtf_tmp(paste0("{\\header ", header, "}", rtf_row("x", "1"))), group_column = TRUE)
  expect_equal(attr(df, "title"), "Adverse Events")
  expect_equal(df$group, "Eye")
})

test_that("without a title number, the lines that all tables share are the title", {
  part <- function(label) paste0("\\pard\\qc Adverse Events\\par\\pard\\qc ", label, "\\par ", rtf_row("x", "1"))
  df <- rtf_to_df(rtf_tmp(paste0(part("Cardiac"), part("Eye"))), group_column = TRUE)
  expect_equal(df$group, c("Cardiac", "Eye"))
  expect_equal(attr(df, "title"), "Adverse Events")
})

test_that("a figure has a title and footnotes without a table body", {
  text <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  cell <- function(x, q) paste0("\\trowd\\cellx9000\\pard\\intbl\\", q, "{", x, "\\cell}{\\row}")
  picture <- "{\\pard\\qc{\\*\\shppict{\\pict\\pngblip 89504e47}}\\par}"
  for (line in list(text, cell)) {
    f <- rtf_tmp(paste0(line("Figure 1 Change", "qc"), line("Eye", "ql"), picture, line("Note", "ql")))
    expect_warning(df <- rtf_to_df(f, group_column = TRUE), "No table body rows")
    expect_equal(attr(df, "title"), "Figure 1 Change")
    expect_equal(attr(df, "footnotes"), "Note")
    expect_equal(attr(df, "group"), "Eye")
  }
})

test_that("a footnote stays a footnote when one-cell rows outnumber data rows", {
  header <- sub("\\trowd", "\\trowd\\trhdr", rtf_row("Treatment", "N"), fixed = TRUE)
  one <- function(x) paste0("\\trowd\\cellx2000\\pard\\intbl ", x, "\\cell \\row")
  f <- rtf_tmp(paste0(
    header, one("Male"), rtf_row("Placebo", "5"), one("Female"), rtf_row("Drug", "6"), one("Note")
  ))
  df <- rtf_to_df(f, include_header = TRUE)
  expect_equal(df$Treatment, c("Male", "Placebo", "Female", "Drug"))
  expect_equal(df$N, c("", "5", "", "6"))
  expect_equal(attr(df, "footnotes"), "Note")
})

test_that("a one-column table keeps its width when one row has two cells", {
  header <- sub("\\trowd", "\\trowd\\trhdr", rtf_row("Term"), fixed = TRUE)
  f <- rtf_tmp(paste0(header, rtf_row("a"), rtf_row("b"), rtf_row("Program", "Date")))
  df <- rtf_to_df(f, include_header = TRUE)
  expect_equal(names(df), "Term")
  expect_equal(df$Term, c("a", "b"))
})

test_that("by default, split labels stay in the title and there is no group column", {
  line <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  part <- function(label) paste0(line("Table 1 AE", "qc"), line(label, "ql"), rtf_row("x", "1"))
  f <- rtf_tmp(paste0(part("Cardiac"), part("Eye")))

  df <- rtf_to_df(f)
  expect_equal(names(df), c("V1", "V2"))
  expect_equal(attr(df, "title"), c("Table 1 AE", "Cardiac", "Eye"))
  expect_equal(attr(rtf_to_df(f, table_index = 2L), "title"), c("Table 1 AE", "Eye"))

  expect_error(rtf_to_df(f, group_column = NA), "`group_column` must be TRUE or FALSE")
})

test_that("by default, a figure keeps split labels in the title", {
  line <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  picture <- "{\\pard\\qc{\\*\\shppict{\\pict\\pngblip 89504e47}}\\par}"
  f <- rtf_tmp(paste0(line("Figure 1 Change", "qc"), line("Eye", "ql"), picture))
  expect_warning(df <- rtf_to_df(f), "No table body rows")
  expect_equal(attr(df, "title"), c("Figure 1 Change", "Eye"))
  expect_null(attr(df, "group"))
})

test_that("split labels of figures are found by comparing the pages, as for tables", {
  line <- function(x, q) paste0("{\\pard\\", q, " ", x, "\\par}")
  picture <- "{\\pard\\qc{\\*\\shppict{\\pict\\pngblip 89504e47}}\\par}"
  labels <- c("Cardiac", "Eye", "Skin")
  read <- function(body, ...) suppressWarnings(rtf_to_df(rtf_tmp(body), ...))

  # Title and label have the same alignment, so only the comparison finds them.
  for (q in c("ql", "qc")) {
    text <- paste0(line("Figure 1 Change", q), line(paste("Adverse event:", labels), q))
    note <- paste0(picture, line("Note", "ql"))
    in_body <- paste0(text, note, collapse = "\\page ")
    in_header <- paste0("{\\header ", text, "}", note, collapse = "\\sect ")
    for (body in c(in_body, in_header)) {
      df <- read(body, group_column = TRUE)
      expect_equal(attr(df, "title"), c("Figure 1 Change", "Adverse event"))
      expect_equal(attr(df, "group"), labels)
      expect_equal(attr(df, "footnotes"), "Note")

      df <- read(body)
      expect_equal(attr(df, "title"), c("Figure 1 Change", paste("Adverse event:", labels)))
      expect_null(attr(df, "group"))
    }
  }

  # Figures with different numbers are different outputs.
  other <- paste0(line(c("Figure 1 Change", "Figure 2 Mean"), "ql"), picture, collapse = "\\page ")
  df <- read(other, group_column = TRUE)
  expect_equal(attr(df, "title"), c("Figure 1 Change", "Figure 2 Mean"))
  expect_null(attr(df, "group"))
})

test_that("picture data is not read as text, also when \\pict is not first in its group", {
  line <- function(x) paste0("{\\pard\\qc ", x, "\\par}")
  for (picture in c("{\\pict\\pngblip 89504e47}", "{\\qc\\pict\\pngblip 89504e47}")) {
    figure <- rtf_tmp(paste0(line("Figure 1 Change"), picture, "\\par ", line("Note")))
    expect_warning(df <- rtf_to_df(figure), "No table body rows")
    expect_equal(dim(df), c(0L, 0L))
    expect_equal(attr(df, "title"), "Figure 1 Change")
    expect_equal(attr(df, "footnotes"), "Note")

    # A picture (such as a logo) in a file with a table: the table is returned.
    mixed <- rtf_tmp(paste0(picture, "\\par ", line("Table 1 AE"), rtf_row("x", "1"), line("Note")))
    expect_no_warning(df <- rtf_to_df(mixed))
    expect_equal(df$V2, "1")
    expect_equal(attr(df, "title"), "Table 1 AE")
  }
})

test_that("tokens are the same for non-ASCII text", {
  expect_equal(
    rtf_tokenize("{\\b \u00e9\u2013 x\\\u00e9\\'96\n\\~\U0001F600}"),
    c("{", "\\b ", "\u00e9\u2013 x", "\\\u00e9", "\\'", "96", "\\~", "\U0001F600", "}")
  )
})

test_that("one non-ASCII character does not make a large figure file slow", {
  skip_on_cran()
  data <- paste(rep(strrep("0123456789abcdef", 8L), 20000L), collapse = "\n")
  f <- tempfile(fileext = ".rtf")
  on.exit(unlink(f))
  writeLines(
    paste0("{\\rtf1\\ansi {\\pard Figure 1 A\u2013B\\par}{\\pict\\pngblip ", data, "}{\\pard Note\\par}}"),
    f,
    useBytes = TRUE
  )
  # This took more than 30 seconds before; now it takes less than a second.
  time <- system.time(expect_warning(df <- rtf_to_df(f), "No table body rows"))[["elapsed"]]
  expect_lt(time, 15)
  expect_equal(attr(df, "title"), "Figure 1 A\u2013B")
})

test_that("a path without the .rtf extension is an error", {
  source <- test_path("fixtures", "trhdr_table.rtf")
  for (ext in c(".txt", "", "_rtf", ".rtf.bak")) {
    f <- tempfile(fileext = ext)
    file.copy(source, f)
    expect_error(rtf_to_df(f), "`path` must end with the .rtf file extension")
  }
})

test_that("the .rtf extension check ignores letter case", {
  source <- test_path("fixtures", "trhdr_table.rtf")
  for (ext in c(".rtf", ".RTF", ".Rtf")) {
    f <- tempfile(fileext = ext)
    file.copy(source, f)
    expect_no_warning(rtf_to_df(f))
  }
})
