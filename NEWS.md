# otter 0.1.1.9000

## New features

* `rtf_to_df()`:
  * Returns the table's title and footnotes as the `"title"` and `"footnotes"` attributes, read from the text around the
    table, page headers and footers, and single-cell rows. With `table_index`, you get the selected table's own.
  * Leaves page header lines above a numbered title ("Table 14.1.1"), such as the sponsor or protocol, out of `"title"`.
  * New `group_column` argument puts the labels of a split table, such as the adverse event type, in a first column
    `group`, not in `"title"`. It is `FALSE` by default.
  * Keeps the lines that all parts share as the title, also when the title has no number.
  * Uses alignment too: below a centred title, left-aligned lines are split labels. Above it, they are left out.
  * Returns the title and footnotes of figures, which have no table body. With `group_column = TRUE`, split labels are in the
    `"group"` attribute.
  * New `drop_empty_rows` argument removes rows where every cell is empty, such as blank spacer rows. It is `FALSE` by
    default.
  * New `empty_as_na` argument returns empty cells as `NA`. It is `FALSE` by default, so they stay `""`.

## Bug fixes

* `rtf_to_df()`:
  * Reads RTF files saved by Microsoft Word, which used to give an empty result.
  * Group label rows inside a table (r2rtf `page_by`, SAS group rows) are no longer dropped.
  * A footnote is no longer read as a data row when one-cell rows outnumber the data rows of a table with a header.
  * A table repeated over several pages, or split by blank paragraphs or page breaks, is no longer read as several
    tables.
  * SAS files with a different page header per table are now split into separate tables.
  * Special characters, emoji and multi-byte, Mac and DOS code pages are decoded correctly. An unknown code page no
    longer stops the read.
  * Spanning and empty column headers give correct column names.
  * Hidden text, field codes, nested tables and bookmarks no longer garble cell text.
  * Lone numbers in titles and footnotes, such as "2024", are no longer dropped.
  * Invalid `table_index` and `header_row` values now stop with a clear error.
  * Large files with a non-ASCII character, such as a dash or "é", are no longer very slow to read.
  * Picture data is no longer read as text when `\pict` is not the first word in its group.
  * Throws an error when `path` does not end with the `.rtf` file extension, in any letter case.
  * Throws an error when `encoding` is UTF-8 and the file has invalid UTF-8 bytes.
  * `encoding` accepts only `"UTF-8"` and `"latin1"`, in any letter case. Other values, which had no effect before, are
    now an error. `"latin1"` also reads Windows-1252 characters.
  * Now warns when it leaves out tables with a different column count, when it cannot use `header_row`, and when the
    file ends inside a row.

# otter 0.1.0

* Initial CRAN submission.
* Added `rtf_to_df()`, which parses RTF files and extracts embedded tables into data frames.
