# The columns of fake records that read from other columns.
#
# Two controls tie one column to another. A `list_auto` column offers the
# values entered under its origin, the variable its control details name. A
# `VALUE_OF(key, lookup, value)` formula finds the record's key in the lookup
# column and answers the value column of that row, the lookup table sitting on
# a worksheet of its own. Drawn on its own, each of these columns would hold
# values its origin never holds, and every lookup would answer nothing.
#
# The worksheets are drawn first. This file then fills the linked columns out
# of the drawn tables, in an order that puts every column after the columns it
# reads.

# What starts a formula the linelist works out as a lookup.
FAKE_VALUE_OF_CALL <- "(?is)^\\s*VALUE_OF\\s*\\((.*)\\)\\s*$"

# The control whose values come from another column.
FAKE_LIST_AUTO_CONTROL <- "list_auto"

#' Fill the columns that read from other columns
#'
#' @param tables The drawn worksheets, a frame per worksheet, before the
#'   vertical ones are laid down the page.
#' @param dict The dictionary of the setup.
#' @param settings The generation settings.
#'
#' @return The worksheets, with the linked columns filled.
#' @noRd
fake_links <- function(tables, dict, settings) {
  links <- fake_link_specs(dict, tables)

  if (nrow(links) == 0) {
    return(tables)
  }

  for (index in fake_link_order(links)) {
    link <- links[index, , drop = FALSE]
    table <- tables[[link$sheet]]

    filled <- if (link$kind == FAKE_LIST_AUTO_CONTROL) {
      sample_list_auto(
        link_values(tables, link$origin_sheet, link$origin_column),
        n = nrow(table),
        share = settings$prop_na
      )
    } else {
      look_up_values(
        keys = table[[link$key_column]],
        lookup = link_values(tables, link$origin_sheet, link$origin_column),
        values = link_values(tables, link$origin_sheet, link$value_column)
      )
    }

    if (!is.null(filled)) {
      table[[link$column]] <- filled
      tables[[link$sheet]] <- table
    }
  }

  tables
}

#' The linked columns of a setup, and the columns each one reads
#'
#' A link whose columns are not all among the drawn tables is left out. Its
#' column keeps what the drawing gave it.
#'
#' @param dict The dictionary of the setup.
#' @param tables The drawn worksheets.
#'
#' @return A data frame, one row per linked column: its `sheet` and `column`,
#'   its `kind`, the `origin_sheet` and `origin_column` it reads, and for a
#'   lookup the `key_column` and `value_column`.
#' @noRd
fake_link_specs <- function(dict, tables) {
  dict <- dict[
    is_filled(dict$variable_name) & dict$sheet_name %in% names(tables),
    ,
    drop = FALSE
  ]
  control <- tolower(trimws(dict$control))
  details <- trimws(dict$control_details)
  type <- tolower(trimws(dict$variable_type))
  vertical <- dict$sheet_type %in% FAKE_VERTICAL_TYPE

  specs <- lapply(seq_len(nrow(dict)), function(index) {
    sheet <- dict$sheet_name[[index]]
    column <- link_column(tables, sheet, dict$variable_name[[index]])

    if (is.na(column)) {
      return(NULL)
    }

    if (identical(control[[index]], FAKE_LIST_AUTO_CONTROL)) {
      origin <- details[[index]]
      origin_sheet <- variable_sheet(dict, origin)
      origin_column <- link_column(tables, origin_sheet, origin)

      # The linelist collects a list only from a horizontal worksheet and
      # offers it only on one. A date variable keeps its drawn dates: the
      # linelist puts its date bounds on the cell in place of the list.
      kept <- !is.na(origin_column) &&
        !vertical[[index]] &&
        !identical(sheet_type(dict, origin_sheet), FAKE_VERTICAL_TYPE) &&
        !identical(type[[index]], FAKE_TYPE_DATE)

      if (!kept) {
        return(NULL)
      }

      return(link_row(
        sheet,
        column,
        FAKE_LIST_AUTO_CONTROL,
        origin_sheet,
        origin_column
      ))
    }

    arguments <- value_of_arguments(details[[index]])

    if (is.null(arguments)) {
      return(NULL)
    }

    origin_sheet <- variable_sheet(dict, arguments[["lookup"]])
    key_column <- link_column(tables, sheet, arguments[["key"]])
    origin_column <- link_column(tables, origin_sheet, arguments[["lookup"]])
    value_column <- link_column(tables, origin_sheet, arguments[["value"]])

    if (anyNA(c(key_column, origin_column, value_column))) {
      return(NULL)
    }

    link_row(
      sheet,
      column,
      "value_of",
      origin_sheet,
      origin_column,
      key_column = key_column,
      value_column = value_column
    )
  })

  specs <- specs[!vapply(specs, is.null, logical(1))]

  if (length(specs) == 0) {
    none <- character()
    return(link_row(none, none, none, none, none))
  }

  do.call(rbind, specs)
}

#' One row of the link table
#'
#' @param sheet,column Where the linked column sits.
#' @param kind `list_auto` or `value_of`.
#' @param origin_sheet,origin_column The column it reads from.
#' @param key_column,value_column For a lookup, the key on the column's own
#'   worksheet and the column answered out of the lookup table.
#'
#' @return A data frame.
#' @noRd
link_row <- function(
  sheet,
  column,
  kind,
  origin_sheet,
  origin_column,
  key_column = NA_character_,
  value_column = NA_character_
) {
  data.frame(
    sheet = sheet,
    column = column,
    kind = kind,
    origin_sheet = origin_sheet,
    origin_column = origin_column,
    key_column = rep_len(key_column, length(sheet)),
    value_column = rep_len(value_column, length(sheet)),
    stringsAsFactors = FALSE
  )
}

#' The order the linked columns are filled in
#'
#' A linked column can read another linked column: a lookup keyed on a
#' `list_auto` column, or a `list_auto` column collecting a lookup. A column
#' is filled once every linked column it reads is filled. A setup whose links
#' run in a circle has the rest filled in the order the dictionary gives.
#'
#' @param links The link table.
#'
#' @return An integer vector of row positions.
#' @noRd
fake_link_order <- function(links) {
  ids <- link_id(links$sheet, links$column)
  reads <- lapply(seq_len(nrow(links)), function(index) {
    link <- links[index, , drop = FALSE]
    read <- c(
      link_id(link$origin_sheet, link$origin_column),
      link_id(link$origin_sheet, link$value_column),
      link_id(link$sheet, link$key_column)
    )
    intersect(setdiff(read, ids[[index]]), ids)
  })

  order <- integer()
  left <- seq_len(nrow(links))

  while (length(left) > 0) {
    ready <- left[vapply(
      left,
      function(index) all(reads[[index]] %in% ids[order]),
      logical(1)
    )]

    if (length(ready) == 0) {
      ready <- left
    }

    order <- c(order, ready)
    left <- setdiff(left, ready)
  }

  order
}

#' One name for a column of one worksheet
#'
#' @param sheet,column The worksheet and the column.
#'
#' @return A character vector.
#' @noRd
link_id <- function(sheet, column) {
  paste(sheet, column, sep = "\r")
}

#' The three variables a `VALUE_OF` formula names
#'
#' @param formula The control details of a variable.
#'
#' @return A named character vector of `key`, `lookup` and `value`, or `NULL`
#'   when the text is no `VALUE_OF` formula of three names.
#' @noRd
value_of_arguments <- function(formula) {
  if (is.na(formula) || !grepl(FAKE_VALUE_OF_CALL, formula, perl = TRUE)) {
    return(NULL)
  }

  inside <- sub(FAKE_VALUE_OF_CALL, "\\1", formula, perl = TRUE)
  arguments <- trimws(strsplit(inside, ",", fixed = TRUE)[[1]])
  arguments <- gsub('^"|"$', "", arguments)

  if (length(arguments) != 3 || !all(nzchar(arguments))) {
    return(NULL)
  }

  stats::setNames(arguments, c("key", "lookup", "value"))
}

#' The worksheet a variable sits on
#'
#' @param dict The dictionary of the setup.
#' @param variable The variable name.
#'
#' @return The worksheet name, `NA` when the dictionary does not hold it.
#' @noRd
variable_sheet <- function(dict, variable) {
  sheet <- dict$sheet_name[dict$variable_name %in% variable]

  if (length(sheet) == 0) NA_character_ else sheet[[1]]
}

#' The type of a worksheet
#'
#' @param dict The dictionary of the setup.
#' @param sheet The worksheet name.
#'
#' @return The sheet type, `NA` when the dictionary does not name the sheet.
#' @noRd
sheet_type <- function(dict, sheet) {
  type <- dict$sheet_type[dict$sheet_name %in% sheet]

  if (length(type) == 0) NA_character_ else type[[1]]
}

#' The column a variable is drawn under
#'
#' A health facility variable is drawn under an `hf_` lead, the way the
#' generated linelist names it.
#'
#' @param tables The drawn worksheets.
#' @param sheet The worksheet of the variable.
#' @param variable The variable name.
#'
#' @return The column name, `NA` when the worksheet holds no such column.
#' @noRd
link_column <- function(tables, sheet, variable) {
  if (is.na(sheet) || is.na(variable) || !sheet %in% names(tables)) {
    return(NA_character_)
  }

  columns <- names(tables[[sheet]])
  candidates <- c(variable, paste0(FAKE_HF_CONTROL, "_", variable))
  found <- candidates[candidates %in% columns]

  if (length(found) == 0) NA_character_ else found[[1]]
}

#' The values one drawn column holds
#'
#' @param tables The drawn worksheets.
#' @param sheet,column Where the column sits.
#'
#' @return The column.
#' @noRd
link_values <- function(tables, sheet, column) {
  tables[[sheet]][[column]]
}

#' A `list_auto` column out of the values of its origin
#'
#' The linelist offers the values entered under the origin, each once, so the
#' column draws among those.
#'
#' @param origin The values of the origin column.
#' @param n How many records.
#' @param share How much of the column to leave missing.
#'
#' @return A vector of `n` values of the origin's type, `NA` throughout when
#'   the origin holds nothing.
#' @noRd
sample_list_auto <- function(origin, n, share = FAKE_MISSING_SHARE) {
  offered <- unique(origin[is_filled(origin)])

  if (length(offered) == 0) {
    return(rep(NA_character_, n))
  }

  thin_values(pick(offered, n), share = share, empty = offered[NA_integer_])
}

#' Work a `VALUE_OF` lookup out for every record
#'
#' The linelist matches the key against the lookup column without minding the
#' case and answers the first row that matches. A key that matches nothing,
#' or a missing key, answers nothing.
#'
#' @param keys The key column of the worksheet.
#' @param lookup The lookup column of the lookup table.
#' @param values The value column of the lookup table.
#'
#' @return A vector of the type of `values`, one per key.
#' @noRd
look_up_values <- function(keys, lookup, values) {
  found <- match(
    tolower(as.character(keys)),
    tolower(as.character(lookup)),
    incomparables = NA
  )

  found[!is_filled(keys)] <- NA_integer_
  values[found]
}
