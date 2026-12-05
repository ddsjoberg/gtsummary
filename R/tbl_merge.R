#' Merge tables
#'
#' @description
#' Merge gtsummary tables, e.g. `tbl_regression`, `tbl_uvregression`, `tbl_stack`,
#' `tbl_summary`, `tbl_svysummary`, etc.
#'
#' This function merges **like tables**.
#' Generally, this means each of the tables being merged
#' should have the same structure.
#' When merging tables with different structures, rows may appear
#' out of order.
#' The ordering of rows can be updated with `modify_table_body(~dplyr::arrange(.x, ...))`.
#'
#' @param tbls (`list`)\cr
#'   List of gtsummary objects to merge
#' @param tab_spanner (`character`)\cr
#'   Character vector specifying the spanning headers.
#'   Must be the same length as `tbls`. The
#'   strings are interpreted with `gt::md`.
#'   Must be same length as `tbls` argument. Default is `NULL`, and places
#'   a default spanning header. If `FALSE`, no header will be placed.
#' @param merge_vars (`character`)\cr
#'   Column names that are used as the merge IDs.
#'   The default is `NULL`, which merges on
#'   `c(any_of(c("variable", "row_type", "var_label", "label"), cards::all_ard_groups())`.
#'   Any column name included here that does not appear in all tables, will
#'   be removed.
#' @param tbl_ids (`character`)\cr
#'   Optional character vector of IDs that will be assigned to the input tables.
#'   The ID is assigned by assigning a name to the `tbls` list, which is
#'   returned in `x$tbls`.
#' @param quiet (scalar `logical`)\cr
#'   When `FALSE`, a message is printed when unlike tables are merged warning
#'   users of potential row ordering issues.
#'
#' @author Daniel D. Sjoberg
#' @export
#' @return A `'tbl_merge'` object
#'
#' @examplesIf (identical(Sys.getenv("NOT_CRAN"), "true") || identical(Sys.getenv("IN_PKGDOWN"), "true")) && gtsummary:::is_pkg_installed('survival')
#' # Example 1 ----------------------------------
#' # Side-by-side Regression Models
#' library(survival)
#'
#' t1 <-
#'   glm(response ~ trt + grade + age, trial, family = binomial) %>%
#'   tbl_regression(exponentiate = TRUE)
#' t2 <-
#'   coxph(Surv(ttdeath, death) ~ trt + grade + age, trial) %>%
#'   tbl_regression(exponentiate = TRUE)
#'
#' tbl_merge(
#'   tbls = list(t1, t2),
#'   tab_spanner = c("**Tumor Response**", "**Time to Death**")
#' )
#'
#' # Example 2 ----------------------------------
#' # Descriptive statistics alongside univariate regression, with no spanning header
#' t3 <-
#'   trial[c("age", "grade", "response")] %>%
#'   tbl_summary(missing = "no") %>%
#'   add_n() %>%
#'   modify_header(stat_0 ~ "**Summary Statistics**")
#' t4 <-
#'   tbl_uvregression(
#'     trial[c("ttdeath", "death", "age", "grade", "response")],
#'     method = coxph,
#'     y = Surv(ttdeath, death),
#'     exponentiate = TRUE,
#'     hide_n = TRUE
#'   )
#'
#' tbl_merge(tbls = list(t3, t4)) %>%
#'   modify_spanning_header(everything() ~ NA_character_)
tbl_merge <- function(tbls, tab_spanner = NULL, merge_vars = NULL, tbl_ids = NULL,
                      quiet = FALSE) {
  set_cli_abort_call()

  # input checks ---------------------------------------------------------------
  # class of tbls
  if (!inherits(tbls, "list")) {
    cli::cli_abort(
      "Expecting argument {.arg tbls} to be class {.cls list}, e.g. {.code tbl_merge(tbls = list(tbl1, tbl2))}.",
      call = get_cli_abort_call()
    )
  }
  cards::check_list_elements(
    x = tbls,
    predicate = \(x) inherits(x, "gtsummary"),
    error_msg = "All objects in {.arg tbls} list must be class {.cls gtsummary}."
  )
  check_class(merge_vars, cls = "character", allow_empty = TRUE)
  check_class(tbl_ids, cls = "character", allow_empty = TRUE)
  if (!is_empty(tbl_ids)) {
    check_identical_length(tbls, tbl_ids)
  }

  if (!is_empty(tab_spanner) && !isFALSE(tab_spanner) && !is.character(tab_spanner)) {
    cli::cli_abort(
      "The {.arg tab_spanner} argument must be {.code NULL}, {.val {FALSE}}, or class {.cls character}.",
      call = get_cli_abort_call()
    )
  }

  # setting the merging columns ------------------------------------------------
  merge_vars <- .tbl_merge_vars(tbls, merge_vars)

  if (is_empty(merge_vars)) {
    cli::cli_abort(
      "The tables in the {.arg tbls} argument do not share any columns specified in {.arg merge_vars} argument and merge cannot be performed.",
      call = get_cli_abort_call()
    )
  }

  tbls_length <- length(tbls)

  # check whether tables are mis-matched in any way ----------------------------
  if (isFALSE(quiet)) .check_merge_likeness(tbls, merge_vars)

  # adding tab spanners if requested -------------------------------------------
  if (!isFALSE(tab_spanner)) {
    # if tab spanner is null, default is Table 1, Table 2, etc....
    if (is_empty(tab_spanner)) {
      tab_spanner <- paste0(c("**Table "), seq_len(tbls_length), "**")
    }

    # length of spanning header matches number of models passed
    if (tbls_length != length(tab_spanner)) {
      cli::cli_abort(
        "The lengths of arguments {.arg tbls} and {.arg tab_spanner} must be the same.",
        call = get_cli_abort_call()
      )
    }

    # adding tab_spanners
    tbls <-
      map2(
        tbls, seq_along(tbls),
        ~ modify_spanning_header(.x, -all_of(merge_vars) ~ tab_spanner[.y])
      )
  }


  # merging tables -------------------------------------------------------------
  # first renaming columns with index suffix
  lst_table_body <-
    map(
      seq_along(tbls),
      \(i) {
        tbls[[i]]$table_body |>
          dplyr::rename_with(
            .fn = ~paste(., i, sep = "_"),
            .cols = -all_of(merge_vars)
          )
      }
    )

  # now merge all the table bodies together
  table_body <-
    lst_table_body |>
    reduce(.f = dplyr::full_join, by = merge_vars) |>
    suppressWarnings() |> # suppress many to many merge warning
    dplyr::relocate(all_of(merge_vars), .before = 1L)

  # renaming columns in stylings and updating ----------------------------------
  x <- .create_gtsummary_object(table_body = table_body,
                                tbls = tbls,
                                call_list = list(tbl_merge = match.call()))

  x <- .tbl_merge_update_table_styling(x = x, tbls = tbls, merge_vars = merge_vars)

  # add tbl_ids, if specified --------------------------------------------------
  if (!is_empty(tbl_ids)) {
    names(x$tbls) <- tbl_ids
  }

  # returning results ----------------------------------------------------------
  class(x) <- c("tbl_merge", "gtsummary")
  x
}

.tbl_merge_vars <- function(tbls, merge_vars) {
  if (is_empty(merge_vars)) {
    merge_vars <-
      dplyr::select(
        tbls[[1]]$table_body,
        any_of(c("variable", "row_type", "var_label", "label")),
        cards::all_ard_groups()
      ) |>
      names()
  }

  # Merge columns must be present in every table.
  map(tbls, ~ names(.x$table_body)) |>
    reduce(.f = intersect, .init = merge_vars)
}
.tbl_merge_update_table_styling <- function(x, tbls, merge_vars) {
  # update table_styling$header
  x$table_styling$header <-
    map2(
      tbls, seq_along(tbls),
      ~ .x$table_styling$header %>%
        dplyr::filter(!(.data$column %in% .env$merge_vars & .y != 1)) %>%
        dplyr::mutate(
          column = ifelse(
            .data$column %in% .env$merge_vars & .y == 1,
            .data$column,
            paste0(.data$column, "_", .y)
          )
        )
    ) %>%
    reduce(.rows_update_table_styling_header, .init = x$table_styling$header)

  # per-table invariants used when renaming columns in `rows` expressions:
  # the header columns, and a lazily-built, reusable data mask for evaluation
  lst_columns <- map(tbls, ~ .x$table_styling$header$column)
  lst_get_mask <- map(tbls, function(.tbl) {
    force(.tbl)
    mask <- NULL
    function() {
      if (is.null(mask)) mask <<- rlang::as_data_mask(.tbl$table_body)
      mask
    }
  })

  for (style_type in c("spanning_header", "footnote_header", "footnote_body",
                       "footnote_spanning_header", "abbreviation", "source_note",
                       "fmt_fun", "post_fmt_fun", "indent", "text_format",
                       "fmt_missing", "cols_merge")) {
    x$table_styling[[style_type]] <-
      map(
        rev(seq_along(tbls)),
        function(i) {
          style_updated <- tbls[[i]]$table_styling[[style_type]]

          # return if there are no rows
          if (!is.data.frame(style_updated) || nrow(style_updated) == 0) {
            return(style_updated)
          }

          # renaming column variable
          if ("column" %in% names(style_updated)) {
            style_updated$column <-
              ifelse(
                style_updated$column %in% merge_vars | is.na(style_updated$column),
                style_updated$column,
                paste0(style_updated$column, "_", i)
              ) %>%
              as.character()
          }

          # updating column names in rows expr/quo
          if ("rows" %in% names(style_updated)) {
            style_updated$rows <-
              .rename_variables_in_expression_list(
                style_updated$rows, i, tbls[[i]], merge_vars = merge_vars,
                columns = lst_columns[[i]], get_mask = lst_get_mask[[i]]
              )
          }

          # updating column names in pattern string
          if ("pattern" %in% names(style_updated)) {
            style_updated$pattern <-
              map_chr(
                style_updated$pattern,
                ~ .rename_variables_in_pattern(.x, i, tbls[[i]], merge_vars = merge_vars)
              )
          }

          style_updated
        }
      ) |>
      dplyr::bind_rows()
  }

  # take the first non-NULL element from tbls[[.]]
  for (style_type in c("caption")) {
    x$table_styling[[style_type]] <-
      map(seq_along(tbls), ~ getElement(tbls, .x) |> getElement("table_styling") |> getElement(style_type)) %>%
      reduce(.f = \(.x, .y) .x %||% .y)
  }

  # # rename variables in expressions, and take first non-NULL element
  for (style_type in "horizontal_line_above") {
    x$table_styling[[style_type]] <-
      map(
        seq_along(tbls),
        ~ .rename_variables_in_expression(
          rows = getElement(tbls, .x) |> getElement("table_styling") |> getElement(style_type),
          id = .x,
          tbl = tbls[[.x]],
          merge_vars = merge_vars
        )
      ) %>%
      reduce(.f = \(.x, .y) .x %||% .y)
  }

  x
}

.rename_variables_in_expression <- function(rows, id, tbl, merge_vars,
                                             columns = tbl$table_styling$header$column,
                                             get_mask = function() tbl$table_body) {
  # cheap short-circuit for the common literal-NULL case, avoiding evaluation
  if (is.null(rows) || (is_quosure(rows) && quo_is_null(rows))) {
    return(rows)
  }

  # convert rows to proper expression
  expr <- switch(inherits(rows, "quosure"), f_rhs(rows)) %||% rows

  # get all variable names in expression to be renamed
  var_list <-
    expr(~ !!expr) %>%
    eval() %>%
    all.vars() %>%
    setdiff(merge_vars) %>%
    intersect(columns)

  # if no variables to rename, return rows unaltered
  # (when there is nothing to rename, the original expression is returned whether
  #  or not it evaluates to NULL, so the evaluation below can be skipped here)
  if (identical(var_list, character())) {
    return(rows)
  }

  # if the row expression evaluates to NULL, return it unmodified
  if (is.null(eval_tidy(rows, data = get_mask()))) {
    return(rows)
  }

  # creating arguments list for `substitute()`
  substitute_args <- paste0(var_list, "_", id) %>%
    map(~ expr(as.name(!!.x))) %>%
    set_names(var_list)

  # renaming columns in expression
  expr_renamed <- expr(do.call("substitute", list(expr, list(!!!substitute_args)))) %>% eval()

  # if original rows was a quosure, convert it back to one
  if (inherits(rows, "quosure")) {
    expr_renamed <-
      quo(!!expr_renamed) %>% structure(.Environment = attr(rows, ".Environment"))
  }

  expr_renamed
}

# apply `.rename_variables_in_expression()` over a list of `rows` expressions,
# computing each unique expression only once (many styling rows share the same
# `rows` quosure). `.rename_variables_in_expression()` is a pure function of its
# arguments, so identical inputs yield identical outputs.
.rename_variables_in_expression_list <- function(rows_list, id, tbl, merge_vars,
                                                  columns, get_mask) {
  n <- length(rows_list)
  result <- vector("list", n)
  seen_in <- list()
  seen_out <- list()

  for (j in seq_len(n)) {
    hit <- NULL
    for (k in seq_along(seen_in)) {
      if (identical(seen_in[[k]], rows_list[[j]])) {
        hit <- k
        break
      }
    }
    if (is.null(hit)) {
      out <- .rename_variables_in_expression(
        rows_list[[j]], id, tbl, merge_vars,
        columns = columns, get_mask = get_mask
      )
      seen_in[[length(seen_in) + 1L]] <- rows_list[[j]]
      seen_out[[length(seen_out) + 1L]] <- out
      result[[j]] <- out
    } else {
      result[[j]] <- seen_out[[hit]]
    }
  }

  result
}

.rename_variables_in_pattern <- function(pattern, id, tbl, merge_vars) {
  # get all variable names in expression to be renamed
  columns <- tbl$table_styling$header$column
  var_list <-
    str_extract_all(pattern, "\\{.*?\\}") %>%
    map(~ str_remove_all(.x, pattern = "}", fixed = TRUE)) %>%
    map(~ str_remove_all(.x, pattern = "{", fixed = TRUE)) %>%
    unlist() %>%
    setdiff(merge_vars) %>%
    intersect(columns)

  # if no variables to rename, return rows unaltered
  if (identical(var_list, character())) {
    return(pattern)
  }

  # replace variables with new names in pattern string.
  for (v in var_list) {
    pattern <-
      str_replace_all(
        string = pattern,
        pattern = paste0("{", v, "}"),
        replacement = paste0("{", v, "_", id, "}"),
        fixed = TRUE
      )
  }

  pattern
}

.check_merge_likeness <- function(tbls, merge_vars) {
  tbl1_nrow <- nrow(tbls[[1]]$table_body)

  # check the number of rows is the same in all tbls
  for (i in seq_along(tbls)[-1]) {
    if (tbl1_nrow != nrow(tbls[[i]]$table_body)) {
      cli::cli_inform(
        c("The number rows in the tables to be merged do not match,
           which {.emph may} result in rows appearing out of order.",
          i = "See {.help [{.fun tbl_merge}](gtsummary::tbl_merge)} help file for details.
               Use {.code quiet=TRUE} to silence message."),
        call = get_cli_abort_call()
      )
      return(invisible())
    }
  }

  # check merge-on variables uniquely identify the rows
  for (i in seq_along(tbls)) {
    if (nrow(tbls[[i]]$table_body) != nrow(dplyr::distinct(tbls[[i]]$table_body[merge_vars]))) {
      cli::cli_inform(
        c("The {.arg merge_vars} columns do not uniquely identify rows in all {.arg tbls},
           which may result in rows appearing out of order.",
          i = "See {.help [{.fun tbl_merge}](gtsummary::tbl_merge)} help file for details.
               Use {.code quiet=TRUE} to silence message."),
        call = get_cli_abort_call()
      )
      return(invisible())
    }
  }
}

