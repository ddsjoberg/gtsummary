#' Add CI Column
#'
#' Add a new column with the confidence intervals for proportions, means, etc.
#'
#' @param x (`tbl_summary`)\cr
#'   a summary table of class `'tblsummary'`
#' @param statistic ([`formula-list-selector`][syntax])\cr
#'   Indicates how the confidence interval will be displayed.
#'   Default is `list(all_continuous() ~ "{conf.low}, {conf.high}", all_categorical() ~ "{conf.low}%, {conf.high}%")`
#' @param method ([`formula-list-selector`][syntax])\cr
#'   Confidence interval method. Default is
#'   `list(all_continuous() ~ "svymean", all_categorical() ~ "svyprop.logit")`.
#'   See details below.
#' @param df (`numeric`)\cr
#'   denominator degrees of freedom, passed to `survey::svyciprop(df)` or `confint(df)`.
#'   Default is `survey::degf(x$inputs$data)`.
#' @inheritParams add_ci.tbl_summary
#' @inheritParams rlang::args_dots_empty
#'
#' @section method argument:
#'
#' Must be one of
#' - `"svyprop.logit"`, `"svyprop.likelihood"`, `"svyprop.asin"`,
#'     `"svyprop.beta"`, `"svyprop.mean"`, `"svyprop.xlogit"`
#'     calculated via `survey::svyciprop()` for **categorical** variables
#' - `"svymean"` calculated via `survey::svymean()` for **continuous** variables
#' - `"svymedian.mean"`, `"svymedian.beta"`, `"svymedian.xlogit"`,
#'     `"svymedian.asin"`, `"svymedian.score"` calculated via `survey::svyquantile(quantiles = 0.5)` for **continuous** variables
#'
#' @section Row and cell percentages:
#'
#' The confidence intervals for categorical variables correspond to the
#' percentages requested in `tbl_svysummary(percent)`.
#'
#' - `"column"`: the proportion with each level of the variable within each level
#'     of the `by` variable.
#' - `"row"`: the proportion with each level of the `by` variable within each
#'     level of the variable. The levels of the variable are
#'     treated as domains, i.e. subsets of the survey design object. Without a `by`
#'     variable and in the overall column, row percentages are 100% by definition
#'     and no confidence interval is shown.
#' - `"cell"`: the proportion with each combination of the two variables among
#'     the observations with no missing values in either of them.
#'
#' @return gtsummary table
#' @export
#' @name add_ci.tbl_svysummary
#'
#' @examplesIf (identical(Sys.getenv("NOT_CRAN"), "true") || identical(Sys.getenv("IN_PKGDOWN"), "true")) && gtsummary:::is_pkg_installed("survey") && gtsummary:::is_pkg_installed("broom",  ref = "cardx")
#' data(api, package = "survey")
#' survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc) |>
#'   tbl_svysummary(
#'     by = "both",
#'     include = c(api00, stype),
#'     statistic = all_continuous() ~ "{mean} ({sd})"
#'   ) |>
#'   add_stat_label() |>
#'   add_ci(pattern = "{stat} (95% CI {ci})") |>
#'   modify_header(all_stat_cols() ~ "**{level}**") |>
#'   modify_spanning_header(all_stat_cols() ~ "**Survived**")
add_ci.tbl_svysummary <- function(x,
                                  method = list(all_continuous() ~ "svymean", all_categorical() ~ "svyprop.logit"),
                                  include = everything(),
                                  statistic =
                                    list(all_continuous() ~ "{conf.low}, {conf.high}",
                                         all_categorical() ~ "{conf.low}%, {conf.high}%"),
                                  conf.level = 0.95,
                                  style_fun =
                                    list(all_continuous() ~ label_style_sigfig(),
                                         all_categorical() ~ label_style_sigfig(scale =  100)),
                                  pattern = NULL,
                                  df = survey::degf(x$inputs$data),
                                  ...) {
  set_cli_abort_call()
  check_dots_used()
  updated_call_list <- c(x$call_list, list(add_ci = match.call()))

  # check inputs ---------------------------------------------------------------
  check_scalar_range(conf.level, range = c(0, 1))
  check_string(pattern, allow_empty = TRUE)

  # process inputs -------------------------------------------------------------
  cards::process_selectors(
    data = scope_table_body(x$table_body),
    include = {{ include }}
  )

  if (missing(method)) {
    method <- get_theme_element("add_ci.tbl_svysummary-arg:method", default = list(all_continuous() ~ "svymean", all_categorical() ~ "svyprop.logit"))
  }

  cards::process_formula_selectors(
    data = scope_table_body(x$table_body |> dplyr::filter(.data$variable %in% .env$include)),
    method = method,
    statistic = statistic,
    style_fun = style_fun
  )
  cards::fill_formula_selectors(
    data = scope_table_body(x$table_body |> dplyr::filter(.data$variable %in% .env$include)),
    method = eval(formals(asNamespace("gtsummary")[["add_ci.tbl_svysummary"]])[["method"]]),
    statistic = eval(formals(asNamespace("gtsummary")[["add_ci.tbl_svysummary"]])[["statistic"]]),
    style_fun = eval(formals(asNamespace("gtsummary")[["add_ci.tbl_svysummary"]])[["style_fun"]])
  )

  # check statistic and style_fun arg ------------------------------------------
  cards::check_list_elements(
    x = statistic,
    predicate = \(x) {
      is_string(x) && # must be a string
        !is_empty(.extract_glue_elements(x)) && # must contain at least one glue element
        is_empty(setdiff(.extract_glue_elements(x), c("conf.low", "conf.high"))) # glue elements must be conf.low and conf.high only
    },
    error_msg = c(
      "There was an error in the values passed for the {.arg statistic} argument.",
      i = "The value must be a string of length {.val {1}}.",
      i = "The value must contain glue-style elements and only {.val {{conf.low}}} and {.val {{conf.high}}} may be included."
    )
  )
  cards::check_list_elements(
    x = style_fun,
    predicate = \(x) is.function(x),
    error_msg = "The values passed in the {.arg style_fun} argument must be functions."
  )

  # check the method values match the summary types ----------------------------
  methods_continuous <-
    c("svymean", "svymedian", "svymedian.mean", "svymedian.beta", "svymedian.xlogit",
      "svymedian.asin", "svymedian.score")
  methods_categorical <-
    c("svyprop", "svyprop.logit", "svyprop.likelihood", "svyprop.asin",
      "svyprop.beta", "svyprop.mean", "svyprop.xlogit")

  walk(
    include,
    \(variable) {
      if (x$input$type[[variable]] %in% c("continuous", "continuous2") &&
          !method[[variable]] %in% methods_continuous) {
        cli::cli_abort(
          "The value of the {.arg method} argument for continuous variable
           {.val {variable}} must be one of {.val {methods_continuous}}",
          call = get_cli_abort_call()
        )
      }
      else if (x$input$type[[variable]] %in% c("categorical", "dichotomous") &&
               !method[[variable]] %in% methods_categorical) {
        cli::cli_abort(
          'The value of the {.arg method} argument for categorical variable
           {.val {variable}} must be one of {.val {methods_categorical}}',
          call = get_cli_abort_call()
        )
      }
    }
  )

  # check if mean CI selected for summary without a mean -----------------------
  variables_with_mean_ci <- keep(method, ~.x == "svymean") |> names()
  walk(
    variables_with_mean_ci,
    function(variable) {
      if (!"mean" %in% .extract_glue_elements(x[["inputs"]][["statistic"]][[variable]])) {
        cli::cli_inform(
          "A confidence interval for the mean in variable {.val {variable}} was
           requested; however, the primary table does not contain a mean."
        )
      }
    }
  )

  # row percentages without a `by` variable are 100% by definition -------------
  variables_row_percent <-
    keep(include, \(v) x$inputs$percent == "row" && x$inputs$type[[v]] %in% c("categorical", "dichotomous"))
  if (is_empty(x$inputs$by) && !is_empty(variables_row_percent)) {
    cli::cli_inform(
      "Row percentages in a table without a {.arg by} variable are 100% by definition,
       and no confidence interval is shown for {.val {variables_row_percent}}."
    )
  }

  # calculate ARD CIs ----------------------------------------------------------
  x$cards$add_ci <-
    .calculate_add_ci_cards_svysummary(data = x$inputs$data, include = include, by = x$inputs$by,
                                       method = method, style_fun = style_fun, conf.level = conf.level,
                                       overall= "add_overall" %in% names(x$call_list), df = df,
                                       value = x$inputs$value, percent = x$inputs$percent)

  # finalize styling of the table ----------------------------------------------
  x <- brdg_add_ci(x, pattern = pattern, statistic = statistic, include = include,
                   conf.level = conf.level, updated_call_list = updated_call_list)

  # overall row percentages are not estimated, and their CI cells are left blank
  if (!is_empty(variables_row_percent) && "ci_stat_0" %in% names(x$table_body)) {
    x$table_body$ci_stat_0[x$table_body$variable %in% variables_row_percent] <- NA_character_
  }

  x
}

.calculate_add_ci_cards_svysummary <- function(data, include, by, method, style_fun, conf.level, overall = FALSE, df, value, percent) {
  lst_cards <-
    lapply(
      include,
      FUN = \(v) .calculate_one_ci_ard_svysummary(data = data, variable = v, by = by, method = method, conf.level = conf.level, df = df, value = value, percent = percent)
    ) |>
    set_names(include)

  # if we need to add an overall calculation if `add_overall()` has been previously run
  if (isTRUE(overall)) {
    lst_cards <-
      lapply(
        include,
        FUN = \(v) .calculate_one_ci_ard_svysummary(data = data, variable = v, by = NULL, method = method, conf.level = conf.level, df = df, value = value, percent = percent)
      ) |>
      set_names(include) |>
      append(lst_cards)
  }


  lst_cards |>
    # update the formatting function and apply the function
    imap(
      ~dplyr::mutate(
        .x,
        fmt_fun = ifelse(.data$stat_name %in% c("estimate", "conf.low", "conf.high"),
                        list(style_fun[[.y]]),
                        .data$fmt_fun)
      ) |>
        cards::apply_fmt_fun()
    ) |>
    dplyr::bind_rows() |>
    cards::tidy_ard_column_order() |>
    .sort_logical_by_levels(data = data, by = by, percent = percent)
}

.calculate_one_ci_ard_svysummary <- function(data, variable, by, method, conf.level, df, value, percent) {
  # row and cell percentages for categorical variables are handled separately
  if (startsWith(method[[variable]], "svyprop") && percent %in% c("row", "cell")) {
    fn <-
      switch(percent,
        "row" = .calculate_svyprop_ci_row,
        "cell" = .calculate_svyprop_ci_cell
      )
    return(fn(data, variable, by, method[[variable]], conf.level, df, value))
  }

  switch(
    method[[variable]],
    # continuous variables
    "svymean" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymean", df = df),
    "svymedian.mean" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.mean", df = df),
    "svymedian.beta" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.beta", df = df),
    "svymedian.xlogit" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.xlogit", df = df),
    "svymedian.asin" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.asin", df = df),
    "svymedian.score" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.score", df = df),

    # categorical variables
    "svyprop.logit" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "logit", df = df, value = value),
    "svyprop.likelihood" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "likelihood", df = df, value = value),
    "svyprop.asin" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "asin", df = df, value = value),
    "svyprop.beta" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "beta", df = df, value = value),
    "svyprop.mean" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "mean", df = df, value = value),
    "svyprop.xlogit" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "xlogit", df = df, value = value),

    # documentation for `"svymedian"` and `"svyprop"` were removed in gtsummary v2.0
    "svymedian" = cardx::ard_continuous_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "svymedian.mean", df = df),
    "svyprop" = cardx::ard_categorical_ci(data, variables = all_of(variable), by = any_of(by), conf.level = conf.level, method = "logit", df = df, value = value)
  )
}

# CI for P(by = b | variable = v): each level of `variable` is a domain of the design
.calculate_svyprop_ci_row <- function(data, variable, by, method, conf.level, df, value) {
  # without a `by` variable, row percentages are 100% by definition and have no CI
  if (is_empty(by)) {
    ard <-
      cardx::ard_categorical_ci(
        data,
        variables = all_of(variable),
        conf.level = conf.level,
        method = .svyprop_method(method),
        df = df,
        value = list()
      ) |>
      dplyr::mutate(
        stat = ifelse(.data$stat_name %in% "estimate", list(1), .data$stat),
        stat = ifelse(.data$stat_name %in% c("conf.low", "conf.high"), list(NA_real_), .data$stat),
        warning = list(NULL),
        error = list(NULL)
      )
  } else {
    data <- .svy_fill_missing_zero_weight(data, by)

    # swap the roles of the two variables, and swap the column names back after.
    # `value = list()` ensures all levels of `by` are returned
    ard <-
      cardx::ard_categorical_ci(
        data,
        variables = all_of(by),
        by = all_of(variable),
        conf.level = conf.level,
        method = .svyprop_method(method),
        df = df,
        value = list()
      ) |>
      dplyr::rename(
        group1 = "variable", group1_level = "variable_level",
        variable = "group1", variable_level = "group1_level"
      )

    # use the same row order as the column percentages, i.e. sorted by the `by` levels first
    by_levels <- map_chr(ard$group1_level, as.character)
    ard <- ard[order(match(by_levels, unique(by_levels))), ]
  }

  # the percentage is undefined for levels without any (weighted) observations
  observed <- stats::weights(data, "sampling") > 0
  observed_levels <- unique(as.character(data$variables[[variable]][observed]))
  ard |>
    dplyr::mutate(
      stat =
        ifelse(
          .data$stat_name %in% c("estimate", "conf.low", "conf.high") &
            !map_chr(.data$variable_level, as.character) %in% .env$observed_levels,
          list(NA_real_),
          .data$stat
        )
    ) |>
    .finalize_svyprop_ci_ard(value = value[[variable]])
}

# CI for P(variable = v, by = b) among observations with a non-missing `variable`.
# Observations with a missing `by` have already been removed in `tbl_svysummary()`.
.calculate_svyprop_ci_cell <- function(data, variable, by, method, conf.level, df, value) {
  data <-
    inject(subset(data, !is.na(!!sym(variable)))) |>
    .svy_fill_missing_zero_weight(c(by, variable))

  # without a `by` variable, the cell percentages are the marginal percentages
  if (is_empty(by)) {
    ard <-
      cardx::ard_categorical_ci(
        data,
        variables = all_of(variable),
        conf.level = conf.level,
        method = .svyprop_method(method),
        df = df,
        value = list()
      )
    return(.finalize_svyprop_ci_ard(ard, value = value[[variable]]))
  }

  by_levels <- .svy_unique_levels(data$variables[[by]])
  variable_levels <- .svy_unique_levels(data$variables[[variable]])
  df_cells <-
    tidyr::expand_grid(group1_level = as.list(by_levels), variable_level = as.list(variable_levels))

  # add a factor to the design identifying the row of `df_cells` each observation belongs to
  data$variables[["..gts_cell_id.."]] <-
    factor(
      (match(data$variables[[by]], by_levels) - 1L) * length(variable_levels) +
        match(data$variables[[variable]], variable_levels),
      levels = seq_len(nrow(df_cells))
    )

  ard <-
    cardx::ard_categorical_ci(
      data,
      variables = "..gts_cell_id..",
      conf.level = conf.level,
      method = .svyprop_method(method),
      df = df,
      value = list()
    )

  # replace the cell ID with the levels of the `by` and summary variables
  cell_id <- map_int(ard$variable_level, as.integer)
  ard |>
    dplyr::mutate(
      group1 = .env$by,
      group1_level = df_cells$group1_level[cell_id],
      variable = .env$variable,
      variable_level = df_cells$variable_level[cell_id]
    ) |>
    .finalize_svyprop_ci_ard(value = value[[variable]])
}

.finalize_svyprop_ci_ard <- function(ard, value) {
  # for dichotomous variables, keep the summarized value only
  if (!is_empty(value)) {
    ard <- ard |> dplyr::filter(unlist(.data$variable_level) %in% .env$value)
  }

  ard |>
    # an interval that cannot be calculated is reported as `NA`
    cards::replace_null_statistic() |>
    dplyr::ungroup() |>
    cards::tidy_ard_column_order()
}

# subsetting a calibrated or post-stratified design keeps the excluded rows with a
# weight of zero. These rows do not contribute to the results, but `NA` values in
# them would propagate to the estimates, and are replaced with an arbitrary level.
.svy_fill_missing_zero_weight <- function(data, variables) {
  for (v in variables) {
    is_missing <- is.na(data$variables[[v]])
    if (any(is_missing)) {
      data$variables[[v]][is_missing] <- data$variables[[v]][!is_missing][1]
    }
  }
  data
}

.svyprop_method <- function(method) {
  if (method == "svyprop") "logit" else sub("^svyprop\\.", "", method)
}

# unobserved factor levels are included, and logical levels are always `c(TRUE, FALSE)`
.svy_unique_levels <- function(x) {
  if (is.logical(x)) {
    return(c(TRUE, FALSE))
  }
  if (is.factor(x)) {
    return(factor(levels(x), levels = levels(x)))
  }
  sort(unique(x))
}

# the `by` levels are matched to the table columns by order of appearance. The
# cardx functions return logical levels as TRUE/FALSE, while the columns of the
# table are ordered as FALSE/TRUE.
.sort_logical_by_levels <- function(cards, data, by, percent) {
  if (percent %in% "column" || is_empty(by) || !is.logical(data$variables[[by]])) {
    return(cards)
  }

  is_true_level <- map_lgl(cards$group1_level, \(level) isTRUE(as.logical(level)))
  cards[order(is_true_level), ]
}
