#' Stratified gtsummary tables
#'
#' @description
#' Build a stratified gtsummary table. Any gtsummary table that accepts
#' a data frame as its first argument can be stratified.
#' - In `tbl_strata()`, the stratified or subset data frame is passed to the
#'   function in `.tbl_fun=`, e.g. `purrr::map(data, .tbl_fun)`.
#' - In `tbl_strata2()`, both the stratified data frame and the strata level
#'   are passed to `.tbl_fun=`, e.g. `purrr::map2(data, strata, .tbl_fun)`.
#'
#' Tables are created _independently_ within each stratum.
#' When merging, keep in mind that merging works best with **like tables**.
#' See [`tbl_merge()`] for details.
#'
#' @param data (`data.frame`, `survey.design`)\cr
#'   a data frame or survey object
#' @param .tbl_fun (`function`)
#'   A function or formula. If a _function_, it is used as is.
#'   If a formula, e.g. `~ .x %>% tbl_summary() %>% add_p()`, it is converted to a function.
#'   The stratified data frame is passed to this function.
#' @param ... Additional arguments passed on to the `.tbl_fun` function.
#' @param strata ([`tidy-select`][dplyr::dplyr_tidy_select])\cr
#'   character vector or tidy-selector of columns in data to stratify results by.
#'   Only _observed_ combinations are shown in results.
#' @param .sep (`string`)\cr
#'   when more than one stratifying variable is passed, this string is
#'   used to separate the levels in the spanning header. Default is `", "`
#' @param .combine_with (`string`)\cr
#'   One of `c("tbl_merge", "tbl_stack")`. Names the function
#'   used to combine the stratified tables.
#' @param .combine_args (named `list`)\cr
#'   named list of arguments that are passed to function specified in `.combine_with`
#' @param .header (`string`)\cr
#'   String indicating the headers that will be placed.
#'   Default is `"**{strata}**"` when `.combine_with = "tbl_merge"` and
#'   `"{strata}"` when `.combine_with = "tbl_stack"`. Items placed in
#'   curly brackets will be evaluated according to `glue::glue()` syntax.
#'
#'     - `strata` stratum levels
#'
#'     - `n` N within stratum
#'
#'     - `N` Overall N
#'
#'   The evaluated value of `.header` is also available within `tbl_strata2(.tbl_fun)`
#' @param .quiet `r lifecycle::badge("deprecated")`
#'
#' @section Column headers:
#'
#' With `.combine_with = "tbl_merge"`, each stratum's columns provide the
#' following fields to [`modify_header()`] and [`modify_spanning_header()`].
#'
#' - `{strata_levels}` gives the stratum levels joined with `.sep`.
#' - `{strata1_var}` and `{strata1_level}` give the first stratifying variable's
#'   name and level. Use `{strata2_var}` and `{strata2_level}` for the second
#'   variable, and so on in the order specified in `strata`.
#'
#' @section Tips:
#'
#' * `tbl_summary()`
#'
#'     * The number of digits continuous variables are rounded to is determined
#'     separately within each stratum of the data frame. Set the `digits=`
#'     argument to ensure continuous variables are rounded to the same number
#'     of decimal places.
#'
#'     * If some levels of a categorical variable are unobserved within a
#'     stratum, convert the variable to a factor to ensure all levels appear in
#'     each stratum's summary table.
#'
#'     * The summary type for variables (e.g. continuous vs categorical vs dichotomous)
#'     are determined separately within stratum. Use the `tbl_summary(type)`
#'     argument to assign a summary type consistent across all tables being combined.
#'
#'     * By default, a "missing" row appears when there are missing values only.
#'     Use the `tbl_summary(missing)` argument to ensure there is always/never
#'     a missing row for the combining of the tables.
#'
#' @author Daniel D. Sjoberg
#' @name tbl_strata
#'
#' @examplesIf (identical(Sys.getenv("NOT_CRAN"), "true") || identical(Sys.getenv("IN_PKGDOWN"), "true")) && gtsummary:::is_pkg_installed("broom")
#' # Example 1 ----------------------------------
#' trial |>
#'   select(age, grade, stage, trt) |>
#'   mutate(grade = paste("Grade", grade)) |>
#'   tbl_strata(
#'     strata = grade,
#'     .tbl_fun =
#'       ~ .x |>
#'         tbl_summary(by = trt, missing = "no") |>
#'         add_n(),
#'     .header = "**{strata}**, N = {n}"
#'   )
#'
#' # Example 2 ----------------------------------
#' trial |>
#'   select(grade, response) |>
#'   mutate(grade = paste("Grade", grade)) |>
#'   tbl_strata2(
#'     strata = grade,
#'     .tbl_fun =
#'       ~ .x %>%
#'         tbl_summary(
#'           label = list(response = .y),
#'           missing = "no",
#'           statistic = response ~ "{p}%"
#'         ) |>
#'         add_ci(pattern = "{stat} ({ci})") |>
#'         modify_header(stat_0 = "**Rate (95% CI)**") |>
#'         remove_footnote_header(stat_0),
#'     .combine_with = "tbl_stack",
#'     .combine_args = list(group_header = NULL)
#'   ) |>
#'   modify_caption("**Response Rate by Grade**")
NULL

#' @export
#' @rdname tbl_strata
tbl_strata <- function(data,
                       strata,
                       .tbl_fun,
                       ...,
                       .sep = ", ",
                       .combine_with = c("tbl_merge", "tbl_stack"),
                       .combine_args = NULL,
                       .header =
                         ifelse(.combine_with == "tbl_merge", "**{strata}**", "{strata}"),
                       .quiet = NULL) {
  set_cli_abort_call()

  # deprecations ---------------------------------------------------------------
  if (!missing(.quiet)) {
    lifecycle::deprecate_stop(
      when = "2.0.0",
      what = "gtsummary::tbl_strata(.quiet)",
      details = "Argument has been ignored."
    )
  }

  # process inputs -------------------------------------------------------------
  check_class(data, c("data.frame", "survey.design"))
  .combine_with <- match.arg(.combine_with)

  # run `tbl_strata()``
  tbl_strata_internal(
    data = data,
    strata = {{ strata }},
    .tbl_fun = .tbl_fun,
    ...,
    .sep = .sep,
    .combine_with = .combine_with,
    .combine_args = .combine_args,
    .header = .header,
    .parent_fun = "tbl_strata"
  )
}

#' @export
#' @rdname tbl_strata
tbl_strata2 <- function(data,
                        strata,
                        .tbl_fun,
                        ...,
                        .sep = ", ",
                        .combine_with = c("tbl_merge", "tbl_stack"),
                        .combine_args = NULL,
                        .header =
                          ifelse(.combine_with == "tbl_merge", "**{strata}**", "{strata}"),
                        .quiet = TRUE) {
  set_cli_abort_call()

  # deprecations ---------------------------------------------------------------
  if (!missing(.quiet)) {
    lifecycle::deprecate_stop(
      when = "2.0.0",
      what = "gtsummary::tbl_strata(.quiet)",
      details = "Argument has been ignored."
    )
  }

  # process inputs -------------------------------------------------------------
  check_class(data, c("data.frame", "survey.design"))
  .combine_with <- match.arg(.combine_with)

  # run `tbl_strata()``
  tbl_strata_internal(
    data = data,
    strata = {{ strata }},
    .tbl_fun = .tbl_fun,
    ...,
    .sep = .sep,
    .combine_with = .combine_with,
    .combine_args = .combine_args,
    .header = .header,
    .parent_fun = "tbl_strata2"
  )
}

tbl_strata_internal <- function(data,
                                strata,
                                .tbl_fun,
                                ...,
                                .sep = ", ",
                                .combine_with = c("tbl_merge", "tbl_stack"),
                                .combine_args = NULL,
                                .header = NULL,
                                .parent_fun) {
  check_string(.header)


  # selecting stratum ----------------------------------------------------------
  cards::process_selectors(
    data = as.data.frame(data),
    strata = {{ strata }}
  )

  new_strata_names <-
    as.list(strata) %>%
    set_names(paste0("strata_", seq_len(length(strata))))

  # per-stratum stats made available to the `.header` glue string
  # (`{n}`, `{N}`, `{p}`, and for survey objects the unweighted variants),
  # keyed by the combined `strata` label
  df_header_stats <- strata_header_stats(data, strata, .sep)

  # nesting data and building tbl objects --------------------------------------
  df_tbls <-
    nest_df_and_svy(data, strata) %>%
    dplyr::arrange(!!!syms(strata)) %>%
    dplyr::rename(!!!syms(new_strata_names)) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      strata = paste(!!!syms(names(new_strata_names)), sep = .sep)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(df_header_stats, by = "strata") %>%
    dplyr::mutate(
      header = glue::glue(.header),
      tbl =
        switch(.parent_fun,
               "tbl_strata" = map(.data$data, .tbl_fun, ...),
               "tbl_strata2" = map2(.data$data, .data$header, .tbl_fun, ...)
        )
    )
  # add the column to be used for the tbl_id
  df_tbls$tbl_id <-
    df_tbls[names(new_strata_names)] |>
    dplyr::mutate(
      across(
        everything(),
        .fns = ~ paste(new_strata_names[[dplyr::cur_column()]], cli::cli_format(.x), sep = "=")
      ),
      strata = paste(!!!syms(names(new_strata_names)), sep = ",")
    ) |>
    dplyr::pull("strata")



  # combining tbls -------------------------------------------------------------
  .combine_args <-
    # default arguments
    switch(.combine_with,
           "tbl_merge" = list(tab_spanner = df_tbls$header),
           "tbl_stack" = list(group_header = df_tbls$header)
    ) %>%
    # update with user-passed arguments
    utils::modifyList(val = .combine_args %||% list())

  if (.combine_with == "tbl_merge") {
    tbl <- inject(tbl_merge(tbls = df_tbls$tbl, tbl_ids = df_tbls$tbl_id, !!!.combine_args))
    tbl$table_styling$header <- .tbl_strata_add_header_stats(
      tbl$table_styling$header, df_tbls, new_strata_names, .combine_args[["merge_vars"]]
    )
  } else if (.combine_with == "tbl_stack") {
    tbl <- inject(tbl_stack(tbls = df_tbls$tbl, tbl_ids = df_tbls$tbl_id, !!!.combine_args, tbl_id_lbls = df_tbls$strata))
  }

  # return tbl -----------------------------------------------------------------
  tbl$df_strata <- df_tbls %>% dplyr::select(starts_with("strata_"), "header")
  class(tbl) <- c("tbl_strata", .combine_with, "gtsummary")
  tbl
}

.tbl_strata_add_header_stats <- function(header, df_tbls, strata_names, merge_vars) {
  merge_vars <- .tbl_merge_vars(df_tbls$tbl, merge_vars)
  stratum_columns <- map(seq_len(nrow(df_tbls)), function(i) {
    columns <- setdiff(names(df_tbls$tbl[[i]]$table_body), merge_vars)
    paste0(columns, "_", i, recycle0 = TRUE)
  })

  column_index <- match(header$column, unlist(stratum_columns, use.names = FALSE))
  strata_index <- rep(seq_along(stratum_columns), lengths(stratum_columns))[column_index]
  header$modify_stat_strata_levels <- df_tbls$strata[strata_index]

  for (i in seq_along(strata_names)) {
    level <- as.character(df_tbls[[names(strata_names)[i]]])
    header[[paste0("modify_stat_strata", i, "_level")]] <- level[strata_index]
    header[[paste0("modify_stat_strata", i, "_var")]] <- rep(strata_names[[i]], nrow(df_tbls))[strata_index]
  }

  header
}
nest_df_and_svy <- function(data, strata) {
  # if data frame, return nested tibble
  if (is.data.frame(data)) {
    return(tidyr::nest(data, data = -all_of(.env$strata)))
  }

  if (length(strata) > 1) {
    cli::cli_abort(
      "Survey objects can only be stratified by a single variable.",
      call = get_cli_abort_call()
    )
  }

  # if survey object, construct a nested tibble
  dplyr::tibble(strata_var = getElement(data, "variables") |> getElement(strata) |> unique()) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      data = data[data$variables[[.env$strata]] %in% .data$strata_var, ] %>% list()
    ) %>%
    dplyr::ungroup() %>%
    set_names(c(strata, "data"))
}

#' Per-stratum statistics for the `.header` glue string
#'
#' Returns a tibble keyed by the combined `strata` label with the counts made
#' available to `glue::glue(.header)`: `n` (within-stratum N), `N` (overall N),
#' and `p` (`n / N`). For survey objects, `n`/`N`/`p` are the weighted counts
#' (via [survey::svytable()], rounded) and the unweighted counts are returned as
#' `n_unweighted`/`N_unweighted`/`p_unweighted`.
#'
#' @param data a data frame or survey object
#' @param strata character vector of stratifying variable names
#' @param .sep separator used to build the combined `strata` label
#' @noRd
#' @keywords internal
strata_header_stats <- function(data, strata, .sep) {
  if (!is_survey(data)) {
    return(.strata_counts(as.data.frame(data), strata, .sep))
  }

  # survey object: weighted counts via svytable, plus unweighted counts
  df_unweighted <-
    .strata_counts(data$variables, strata, .sep) %>%
    dplyr::rename(n_unweighted = "n", N_unweighted = "N", p_unweighted = "p")

  data$variables <-
    data$variables %>%
    dplyr::mutate(strata = paste(!!!syms(strata), sep = .sep))
  df_weighted <-
    survey::svytable(stats::reformulate("strata"), data, round = TRUE) %>%
    dplyr::as_tibble() %>%
    set_names("strata", "n") %>%
    dplyr::mutate(N = sum(.data$n), p = .data$n / .data$N)

  dplyr::left_join(df_unweighted, df_weighted, by = "strata")
}

# unweighted per-stratum counts keyed by the combined `strata` label
.strata_counts <- function(data, strata, .sep) {
  data %>%
    dplyr::mutate(strata = paste(!!!syms(strata), sep = .sep)) %>%
    dplyr::count(.data$strata, .drop = FALSE) %>%
    dplyr::arrange(.data$strata) %>%
    dplyr::mutate(N = sum(.data$n), p = .data$n / .data$N)
}
