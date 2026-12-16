skip_on_cran()

test_that("tbl_strata works with standard use", {
  # one stratifier ----
  expect_silent(
    tbl <- trial |>
      select(grade, response, stage, trt) |>
      mutate(grade = paste("Grade", grade)) |>
      tbl_strata(
        strata = grade,
        .tbl_fun = ~ .x |>
          tbl_summary(by = trt) |>
          add_p()
      )
  )

  # check the tbl_ids are correct
  expect_equal(
    names(tbl$tbls),
    c('grade=\"Grade I\"', 'grade=\"Grade II\"', 'grade=\"Grade III\"')
  )

  # df_strata correct
  expect_equal(nrow(tbl$df_strata), 3)
  expect_equal(names(tbl$df_strata), c("strata_1", "header"))

  # correct subtables
  expect_equal(length(tbl$tbls), 3)

  # two stratifiers ----
  expect_silent(
    tbl <- trial |>
      select(age, grade, stage, trt) |>
      mutate(
        grade = paste("Grade", grade),
        stage = paste("Stage", stage)
      ) |>
      tbl_strata(
        strata = c(grade, stage),
        .tbl_fun = ~ .x |>
          tbl_summary(by = trt) |>
          add_p(test = all_continuous() ~ "t.test")
      ) |>
      suppressMessages()
  )

  # df_strata correct
  expect_equal(nrow(tbl$df_strata), 12)
  expect_equal(names(tbl$df_strata), c("strata_1", "strata_2", "header"))

  # correct subtables
  expect_equal(length(tbl$tbls), 12)
})

test_that("tbl_strata(.sep) works as expected", {
  # default .sep
  tbl <- trial |>
    select(age, grade, stage, trt) |>
    mutate(
      grade = paste("Grade", grade),
      stage = paste("Stage", stage)
    ) |>
    tbl_strata(
      strata = c(grade, stage),
      .tbl_fun = ~ .x |>
        tbl_summary(by = trt) |>
        add_p(test = all_continuous() ~ "t.test")
    )

  expect_true(all(grepl(", ", tbl$df_strata$header)))

  # custom .sep
  tbl <- trial |>
    select(age, grade, stage, trt) |>
    mutate(
      grade = paste("Grade", grade),
      stage = paste("Stage", stage)
    ) |>
    tbl_strata(
      strata = c(grade, stage),
      .tbl_fun = ~ .x |>
        tbl_summary(by = trt) |>
        add_p(test = all_continuous() ~ "t.test"),
      .sep = "--"
    )

  expect_true(all(grepl("--", tbl$df_strata$header)))
})

test_that("tbl_strata(.combine_with) works as expected", {
  # non-default .combine_with (tbl_stack)
  expect_message(
    tbl <- trial |>
      select(grade, stage, trt) |>
      mutate(grade = paste("Grade", grade)) |>
      tbl_strata(
        strata = grade,
        .tbl_fun =
          ~ .x |>
          tbl_summary(by = trt) |>
          add_p(),
        .combine_with = "tbl_stack"
      )
  )

  # check the `tbl_id1_lbl` column is present
  expect_true("tbl_id1_lbl" %in% names(tbl$table_body))
  expect_setequal(tbl$table_body$tbl_id1_lbl, paste("Grade", trial$grade))

  # df_strata correct
  expect_equal(nrow(tbl$df_strata), 3)
  expect_equal(names(tbl$df_strata), c("strata_1", "header"))

  # correct subtables
  expect_equal(length(tbl$tbls), 3)
  expect_true("groupname_col" %in% names(tbl$table_body))
  expect_true(all(c("Grade I", "Grade II", "Grade III") %in% tbl$table_body$groupname_col))
})

test_that("tbl_strata(.header) works as expected", {
  # default .header
  tbl <- trial |>
    select(age, grade, stage, trt) |>
    mutate(
      grade = paste("Grade", grade),
      stage = paste("Stage", stage)
    ) |>
    tbl_strata(
      strata = c(grade, stage),
      .tbl_fun = ~ .x |>
        tbl_summary(by = trt) |>
        add_p(test = all_continuous() ~ "t.test")
    )

  expect_true(all(grepl("\\*\\*Grade .* Stage .*\\*\\*", tbl$df_strata$header)))

  # custom .header
  tbl <- trial |>
    select(age, grade, stage, trt) |>
    mutate(
      grade = paste("Grade", grade),
      stage = paste("Stage", stage)
    ) |>
    tbl_strata(
      strata = c(grade, stage),
      .tbl_fun = ~ .x |>
        tbl_summary(by = trt) |>
        add_p(test = all_continuous() ~ "t.test"),
      .header = "_{strata}_"
    )

  expect_true(all(grepl("_Grade .* Stage .*_", tbl$df_strata$header)))

  # custom .header with .combine_with = "tbl_stack"
  expect_message(
    tbl <- trial |>
      select(grade, stage, trt) |>
      mutate(grade = paste("Grade", grade)) |>
      tbl_strata(
        strata = grade,
        .tbl_fun =
          ~ .x |>
          tbl_summary(by = trt) |>
          add_p(),
        .combine_with = "tbl_stack",
        .header = "_{strata}_"
      )
  )

  expect_true(all(grepl("_Grade .*_", tbl$df_strata$header)))
  expect_true(all(grepl("_Grade .*_", tbl$table_body$groupname_col)))
})

test_that("tbl_strata(.header) exposes {n}, {N}, and {p} stats", {
  df <- trial |>
    select(grade, age, trt) |>
    mutate(grade = paste("Grade", grade))

  # expected within-stratum counts and overall N
  n_by_grade <- as.integer(table(df$grade))
  N_total <- nrow(df)

  tbl <- df |>
    tbl_strata(
      strata = grade,
      .tbl_fun = ~ .x |> tbl_summary(by = trt, include = age),
      .header = "{strata}: n={n}, N={N}, p={style_percent(p)}"
    )

  expect_equal(
    tbl$df_strata$header,
    glue::glue(
      "{lvl}: n={n}, N={N}, p={p}",
      lvl = sort(unique(df$grade)),
      n = n_by_grade,
      N = N_total,
      p = style_percent(n_by_grade / N_total)
    ) |>
      as.character()
  )
})

test_that("tbl_strata(.combine_with) works as expected", {
  # non-default .combine_with (tbl_stack)
  expect_message(
    tbl <- trial |>
      select(grade, stage, trt) |>
      mutate(grade = paste("Grade", grade)) |>
      tbl_strata(
        strata = grade,
        .tbl_fun =
          ~ .x |>
          tbl_summary(by = trt) |>
          add_p(),
        .combine_with = "tbl_stack"
      )
  )

  # df_strata correct
  expect_equal(nrow(tbl$df_strata), 3)
  expect_equal(names(tbl$df_strata), c("strata_1", "header"))

  # correct subtables
  expect_equal(length(tbl$tbls), 3)
  expect_true("groupname_col" %in% names(tbl$table_body))
  expect_true(all(c("Grade I", "Grade II", "Grade III") %in% tbl$table_body$groupname_col))
})


test_that("tbl_strata(.combine_args) works as expected", {
  expect_silent(
    tbl <- trial |>
      select(grade, stage, trt) |>
      tbl_strata(
        strata = trt,
        .tbl_fun =
          ~ .x |>
          tbl_summary(),
        .combine_args = list(tab_spanner = FALSE)
      )
  )

  # no spanning header added
  expect_true(tbl$table_styling$spanning_header$spanning_header |> is_empty())
})

test_that("tbl_strata2 works with standard use", {
  expect_silent(
    tbl <- trial |>
      select(grade, response) |>
      tbl_strata2(
        strata = grade,
        .tbl_fun =
          ~ .x |>
          tbl_summary(
            include = response,
            label = list(response = .y),
            missing = "no"
          )
      )
  )

  # df_strata correct
  expect_equal(nrow(tbl$df_strata), 3)
  expect_equal(names(tbl$df_strata), c("strata_1", "header"))

  # correct subtables
  expect_equal(length(tbl$tbls), 3)
})

test_that("tbl_strata works with survey objects", {
  skip_if_pkg_not_installed("survey")

  svy_obj <- survey::svydesign(~1, data = trial, weights = ~1)

  expect_silent(
    svy_obj |>
      tbl_strata(
        strata = grade,
        ~ tbl_svysummary(.x, by = trt, include = c(stage, trt), percent = "cell")
      )
  )

  # error when multiple strata variables selected
  expect_error(
    svy_obj |>
      tbl_strata(
        strata = c(grade, trt),
        ~ tbl_svysummary(.x, by = trt, include = c(stage, trt), percent = "cell")
      )
  )
})

test_that("tbl_strata(.header) exposes survey weighted/unweighted stats", {
  skip_if_pkg_not_installed("survey")

  df <- trial |>
    dplyr::filter(!is.na(grade)) |>
    mutate(grade = paste("Grade", grade))
  svy_obj <- survey::svydesign(~1, data = df, weights = ~1)

  # with weights = 1, weighted counts equal unweighted counts
  n_by_grade <- as.integer(table(df$grade))
  N_total <- nrow(df)

  tbl <- svy_obj |>
    tbl_strata(
      strata = grade,
      .tbl_fun = ~ tbl_svysummary(.x, by = trt, include = stage),
      .header = "{strata}: n={n}, N={N}, n_uw={n_unweighted}, N_uw={N_unweighted}"
    )

  expect_equal(
    tbl$df_strata$header,
    glue::glue(
      "{lvl}: n={n}, N={N}, n_uw={n}, N_uw={N}",
      lvl = sort(unique(df$grade)),
      n = n_by_grade,
      N = N_total
    ) |>
      as.character()
  )
})

test_that("both stratified table functions save counts for observed combinations", {
  df <- data.frame(
    g1 = c("a", "b", "b", "b", NA),
    g2 = factor(c("x", "x", "x", "y", "x"), levels = c("x", "y", "unused")),
    value = seq_len(5L)
  )
  merged <- tbl_strata(df, c(g1, g2), ~ tbl_summary(.x, type = value ~ "continuous"))
  stacked <- tbl_strata2(
    df, c(g1, g2),
    ~ tbl_summary(.x, type = value ~ "continuous"),
    .combine_with = "tbl_stack",
    .combine_args = list(quiet = TRUE)
  )

  ard <- merged$cards$tbl_strata
  expect_s3_class(ard, "card")
  expect_equal(ard, stacked$cards$tbl_strata)
  expect_equal(ard$group1, rep("g1", 4L))
  expect_equal(unlist(ard$group1_level), c("a", "b", "b", NA))
  expect_equal(ard$variable, rep("g2", 4L))
  expect_equal(as.character(unlist(ard$variable_level)), c("x", "x", "y", "x"))
  expect_equal(ard$stat_name, rep("n", 4L))
  expect_equal(unlist(ard$stat), c(1L, 2L, 1L, 1L))
})

test_that("stratum cards record weighted and unweighted survey counts", {
  skip_if_pkg_not_installed("survey")

  df <- data.frame(group = c("a", "a", "b"), weight = c(2, 3, 7), value = 1:3)
  design <- survey::svydesign(~1, weights = ~weight, data = df)
  result <- tbl_strata(design, group, ~ tbl_svysummary(.x, include = value, type = value ~ "continuous"))
  ard <- result$cards$tbl_strata

  expect_s3_class(ard, "card")
  expect_equal(unlist(ard$variable_level[ard$stat_name == "n"]), c("a", "b"))
  expect_equal(unlist(ard$stat[ard$stat_name == "n"]), c(5, 7))
  expect_equal(unlist(ard$stat[ard$stat_name == "n_unweighted"]), c(2L, 1L))
})
