skip_on_cran()
skip_if_pkg_not_installed(c("survey", "withr"))
skip_if_pkg_not_installed("broom", ref = "cardx")

svy_trial <- survey::svydesign(~1, data = trial, weights = ~1)

test_that("add_ci(method) with no `by`", {
  svy_trial2 <- svy_trial
  svy_trial2$variables <-
    svy_trial2$variables |>
    dplyr::mutate(
      age_svymean = age,
      age_svymedian.mean = age,
      age_svymedian.beta = age,
      age_svymedian.xlogit = age,
      age_svymedian.asin = age,
      age_svymedian.score = age,

      response_svyprop.logit = response,
      grade_svyprop.logit = grade,
      grade_svyprop.likelihood = grade,
      grade_svyprop.asin = grade,
      grade_svyprop.beta = grade,
      grade_svyprop.mean = grade,
      grade_svyprop.xlogit = grade
    )

  # create a tbl with all the methods present
  expect_silent(
    tbl <-
      svy_trial2 %>%
      tbl_svysummary(
        include = c(starts_with("response_"), starts_with("grade_"), starts_with("age_")),
        missing = "no",
        label = imap(svy_trial2$variables, ~.y),
        statistic = list(all_continuous() ~ "{mean}", all_categorical() ~ "{p}%")
      ) |>
      add_ci(
        method = list(
          ends_with("svyprop.logit") ~ "svyprop.logit",
          ends_with("svyprop.likelihood") ~ "svyprop.likelihood",
          ends_with("svyprop.asin") ~ "svyprop.asin",
          ends_with("svyprop.beta") ~ "svyprop.beta",
          ends_with("svyprop.mean") ~ "svyprop.mean",
          ends_with("svyprop.xlogit") ~ "svyprop.xlogit",
          ends_with("svymean") ~ "svymean",
          ends_with("svymedian.mean") ~ "svymedian.mean",
          ends_with("svymedian.beta") ~ "svymedian.beta",
          ends_with("svymedian.xlogit") ~ "svymedian.xlogit",
          ends_with("svymedian.asin") ~ "svymedian.asin",
          ends_with("svymedian.score") ~ "svymedian.score"
        ),
        style_fun =
          list(all_continuous() ~ label_style_sigfig(digits = 4),
               all_categorical() ~ label_style_sigfig(digits = 4, scale = 100))
      )
  )

  # check svymean results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymean") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymean") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.mean results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.mean") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymedian.mean") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )


  # check svymedian.beta results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.beta") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymedian.beta") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.xlogit results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.xlogit") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymedian.xlogit") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.asin results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.asin") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymedian.asin") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.score results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.score") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymedian.score") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.logit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "response_svyprop.logit") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = response, value = ~1, method = "logit") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.logit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.logit", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "logit") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.likelihood
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.likelihood", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "likelihood") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.asin
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.asin", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "asin") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.beta
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.beta", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "beta") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.mean
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.mean", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "mean") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.xlogit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.xlogit", label == "I") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_categorical_ci(svy_trial, variables = grade, value = ~"I", method = "xlogit") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )
})

test_that("add_ci(method) with `by`", {
  svy_trial2 <- svy_trial
  svy_trial2$variables <-
    svy_trial2$variables |>
    dplyr::mutate(
      age_svymean = age,
      age_svymedian.mean = age,
      age_svymedian.beta = age,
      age_svymedian.xlogit = age,
      age_svymedian.asin = age,
      age_svymedian.score = age,

      response_svyprop.logit = response,
      grade_svyprop.logit = grade,
      grade_svyprop.likelihood = grade,
      grade_svyprop.asin = grade,
      grade_svyprop.beta = grade,
      grade_svyprop.mean = grade,
      grade_svyprop.xlogit = grade
    )

  # create a tbl with all the methods present
  expect_silent(
    tbl <-
      svy_trial2 %>%
      tbl_svysummary(
        by = trt,
        include = c(starts_with("response_"), starts_with("grade_"), starts_with("age_")),
        missing = "no",
        label = imap(svy_trial2$variables, ~.y),
        statistic = list(all_continuous() ~ "{mean}", all_categorical() ~ "{p}%")
      ) |>
      add_ci(
        method = list(
          ends_with("svyprop.logit") ~ "svyprop.logit",
          ends_with("svyprop.likelihood") ~ "svyprop.likelihood",
          ends_with("svyprop.asin") ~ "svyprop.asin",
          ends_with("svyprop.beta") ~ "svyprop.beta",
          ends_with("svyprop.mean") ~ "svyprop.mean",
          ends_with("svyprop.xlogit") ~ "svyprop.xlogit",
          ends_with("svymean") ~ "svymean",
          ends_with("svymedian.mean") ~ "svymedian.mean",
          ends_with("svymedian.beta") ~ "svymedian.beta",
          ends_with("svymedian.xlogit") ~ "svymedian.xlogit",
          ends_with("svymedian.asin") ~ "svymedian.asin",
          ends_with("svymedian.score") ~ "svymedian.score"
        ),
        style_fun =
          list(all_continuous() ~ label_style_sigfig(digits = 4),
               all_categorical() ~ label_style_sigfig(digits = 4, scale = 100))
      )
  )

  # check svymean results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymean") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymean") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.mean results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.mean") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymedian.mean") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )


  # check svymedian.beta results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.beta") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymedian.beta") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.xlogit results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.xlogit") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymedian.xlogit") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.asin results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.asin") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymedian.asin") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svymedian.score results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age_svymedian.score") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_continuous_ci(svy_trial, variables = age, by = trt, method = "svymedian.score") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.logit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "response_svyprop.logit") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = response, by = trt, value = ~1, method = "logit") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.logit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.logit", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "logit") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.likelihood
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.likelihood", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "likelihood") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.asin
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.asin", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "asin") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.beta
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.beta", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "beta") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.mean
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.mean", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "mean") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )

  # check svyprop.xlogit
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "grade_svyprop.xlogit", label == "I") |>
      dplyr::pull(ci_stat_1),
    cardx::ard_categorical_ci(svy_trial, variables = grade, by = trt, value = ~"I", method = "xlogit") |>
      dplyr::filter(group1_level %in% "Drug A") |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), \(x) style_sigfig(x, digits = 4, scale = 100) %>% paste0("%"), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )
})

test_that("add_ci(method) after `add_overall()`", {
  # create a tbl with all the methods present
  expect_snapshot(
    svy_trial |>
      tbl_svysummary(
        by = trt,
        include = c(age, grade),
        missing = "no",
        statistic = list(all_continuous() ~ "{mean}", all_categorical() ~ "{p}%")
      ) |>
      add_overall() |>
      add_ci() |>
      as.data.frame(col_label = FALSE) |>
      dplyr::select(-all_stat_cols())
  )
})



test_that("add_ci(include)", {
  expect_snapshot(
    tbl_svysummary(
      svy_trial,
      include = c(age, grade),
      by = trt,
      missing = "no"
    ) |>
      add_overall() |>
      add_ci(include = age)  |>
      as.data.frame(col_label = FALSE) |>
      dplyr::select(-all_stat_cols())
  )
})

test_that("add_ci(statistic)", {
  expect_snapshot(
    tbl_svysummary(
      svy_trial,
      include = c(age, grade),
      missing = "no"
    ) |>
      add_ci(
        statistic = list(all_continuous() ~ "{conf.low} - {conf.high}",
                         all_categorical() ~ "{conf.low}% - {conf.high}%")
      ) |>
      as.data.frame()
  )
})

test_that("add_ci(conf.level)", {
  # create a tbl with all the methods present
  expect_silent(
    tbl <-
      svy_trial %>%
      tbl_svysummary(
        include = age,
        missing = "no",
        statistic = list(all_continuous() ~ "{mean}", all_categorical() ~ "{p}%")
      ) |>
      add_ci(conf.level = 0.80, style_fun = ~label_style_sigfig(digits = 4))
  )

  # check svymean results
  expect_equal(
    tbl$table_body |>
      dplyr::filter(variable == "age") |>
      dplyr::pull(ci_stat_0),
    cardx::ard_continuous_ci(svy_trial, variables = age, method = "svymean", conf.level = 0.80) |>
      dplyr::mutate(
        fmt_fun = map2(
          fmt_fun, stat_name,
          ~ ifelse(.y %in% c("conf.low", "conf.high"), label_style_sigfig(digits = 4), .x)
        )
      ) |>
      cards::apply_fmt_fun() |>
      cards::get_ard_statistics(.column = "stat_fmt") |>
      glue_data("{conf.low}, {conf.high}")
  )
})

test_that("add_ci(pattern)", {
  expect_snapshot(
    tbl_svysummary(
      svy_trial,
      include = c(age, grade),
      missing = "no",
      statistic = list(age = "{mean}")
    ) |>
      add_ci(
        include = age,
        pattern = "{stat} [{ci}]"
      ) |>
      as.data.frame()
  )
})


test_that("add_ci(pattern) messaging", {
  expect_snapshot(
    error = TRUE,
    tbl_svysummary(
      svy_trial,
      include = age,
      missing = "no",
      statistic = list(age = "{mean}")
    ) |>
      add_ci(pattern = "{not_a_stat} [{ci}]")
  )

  expect_snapshot(
    error = TRUE,
    tbl_svysummary(
      svy_trial,
      include = age,
      missing = "no",
      statistic = list(age = "{mean}")
    ) |>
      add_ci(pattern = "{ci}")
  )
})

test_that("add_ci(method) messaging", {
  expect_snapshot(
    error = TRUE,
    tbl_svysummary(
      svy_trial,
      include = age,
      missing = "no",
      statistic = list(age = "{mean}")
    ) |>
      add_ci(method = list(age = "xxxxxxxxxx"))
  )

  expect_snapshot(
    error = TRUE,
    tbl_svysummary(
      svy_trial,
      include = grade
    ) |>
      add_ci(method = list(grade = "svymean"))
  )
})

test_that("add_ci() correctly handles dichotomous variables", {
  expect_silent(
    tbl <-
    tbl_svysummary(
      svy_trial,
      include = c(response, grade),
      value = list(response = 0, grade = "III"),
      missing = "no"
    ) |>
      add_ci()
  )
  expect_snapshot(as.data.frame(tbl))

  expect_equal(
    tbl$inputs$value |> lapply(as.character),
    tbl$cards$add_ci[c("variable", "variable_level")] |> unique() |> deframe() |> lapply(as.character)
  )
})

# design with missing values in the summary variable, and in the `by` variable
svy_api <- local({
  data(api, package = "survey", envir = environment())
  apiclus1$stype_na <- replace(apiclus1$stype, c(3, 40, 90, 120), NA)
  apiclus1$both_na <- replace(apiclus1$both, c(5, 41, 100), NA)
  apiclus1$both_lgl <- apiclus1$both == "Yes"
  apiclus1$stype_unobs <- factor(apiclus1$stype, levels = c("E", "H", "M", "Unobserved"))
  survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
})

# extract the CI ARD as one row per interval
tidy_ci_ard <- function(tbl) {
  ard <- tbl$cards$add_ci
  if (!"group1_level" %in% names(ard)) ard$group1_level <- list(NULL)

  ard |>
    dplyr::filter(.data$stat_name %in% c("estimate", "conf.low", "conf.high")) |>
    dplyr::mutate(
      by_level = map_chr(.data$group1_level, \(x) as.character(x %||% NA)),
      level = map_chr(.data$variable_level, as.character),
      stat = map_dbl(.data$stat, as.numeric)
    ) |>
    as.data.frame() |>
    dplyr::select("by_level", "level", "stat_name", "stat") |>
    tidyr::pivot_wider(names_from = "stat_name", values_from = "stat")
}

# CI calculated directly with the survey package
survey_ci <- function(formula, design, ...) {
  res <- survey::svyciprop(formula, design = design, ...)
  c(as.numeric(res), as.numeric(attr(res, "ci")))
}

test_that("add_ci() with tbl_svysummary(percent = 'row') matches survey::svyciprop()", {
  df <- survey::degf(svy_api)

  # the domains are subsets of the design, and rows with missing `stype_na` are in no domain
  for (method in c("logit", "likelihood", "asin", "beta", "mean", "xlogit")) {
    expect_message(
      tbl <-
        tbl_svysummary(svy_api, by = both, include = stype_na, percent = "row") |>
        add_ci(method = everything() ~ paste0("svyprop.", method)),
      NA
    )
    ard <- tidy_ci_ard(tbl)
    expect_equal(nrow(ard), 6L)

    for (i in seq_len(nrow(ard))) {
      design <- svy_api
      design$variables$outcome <- design$variables$both == ard$by_level[i]
      design <- subset(design, stype_na == ard$level[i])
      expect_equal(
        c(ard$estimate[i], ard$conf.low[i], ard$conf.high[i]),
        survey_ci(~outcome, design, method = method, df = df)
      )
    }
  }

  # passing the df and conf.level
  ard <-
    tbl_svysummary(svy_api, by = both, include = stype, percent = "row") |>
    add_ci(df = 5, conf.level = 0.8) |>
    tidy_ci_ard()
  expect_equal(
    ard[ard$by_level == "Yes" & ard$level == "M", c("estimate", "conf.low", "conf.high")] |> unlist() |> unname(),
    survey_ci(~ I(both == "Yes"), subset(svy_api, stype == "M"), df = 5, level = 0.8)
  )
})

test_that("add_ci() with tbl_svysummary(percent = 'cell') matches survey::svyciprop()", {
  df <- survey::degf(svy_api)

  # the denominator are rows with non-missing values in both variables
  for (method in c("logit", "likelihood", "asin", "beta", "mean", "xlogit")) {
    ard <-
      suppressMessages(tbl_svysummary(svy_api, by = both_na, include = stype_na, percent = "cell")) |>
      add_ci(method = everything() ~ paste0("svyprop.", method)) |>
      tidy_ci_ard()
    expect_equal(nrow(ard), 6L)
    expect_equal(sum(ard$estimate), 1)

    for (i in seq_len(nrow(ard))) {
      design <- svy_api
      design$variables$outcome <-
        design$variables$both_na == ard$by_level[i] & design$variables$stype_na == ard$level[i]
      design <- subset(design, !is.na(both_na) & !is.na(stype_na))
      expect_equal(
        c(ard$estimate[i], ard$conf.low[i], ard$conf.high[i]),
        survey_ci(~outcome, design, method = method, df = df),
        # the primary design used for the df has had the missing `both_na` rows removed
        tolerance = 1e-6
      )
    }
  }
})

test_that("add_ci() estimates match the percentages in tbl_svysummary(percent)", {
  for (percent in c("column", "row", "cell")) {
    tbl <-
      suppressMessages(tbl_svysummary(svy_api, by = both_na, include = stype_na, percent = percent)) |>
      add_overall() |>
      add_ci()

    df_p <-
      dplyr::bind_rows(
        tbl$cards$tbl_svysummary |> dplyr::filter(.data$variable %in% "stype_na"),
        tbl$cards$add_overall |> dplyr::filter(.data$variable %in% "stype_na")
      ) |>
      dplyr::filter(.data$context %in% "categorical", .data$stat_name %in% "p") |>
      dplyr::mutate(
        by_level = map_chr(.data$group1_level, \(x) as.character(x %||% NA)),
        level = map_chr(.data$variable_level, as.character),
        p = map_dbl(.data$stat, as.numeric)
      ) |>
      as.data.frame() |>
      dplyr::select("by_level", "level", "p")

    df_both <- dplyr::left_join(df_p, tidy_ci_ard(tbl), by = c("by_level", "level"))
    expect_equal(nrow(df_both), 9L)
    expect_equal(df_both$estimate, df_both$p)
  }
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) and dichotomous variables", {
  for (percent in c("row", "cell")) {
    tbl <-
      tbl_svysummary(svy_api, by = both, include = stype, value = stype ~ "M", percent = percent) |>
      add_ci()
    ard <- tidy_ci_ard(tbl)
    expect_equal(ard$level, c("M", "M"))

    expect_equal(
      ard[ard$by_level == "Yes", c("estimate", "conf.low", "conf.high")] |> unlist() |> unname(),
      switch(percent,
        "row" = survey_ci(~ I(both == "Yes"), subset(svy_api, stype == "M"), df = survey::degf(svy_api)),
        "cell" = survey_ci(~ I(both == "Yes" & stype == "M"), svy_api)
      )
    )
    expect_equal(nrow(tbl$table_body), 1L)
  }
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) and calibrated design with missing values", {
  # subsetting a calibrated design keeps the excluded rows with a weight of zero
  svy_cal <-
    survey::calibrate(
      survey::svydesign(id = ~1, weights = ~pw, data = svy_api$variables),
      formula = ~stype,
      population = c(`(Intercept)` = 6194, stypeH = 755, stypeM = 1018)
    )
  svy_cal_by <- subset(svy_cal, !is.na(both_na))
  svy_cal_by$variables$both_yes <- svy_cal_by$variables$both_na %in% "Yes"
  svy_cal_by$variables$both_yes_stype_m <-
    svy_cal_by$variables$both_na %in% "Yes" & svy_cal_by$variables$stype_na %in% "M"

  for (percent in c("row", "cell")) {
    ard <-
      suppressMessages(tbl_svysummary(svy_cal, by = both_na, include = stype_na, percent = percent)) |>
      add_ci(method = everything() ~ "svyprop.mean") |>
      tidy_ci_ard()

    expect_equal(
      ard[ard$by_level == "Yes" & ard$level == "M", c("estimate", "conf.low", "conf.high")] |> unlist() |> unname(),
      switch(percent,
        "row" =
          survey_ci(~both_yes, subset(svy_cal_by, stype_na == "M"), method = "mean", df = survey::degf(svy_cal_by)),
        "cell" =
          survey_ci(~both_yes_stype_m, subset(svy_cal_by, !is.na(stype_na)), method = "mean", df = survey::degf(svy_cal_by))
      )
    )
  }
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) and overall column", {
  expect_snapshot(
    tbl_svysummary(svy_api, by = both, include = stype, percent = "row") |>
      add_overall() |>
      add_ci() |>
      as.data.frame(col_label = FALSE)
  )
  expect_snapshot(
    tbl_svysummary(svy_api, by = both, include = stype, percent = "cell") |>
      add_overall() |>
      add_ci() |>
      as.data.frame(col_label = FALSE)
  )

  # the overall column can also be added after the CI
  expect_equal(
    tbl_svysummary(svy_api, by = both, include = stype, percent = "cell") |>
      add_ci() |>
      add_overall() |>
      as.data.frame(col_label = FALSE),
    tbl_svysummary(svy_api, by = both, include = stype, percent = "cell") |>
      add_overall() |>
      add_ci() |>
      as.data.frame(col_label = FALSE) |>
      dplyr::select(-"ci_stat_0")
  )

  # the overall row percentages are not merged with an empty CI
  expect_equal(
    tbl_svysummary(svy_api, by = both, include = stype, percent = "row", statistic = ~"{p}%") |>
      add_overall() |>
      add_ci(pattern = "{stat} ({ci})") |>
      as.data.frame(col_label = FALSE) |>
      dplyr::pull("stat_0"),
    c(NA, "100%", "100%", "100%")
  )
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) without a `by` variable", {
  expect_snapshot(
    tbl_svysummary(svy_api, include = stype, percent = "row") |>
      add_ci() |>
      as.data.frame(col_label = FALSE)
  )

  # without a `by` variable, the cell and column percentages are the same
  expect_silent(
    tbl <- tbl_svysummary(svy_api, include = stype, percent = "cell") |> add_ci()
  )
  expect_equal(
    as.data.frame(tbl),
    tbl_svysummary(svy_api, include = stype, percent = "column") |> add_ci() |> as.data.frame()
  )

  # missing values are excluded from the denominator for all methods
  expect_equal(
    tbl_svysummary(svy_api, include = stype_na, percent = "cell") |>
      add_ci(method = everything() ~ "svyprop.mean") |>
      tidy_ci_ard() |>
      dplyr::filter(.data$level == "E") |>
      dplyr::select("estimate", "conf.low", "conf.high") |>
      unlist() |>
      unname(),
    survey_ci(~ I(stype_na == "E"), subset(svy_api, !is.na(stype_na)), method = "mean", df = survey::degf(svy_api))
  )
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) and logical `by` variable", {
  # the CIs are next to the statistic they describe
  for (percent in c("row", "cell")) {
    tbl_lgl <- tbl_svysummary(svy_api, by = both_lgl, include = c(api00, stype), percent = percent)
    tbl_fct <- tbl_svysummary(svy_api, by = both, include = c(api00, stype), percent = percent)
    cols <- c("stat_1", "ci_stat_1", "stat_2", "ci_stat_2")
    expect_equal(
      suppressMessages(add_ci(tbl_lgl)) |> as.data.frame(col_label = FALSE) |> dplyr::select(all_of(cols)),
      suppressMessages(add_ci(tbl_fct)) |> as.data.frame(col_label = FALSE) |> dplyr::select(all_of(cols))
    )
  }
})

test_that("add_ci() with tbl_svysummary(percent = c('row', 'cell')) and unobserved levels", {
  # the row percentage and its CI are undefined
  ard <-
    tbl_svysummary(svy_api, by = both, include = stype_unobs, percent = "row") |>
    add_ci(method = everything() ~ "svyprop.mean") |>
    tidy_ci_ard() |>
    dplyr::filter(.data$level == "Unobserved")
  expect_equal(ard$estimate, c(NA_real_, NA_real_))
  expect_equal(ard$conf.low, c(NA_real_, NA_real_))
  expect_equal(ard$conf.high, c(NA_real_, NA_real_))

  # the cell percentage is zero
  tbl <-
    tbl_svysummary(svy_api, by = both, include = stype_unobs, percent = "cell") |>
    add_ci()
  expect_equal(
    tidy_ci_ard(tbl) |> dplyr::filter(.data$level == "Unobserved") |> dplyr::pull("estimate"),
    c(0, 0)
  )

  # intervals the survey package cannot calculate are missing
  expect_equal(
    tbl_svysummary(svy_api, by = both, include = stype_unobs, percent = "cell") |>
      add_ci(method = everything() ~ "svyprop.likelihood") |>
      tidy_ci_ard() |>
      dplyr::filter(.data$level == "Unobserved") |>
      dplyr::pull("conf.low"),
    c(NA_real_, NA_real_)
  )
})

test_that("add_ci() continuous variables are not affected by tbl_svysummary(percent)", {
  lst_ci <-
    lapply(
      c("column", "row", "cell"),
      \(percent) {
        tbl_svysummary(svy_api, by = both, include = api00, statistic = ~"{mean}", percent = percent) |>
          add_ci() |>
          as.data.frame()
      }
    )
  expect_equal(lst_ci[[2]], lst_ci[[1]])
  expect_equal(lst_ci[[3]], lst_ci[[1]])
})

test_that("add_ci.tbl_svysummary() ordering for factors", {
  withr::local_seed(123)

  # generate sample data
  expect_error(
    df <-
      dplyr::tibble(factor = sample(c("A", "B", "C", NA), 100, replace = TRUE)) |>
      dplyr::mutate(
        factor2 = factor(factor, levels = c("C", "B", "A")),
        factor = factor(factor),
      ) |>
      survey::svydesign(ids = ~ 1, data = _, weights = ~1) |>
      tbl_svysummary(missing = "no") |>
      add_ci() |>
      modify_column_unhide(variable) |>
      remove_row_type() |>
      as.data.frame(col_label = FALSE),
    NA
  )

  expect_equal(
    df |>
      dplyr::filter(variable == "factor") |>
      dplyr::arrange(label) |>
      dplyr::select(label, stat_0, ci_stat_0),
    df |>
      dplyr::filter(variable == "factor2") |>
      dplyr::arrange(label) |>
      dplyr::select(label, stat_0, ci_stat_0)
  )


  # check for issue #2052
  data(api, package = "survey")
  dclus1 <-
    survey::svydesign(
      id = ~dnum,
      weights = ~pw,
      data = apiclus1 |> dplyr::mutate(both2 = factor(both, levels = c("Yes", "No"))),
      fpc = ~fpc
    )

  # checks the order of the CI columns matches the primary column
  expect_equal(
    dclus1 |>
      tbl_svysummary(by = "both", include = stype) |>
      add_ci() |>
      as.data.frame(col_labels = FALSE) |>
      dplyr::pull(ci_stat_1),
    dclus1 |>
      tbl_svysummary(by = "both2", include = stype) |>
      add_ci() |>
      as.data.frame(col_labels = FALSE) |>
      dplyr::pull(ci_stat_2)
  )
})
