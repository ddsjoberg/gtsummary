skip_on_cran()
skip_if_pkg_not_installed(c("survival", "broom.helpers", "survey"))

# pkgwide-fn:prependpvalue_fun -------------------------------------------------
test_that("pkgwide-fn:prependpvalue_fun", {
  # works in `inline_text.tbl_summary()`
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-fn:prependpvalue_fun" = label_style_pvalue(digits = 3, prepend_p = TRUE)),
      expr =
        trial |>
          tbl_summary(by = trt, include = age) |>
          add_p() |>
          inline_text(variable = age, column = "p.value")
    ),
    "p=0.718"
  )

  # works in `inline_text.tbl_cross()`
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-fn:prependpvalue_fun" = label_style_pvalue(digits = 3, prepend_p = TRUE)),
      expr =
        trial |>
          tbl_cross(col = trt, row = grade) |>
          add_p() |>
          inline_text(col_level = "p.value")
    ),
    "p=0.871"
  )

  # works in `inline_text.tbl_regression()`
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-fn:prependpvalue_fun" = label_style_pvalue(digits = 3, prepend_p = TRUE)),
      expr =
        lm(marker ~ age, trial) |>
          tbl_regression() |>
          inline_text(variable = age, pattern = "{p.value}")
    ),
    "p=0.965"
  )

  # works in `inline_text.tbl_survfit()`
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-fn:prependpvalue_fun" = label_style_pvalue(digits = 3, prepend_p = TRUE)),
      tbl_survfit(
        survival::survfit(survival::Surv(ttdeath, death) ~ trt, trial),
        times = c(12, 24),
        label = ~"Treatment",
        label_header = "**{time} Month**"
      ) |>
        add_p() |>
        inline_text(column = p.value)
    ),
    "p=0.239"
  )
})

# pkgwide-str:ci.sep -----------------------------------------------------------
test_that("pkgwide-str:ci.sep works", {
  # works with add_difference()
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-str:ci.sep" = " --- "),
      expr =
        trial |>
          tbl_summary(by = trt, include = age, missing = "no") |>
          add_difference() |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(conf.low)
    ),
    "-4.6 --- 3.7"
  )

  # works with `tbl_survfit()`
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-str:ci.sep" = " --- "),
      tbl_survfit(
        survival::survfit(survival::Surv(ttdeath, death) ~ trt, trial),
        times = 12,
        label = ~"Treatment",
        label_header = "**{time} Month**"
      ) |>
        as_tibble(col_labels = FALSE) |>
        dplyr::pull(stat_1) |>
        dplyr::last()
    ),
    "86% (80% --- 93%)"
  )
})

# assign_summary_type-arg:cat_threshold ----------------------------------------
test_that("assign_summary_type-arg:cat_threshold", {
  expect_equal(
    with_gtsummary_theme(
      x = list("assign_summary_type-arg:cat_threshold" = 0L),
      expr = tbl_summary(mtcars, include = cyl)$table_body$var_type[1]
    ),
    "continuous"
  )
})

# tbl_hierarchical-fn:addnl-fn-to-run ------------------------------------------
test_that("tbl_hierarchical-fn:addnl-fn-to-run", {
  expect_s3_class(
    with_gtsummary_theme(
      x = list("tbl_hierarchical-fn:addnl-fn-to-run" = as.data.frame),
      expr =
        tbl_hierarchical(
          data = cards::ADAE[1:20, ],
          variables = c(AESOC, AETERM),
          by = TRTA,
          denominator = cards::ADSL,
          id = USUBJID
        )
    ),
    "data.frame"
  )
})

# tbl_hierarchical_count-fn:addnl-fn-to-run ------------------------------------
test_that("tbl_hierarchical_count-fn:addnl-fn-to-run", {
  expect_s3_class(
    with_gtsummary_theme(
      x = list("tbl_hierarchical_count-fn:addnl-fn-to-run" = as.data.frame),
      expr =
        tbl_hierarchical_count(
          data = cards::ADAE[1:20, ],
          variables = c(AESOC, AETERM, AESEV),
          by = TRTA
        )
    ),
    "data.frame"
  )
})

# tbl_summary-arg:missing_stat -------------------------------------------------
test_that("tbl_summary-arg:missing_stat works", {
  # works with add_difference()
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:missing_stat" = "{N_miss} / {N_obs}"),
      expr =
        trial |>
          tbl_summary(by = trt, include = age, missing = "always") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_1) |>
          dplyr::last()
    ),
    "7 / 98"
  )
})

# tbl_svysummary-arg:missing_stat ----------------------------------------------
test_that("tbl_svysummary-arg:missing_stat works", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_svysummary-arg:missing_stat" = "{N_miss} / {N_obs}"),
      expr =
        survey::svydesign(~1, data = trial, weights = ~1) |>
          tbl_svysummary(by = trt, include = age, missing = "always") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_1) |>
          dplyr::last()
    ),
    "7 / 98"
  )
})

# add_overall.tbl_summary-arg:col_label ----------------------------------------
test_that("add_overall.tbl_summary-arg:col_label works", {
  expect_equal(
    with_gtsummary_theme(
      x = list("add_overall.tbl_summary-arg:col_label" = "All Participants  \nN = {style_number(N)}"),
      expr =
        tbl_summary(trial, include = age, by = trt) |>
        add_overall(last = TRUE) |>
        as.data.frame() |>
        names() |>
        dplyr::last()
    ),
    "All Participants  \nN = 200"
  )
})

# add_overall.tbl_svysummary-arg:col_label ----------------------------------------
test_that("add_overall.tbl_svysummary-arg:col_label works", {
  expect_equal(
    with_gtsummary_theme(
      x = list("add_overall.tbl_svysummary-arg:col_label" = "All Participants  \nN = {style_number(N)}"),
      expr =
        survey::svydesign(~1, data = trial, weights = ~1) |>
          tbl_svysummary(by = trt, include = age) |>
          add_overall(last = TRUE) |>
          as.data.frame() |>
          names() |>
          dplyr::last()
    ),
    "All Participants  \nN = 200"
  )
})

# add_p.tbl_svysummary-attr:test.continuous/categorical -----------------------
test_that("add_p.tbl_svysummary-attr:test.continuous and -attr:test.categorical work", {
  tbl <-
    survey::svydesign(~1, data = trial, weights = ~1) |>
    tbl_svysummary(by = trt, include = c(age, grade, response), missing = "no")
  get_test_names <- function(x) {
    df <- dplyr::filter(x$table_body, .data$row_type == "label")
    stats::setNames(df$test_name, df$variable)
  }

  # the defaults are unchanged when the theme elements are not set
  expect_equal(
    tbl |> add_p() |> get_test_names(),
    c(age = "svy.wilcox.test", grade = "svy.chisq.test", response = "svy.chisq.test")
  )

  # theme elements update the default tests
  expect_equal(
    with_gtsummary_theme(
      x = list(
        "add_p.tbl_svysummary-attr:test.continuous" = "svy.t.test",
        "add_p.tbl_svysummary-attr:test.categorical" = "svy.wald.test"
      ),
      expr = tbl |> add_p() |> get_test_names()
    ),
    c(age = "svy.t.test", grade = "svy.wald.test", response = "svy.wald.test")
  )

  # user-supplied `test` takes precedence, with theme defaults filling the rest
  expect_equal(
    with_gtsummary_theme(
      x = list(
        "add_p.tbl_svysummary-attr:test.continuous" = "svy.t.test",
        "add_p.tbl_svysummary-attr:test.categorical" = "svy.wald.test"
      ),
      expr = tbl |> add_p(test = grade ~ "svy.adj.chisq.test") |> get_test_names()
    ),
    c(age = "svy.t.test", grade = "svy.adj.chisq.test", response = "svy.wald.test")
  )

  # `add_p.tbl_svysummary-arg:test` takes precedence over the attr elements
  expect_equal(
    with_gtsummary_theme(
      x = list(
        "add_p.tbl_svysummary-arg:test" = list(all_continuous() ~ "svy.wilcox.test"),
        "add_p.tbl_svysummary-attr:test.continuous" = "svy.t.test",
        "add_p.tbl_svysummary-attr:test.categorical" = "svy.wald.test"
      ),
      expr = tbl |> add_p() |> get_test_names()
    ),
    c(age = "svy.wilcox.test", grade = "svy.wald.test", response = "svy.wald.test")
  )
})

# pkgwide-str:print_engine -----------------------------------------------------
test_that("pkgwide-str:print_engine changes print methods as expected", {
  # When setting `pkgwide-str:print_engine` equal to `huxtable`, the output
  # has expected class "huxtable",  "data.frame"
  skip_if_pkg_not_installed("huxtable")
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "huxtable"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      c("huxtable", "data.frame")
    )
  )

  # When setting `pkgwide-str:print_engine` equal to `tibble`, the output
  # has expected class `tbl_df`, `tbl`, `data.frame`
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "tibble"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      c("tbl_df", "tbl", "data.frame")
    )
  )

  # When setting `pkgwide-str:print_engine` equal to `kable`, the output
  # has expected class `knitr_kable`
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "kable"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      "knitr_kable"
    )
  )

  # When setting `pkgwide-str:print_engine` equal to `kable_extra`, the output
  # has expected class `kableExtra`, `knitr_kable`
  skip_if_pkg_not_installed("kableExtra")
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "kable_extra"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      c("kableExtra", "knitr_kable")
    )
  )

  # When setting `pkgwide-str:print_engine` equal to `gt`, the output
  # has expected class `gt_tbl`, `list`
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "gt"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      c("gt_tbl", "list")
    )
  )

  # When setting `pkgwide-str:print_engine` equal to `flextable`, the output
  # has expected class `flextable`
  skip_if_pkg_not_installed("flextable")
  capture.output(
    expect_equal(
      with_gtsummary_theme(
        x = list("pkgwide-str:print_engine" = "flextable"),
        expr =
          trial |>
            tbl_summary(by = trt, include = age, missing = "no") |>
            print() |>
            class()
      ),
      "flextable"
    )
  )
})

# add_ci.tbl_summary-arg:method ------------------------------------------------
test_that("theme element add_ci.tbl_summary-arg:method", {
  tbl0 <- trial |>
    tbl_summary(
      include = c(age, grade),
      missing = "no",
      statistic = list(all_continuous() ~ "{median}", all_categorical() ~ "{p}%")
    )

  expect_silent(
    tbl1 <-
      with_gtsummary_theme(
        x = list("add_ci.tbl_summary-arg:method" = list(all_continuous() ~ "wilcox.test", all_categorical() ~ "wald")),
        expr = {
          tbl0 |>
            add_ci(
              style_fun =
                list(all_continuous() ~ label_style_sigfig(digits = 4),
                     all_categorical() ~ label_style_sigfig(digits = 4, scale =  100))
            )
        }
      )
  )

  tbl2 <-
    tbl0 |>
    add_ci(
      method = list(
        age = "wilcox.test",
        grade ~ "wald"
      ),
      style_fun =
        list(all_continuous() ~ label_style_sigfig(digits = 4),
             all_categorical() ~ label_style_sigfig(digits = 4, scale =  100))
    )

  expect_equal(
    tbl1$table_body |>
      dplyr::filter(variable == "age") |>
      dplyr::pull(ci_stat_0),
    tbl2$table_body |>
      dplyr::filter(variable == "age") |>
      dplyr::pull(ci_stat_0)
  )

  expect_equal(
    tbl1$table_body |>
      dplyr::filter(variable == "grade") |>
      dplyr::pull(ci_stat_0),
    tbl2$table_body |>
      dplyr::filter(variable == "grade") |>
      dplyr::pull(ci_stat_0)
  )
})


# add_ci.tbl_svysummary-arg:method ---------------------------------------------
test_that("theme element add_ci.tbl_svysummary-arg:method", {
    tbl0 <-
      survey::svydesign(~1, data = trial, weights = ~1) |>
      tbl_svysummary(
        include = c(age, grade),
        missing = "no",
        statistic = list(all_continuous() ~ "{median}", all_categorical() ~ "{p}%")
      )

    expect_silent(
      tbl1 <-
        with_gtsummary_theme(
          x = list("add_ci.tbl_svysummary-arg:method" = list(all_continuous() ~ "svymedian.mean", all_categorical() ~ "svyprop.beta")),
          expr = {
            tbl0 |>
              add_ci(
              style_fun =
                list(all_continuous() ~ label_style_sigfig(digits = 4),
                     all_categorical() ~ label_style_sigfig(digits = 4, scale =  100))
            )
          }
        )
    )

    expect_silent(
      tbl2 <-
        tbl0 |>
        add_ci(
          method = list(
            age = "svymedian.mean",
            grade = "svyprop.beta"
          ),
          style_fun =
            list(all_continuous() ~ label_style_sigfig(digits = 4),
                 all_categorical() ~ label_style_sigfig(digits = 4, scale =  100))
        )
    )

    expect_equal(
      tbl1$table_body |>
        dplyr::filter(variable == "age") |>
        dplyr::pull(ci_stat_0),
      tbl2$table_body |>
        dplyr::filter(variable == "age") |>
        dplyr::pull(ci_stat_0)
    )

    expect_equal(
      tbl1$table_body |>
        dplyr::filter(variable == "grade") |>
        dplyr::pull(ci_stat_0),
      tbl2$table_body |>
        dplyr::filter(variable == "grade") |>
        dplyr::pull(ci_stat_0)
    )
})

# pkgwide-chr:footnote_symbol --------------------------------------------------
test_that("pkgwide-chr:footnote_symbol", {
  skip_if_pkg_not_installed("flextable")

  # theme element supplies the default footnote reference symbols
  ft_calls <-
    with_gtsummary_theme(
      x = list("pkgwide-chr:footnote_symbol" = c("*", "\u2020", "\u2021")),
      expr =
        trial |>
          tbl_summary(by = trt, include = c(age, grade), missing = "no") |>
          add_p() |>
          as_flex_table(return_calls = TRUE)
    )

  expect_equal(ft_calls$footnote_header[[1]]$ref_symbols, "*")
  expect_equal(ft_calls$footnote_header[[2]]$ref_symbols, "\u2020")
})

# style_number-arg:big.mark / decimal.mark -------------------------------------
test_that("style_number-arg:big.mark and style_number-arg:decimal.mark", {
  expect_equal(
    with_gtsummary_theme(
      x = list(
        "style_number-arg:decimal.mark" = ",",
        "style_number-arg:big.mark" = " "
      ),
      expr = style_number(c(1234.56, 0.5), digits = 1)
    ),
    c("1 234,6", "0,5")
  )

  # theme applies through tbl_summary continuous stats as well
  expect_equal(
    with_gtsummary_theme(
      x = list(
        "style_number-arg:decimal.mark" = ",",
        "style_number-arg:big.mark" = " ",
        "tbl_summary-arg:digits" = list(all_continuous() ~ 1)
      ),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_0)
    ),
    "47,0 (38,0, 57,0)"
  )
})

# pkgwide-fn:pvalue_fun --------------------------------------------------------
test_that("pkgwide-fn:pvalue_fun", {
  expect_equal(
    with_gtsummary_theme(
      x = list("pkgwide-fn:pvalue_fun" = label_style_pvalue(digits = 3)),
      expr =
        trial |>
          tbl_summary(by = trt, include = age, missing = "no") |>
          add_p() |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(p.value) |>
          dplyr::first()
    ),
    "0.718"
  )
})

# tbl_summary-arg:missing_text -------------------------------------------------
test_that("tbl_summary-arg:missing_text", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:missing_text" = "(MISSING)"),
      expr =
        trial |>
          tbl_summary(include = age, missing = "always") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label) |>
          dplyr::last()
    ),
    "(MISSING)"
  )
})

# tbl_summary-arg:percent ------------------------------------------------------
test_that("tbl_summary-arg:percent", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:percent" = "row"),
      expr =
        trial |>
          tbl_summary(by = trt, include = response, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_1)
    ),
    "28 (46%)"
  )

  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:percent" = "column"),
      expr =
        trial |>
          tbl_summary(by = trt, include = response, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_1)
    ),
    "28 (29%)"
  )
})

# tbl_summary-arg:digits -------------------------------------------------------
test_that("tbl_summary-arg:digits", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:digits" = list(all_continuous() ~ 1)),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_0)
    ),
    "47.0 (38.0, 57.0)"
  )
})

# tbl_summary-arg:statistic ----------------------------------------------------
test_that("tbl_summary-arg:statistic", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:statistic" = list(all_continuous() ~ "{mean} ({sd})")),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(stat_0)
    ),
    "47 (14)"
  )
})

# tbl_summary-arg:sort ---------------------------------------------------------
test_that("tbl_summary-arg:sort", {
  df <- data.frame(x = factor(c("b", "b", "b", "a", "c", "c"), levels = c("a", "b", "c")))

  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:sort" = list(all_categorical() ~ "frequency")),
      expr =
        tbl_summary(df, include = x, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label)
    ),
    c("x", "b", "c", "a")
  )

  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:sort" = list(all_categorical() ~ "alphanumeric")),
      expr =
        tbl_summary(df, include = x, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label)
    ),
    c("x", "a", "b", "c")
  )
})

# tbl_summary-arg:type ---------------------------------------------------------
test_that("tbl_summary-arg:type", {
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:type" = list(response ~ "categorical")),
      expr =
        trial |>
          tbl_summary(include = response, missing = "no") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label)
    ),
    c("Tumor Response", "0", "1")
  )
})

# tbl_summary-arg:value --------------------------------------------------------
test_that("tbl_summary-arg:value", {
  # dichotomous summary shows the selected level only
  expect_equal(
    with_gtsummary_theme(
      x = list("tbl_summary-arg:value" = list(response ~ "0")),
      expr =
        trial |>
          tbl_summary(include = response, missing = "no") |>
          as_tibble(col_labels = FALSE)
    ),
    dplyr::tibble(label = "Tumor Response", stat_0 = "132 (68%)")
  )
})

# add_stat_label-arg:location --------------------------------------------------
test_that("add_stat_label-arg:location", {
  expect_equal(
    with_gtsummary_theme(
      x = list("add_stat_label-arg:location" = "column"),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          add_stat_label() |>
          as_tibble() |>
          names()
    ),
    c("**Characteristic**", "**Statistic**", "**N = 200**")
  )

  expect_equal(
    with_gtsummary_theme(
      x = list("add_stat_label-arg:location" = "row"),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          add_stat_label() |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label)
    ),
    "Age, Median (Q1, Q3)"
  )

  # explicit argument still overrides the theme default
  expect_equal(
    with_gtsummary_theme(
      x = list("add_stat_label-arg:location" = "column"),
      expr =
        trial |>
          tbl_summary(include = age, missing = "no") |>
          add_stat_label(location = "row") |>
          as_tibble(col_labels = FALSE) |>
          dplyr::pull(label)
    ),
    "Age, Median (Q1, Q3)"
  )
})
