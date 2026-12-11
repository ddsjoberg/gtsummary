skip_on_cran()
skip_if_pkg_not_installed(c("broom.helpers", "withr"))

test_that("tbl_regression.model_fit()", {
  skip_if_pkg_not_installed("parsnip")

  expect_snapshot(
    parsnip::linear_reg() |>
      parsnip::set_engine("lm") |>
      parsnip::set_mode("regression") |>
      parsnip::fit(age ~ grade + stage, data = trial) |>
      tbl_regression() |>
      as.data.frame()
  )
})

test_that("tbl_regression.workflow()", {
  skip_if_pkg_not_installed(c("workflows", "parsnip"))

  expect_snapshot(
    workflows::workflow() |>
      workflows::add_model(parsnip::logistic_reg() |> parsnip::set_engine("glm")) |>
      workflows::add_formula(factor(response) ~ age + stage) |>
      parsnip::fit(data = trial) |>
      tbl_regression() |>
      as.data.frame()
  )
})

test_that("tbl_regression.survreg()", {
  skip_if_pkg_not_installed("survival")

  expect_snapshot(
    survival::survreg(survival::Surv(time, status) ~ age + ph.ecog, data = survival::lung) |>
      tbl_regression() |>
      as.data.frame()
  )
})

test_that("tbl_regression.mira()", {
  skip_if_pkg_not_installed("mice")

  # Use fixed completed datasets so changes in mice's imputations do not
  # change the fitted models in this pooling test.
  fits <- lapply(c(-1, 1), function(offset) {
    data <- trial
    data$age[is.na(data$age)] <- 50 + 5 * offset
    data$marker[is.na(data$marker)] <- 1 + 0.5 * offset
    stats::lm(age ~ marker + grade, data = data)
  })
  models <- mice::as.mira(fits)

  expect_snapshot(
    models |>
      tbl_regression() |>
      as.data.frame()
  )

  # proper message about not pooling the results before `tbl_regression()`
  expect_snapshot(
    models |>
      mice::pool() |>
      tbl_regression() |>
      as.data.frame()
  )
})
test_that("tbl_regression.lmerMod()", {
  skip_if_pkg_not_installed(c("lme4", "broom.mixed"))

  expect_snapshot(
    lme4::lmer(mpg ~ hp + (1 | cyl), mtcars) |>
      tbl_regression() |>
      as.data.frame()
  )

  expect_snapshot(
    lme4::lmer(mpg ~ hp + (1 | cyl), mtcars) |>
      tbl_regression(
        tidy = broom.mixed::tidy,
        group_by = "effect",
        group_label = c(fixed = "Fixed Effects",
                        ran_pars = "Random Effects")
      ) |>
      as.data.frame()
  )
})

test_that("tbl_regression.gam()", {
  skip_if_pkg_not_installed("mgcv")
  withr::local_package("mgcv")

  expect_snapshot(
    gam(mpg ~ s(hp) + factor(cyl), data = mtcars) |>
      tbl_regression() |>
      as.data.frame()
  )
})

test_that("tbl_regression.crr()", {
  skip_if_pkg_not_installed("cmprsk")
  withr::local_package("cmprsk")
  withr::local_seed(10)

  expect_snapshot({
    set.seed(10)
    ftime <- rexp(200)
    fstatus <- sample(0:2, 200, replace = TRUE)
    cov <- matrix(runif(600), nrow = 200)
    dimnames(cov)[[2]] <- c("x1", "x2", "x3")

    crr(ftime, fstatus, cov) |>
      tbl_regression() |>
      as.data.frame()
  })
})

test_that("tbl_regression.multinom()", {
  skip_if_pkg_not_installed("nnet")

  expect_snapshot(
    nnet::multinom(cyl ~ am, mtcars) |>
      tbl_regression() |>
      as.data.frame()
  )
})
