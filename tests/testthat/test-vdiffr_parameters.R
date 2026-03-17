# Helper for reproducible vdiffr tests
expect_doppelganger_with_seed <- function(title, fig, seed = 123) {
  set.seed(seed)
  vdiffr::expect_doppelganger(title = title, fig = fig)
}

# parameters_model plots ---

test_that("plot.see_parameters_model renders correctly for lm", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  model <- lm(mpg ~ wt + hp + cyl, data = mtcars)
  result <- parameters::model_parameters(model)

  expect_doppelganger_with_seed(
    title = "parameters_model_lm_basic",
    fig = plot(result)
  )

  expect_doppelganger_with_seed(
    title = "parameters_model_lm_show_intercept",
    fig = plot(result, show_intercept = TRUE)
  )

  expect_doppelganger_with_seed(
    title = "parameters_model_lm_sort",
    fig = plot(result, sort = "ascending")
  )
})

test_that("plot.see_parameters_model renders correctly for glm", {
  skip_if_not_installed("parameters")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  model <- glm(am ~ wt + hp + disp, data = mtcars, family = binomial)
  result <- parameters::model_parameters(model)

  expect_doppelganger_with_seed(
    title = "parameters_model_glm_basic",
    fig = plot(result)
  )
})

# effectsize plots ---

test_that("plot.see_effectsize_table renders correctly", {
  skip_if_not_installed("effectsize")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  model <- aov(mpg ~ factor(cyl) * factor(am), data = mtcars)
  result <- effectsize::omega_squared(model)

  expect_doppelganger_with_seed(
    title = "effectsize_omega_squared",
    fig = plot(result)
  )

  result_eta <- effectsize::eta_squared(model)
  expect_doppelganger_with_seed(
    title = "effectsize_eta_squared",
    fig = plot(result_eta)
  )
})

#  compare_performance plots ---

test_that("plot.see_compare_performance renders correctly", {
  skip_if_not_installed("performance")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  m3 <- lm(mpg ~ wt + hp + cyl, data = mtcars)
  result <- performance::compare_performance(m1, m2, m3)

  expect_doppelganger_with_seed(
    title = "compare_performance_basic",
    fig = plot(result)
  )
})

#  describe_distribution plots ---

test_that("plot.see_describe_distribution renders correctly", {
  skip_if_not_installed("datawizard")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  result <- datawizard::describe_distribution(iris$Sepal.Length)

  expect_doppelganger_with_seed(
    title = "describe_distribution_basic",
    fig = plot(result)
  )
})

#  correlation matrix plots ---

test_that("plot.see_easycorrelation renders correctly", {
  skip_if_not_installed("correlation")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  result <- correlation::correlation(iris[, 1:4])

  expect_doppelganger_with_seed(
    title = "easycorrelation_basic",
    fig = plot(summary(result))
  )
})

#  p_direction plots ---

test_that("plot.see_p_direction renders correctly", {
  skip_if_not_installed("bayestestR")
  skip_if_not_installed("vdiffr")
  skip_on_cran()

  set.seed(123)
  model <- lm(mpg ~ wt + hp + cyl, data = mtcars)
  result <- bayestestR::p_direction(model)

  expect_doppelganger_with_seed(
    title = "p_direction_basic",
    fig = plot(result)
  )
})
