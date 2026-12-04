context("transition-states")

test_that("area works", {
  skip_if_not_installed('transformr')
  set.seed(1)
  df <- data.frame(
    x = c(1:10, 1:10),
    y = runif(20),
    f = rep(c('a', 'b'), each = 10)
  )
  p <- ggplot(df) + geom_area(aes(x, y)) + transition_states(f, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('bar works', {
  set.seed(1)
  df <- data.frame(
    x = sample(letters[1:5], 20, replace = TRUE),
    f = rep(c('a', 'b'), each = 10)
  )
  p <- ggplot(df) + geom_bar(aes(x)) + transition_states(f, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('bin2d works', {
  set.seed(1)
  df <- data.frame(
    x = c(rnorm(100), runif(100)),
    y = c(rnorm(100), runif(100)),
    f = rep(c('a', 'b'), each = 100)
  )
  p <- ggplot(df) + geom_bin2d(aes(x, y), drop = FALSE, bins = 30) + transition_states(f, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('boxplot works', {
  p <- ggplot(mtcars) + geom_boxplot(aes(factor(cyl), mpg)) + transition_states(gear, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('col works', {
  df <- data.frame(
    x = c(1:5, 1:5),
    y = c(1:5, 5:1),
    f = rep(c('a', 'b'), each = 5)
  )
  p <- ggplot(df) + geom_col(aes(x, y)) + transition_states(f, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('contour works', {
  # Investigate why this fails on some architectures
  skip_on_cran()
  df <- data.frame(
    x = rep(rep(1:10, each = 10), 2),
    y = rep(rep(1:10, 10), 2),
    z = c(volcano[1:10, 1:10], volcano[21:30, 21:30]),
    f = rep(c('a', 'b'), each = 100)
  )
  p <- ggplot(df) + geom_contour(aes(x, y, z = z)) + transition_states(f, 2, 1)
  expect_silent(prerender(p, 50))
})

test_that('zero-length transitions keep one frame per state', {
  df <- data.frame(x = 1:3, y = 1, state = letters[1:3])
  p <- ggplot(df, aes(x, y)) + geom_point()
  for (wrap in c(TRUE, FALSE)) {
    anim <- p + transition_states(state, transition_length = 0, wrap = wrap)
    built <- prerender(anim, 3)
    vars <- built$scene$frame_vars
    expect_identical(vars$closest_state, df$state)
    expect_false(any(vars$transitioning))
    x <- vapply(seq_len(get_nframes(built)), function(i) {
      built$scene$get_frame(built, i)$data[[1]]$x
    }, numeric(1))
    expect_equal(x, df$x)
  }
})

test_that('zero and positive transition lengths can be mixed', {
  df <- data.frame(x = 1:3, y = 1, state = letters[1:3])
  p <- ggplot(df, aes(x, y)) + geom_point() +
    transition_states(state, transition_length = c(0, 1, 0))
  built <- prerender(p, 8)
  vars <- built$scene$frame_vars
  expect_equal(nrow(vars), 8)
  expect_identical(vars$closest_state[1:4], c('a', 'a', 'b', 'b'))
  expect_identical(which(vars$transitioning), c(5L, 6L))
  expect_equal(built$scene$get_frame(built, 3)$data[[1]]$x, 2)
})
