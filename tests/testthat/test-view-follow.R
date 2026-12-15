follow_limits <- function(plot, frame = 1) {
  built <- prerender(plot, 2)
  built$scene$get_frame(built, frame)$layout$coord$limits
}

test_that("view_follow can modify the range of each frame", {
  data <- data.frame(x = c(10, 20, 100, 200), y = c(2, 4, 3, 6),
                     state = rep(1:2, each = 2))
  plot <- ggplot(data, aes(x, y)) + geom_point() + transition_manual(state)
  padded <- plot + view_follow(
    range_x = function(x) x + c(-2, 2),
    range_y = function(y) y + c(-1, 1)
  )

  expect_equal(follow_limits(padded), list(x = c(8, 22), y = c(1, 5)))
  expect_equal(follow_limits(padded, 2), list(x = c(98, 202), y = c(2, 7)))
  expect_equal(follow_limits(plot + view_follow()),
               list(x = c(10, 20), y = c(2, 4)))

  fixed <- plot + view_follow(fixed_x = c(9, NA),
                              range_x = function(x) x + c(-2, 2))
  expect_equal(follow_limits(fixed), list(x = c(9, 22), y = c(2, 4)))

  fixed_aspect <- plot + coord_fixed() +
    view_follow(range_x = function(x) x + c(-2, 2))
  expect_equal(follow_limits(fixed_aspect), list(x = c(8, 22), y = c(-4, 10)))
})

test_that("view_follow range functions receive data units", {
  data <- data.frame(x = c(10, 20, 100, 200), y = c(2, 4, 3, 6),
                     state = rep(1:2, each = 2))
  plot <- ggplot(data, aes(x, y)) + geom_point() + transition_manual(state)
  padded <- plot + view_follow(range_x = function(x) {
    c(lower = x[1] * 0.5, upper = x[2] * 2)
  })

  expect_equal(follow_limits(padded + scale_x_log10())$x,
               c(lower = 5, upper = 40))
  expect_equal(follow_limits(padded + scale_x_reverse())$x,
               c(upper = 40, lower = 5))

  reversed <- padded + scale_x_reverse(expand = expansion(0))
  built <- prerender(reversed, 2)
  frame <- built$scene$get_frame(built, 1)
  expect_equal(unname(frame$layout$panel_params[[1]]$x.range), c(-40, -5))

  data$x <- as.Date(data$x, origin = '2020-01-01')
  date_plot <- (ggplot(data, aes(x, y)) + geom_point() + transition_manual(state) +
    view_follow(range_x = function(x) x + c(-1, 1)))
  expect_equal(follow_limits(date_plot)$x, data$x[1:2] + c(-1, 1))
})

test_that("view_follow identifies invalid range adjustments", {
  expect_error(view_follow(range_x = c(1, 2)), 'range_x.*function')
  plot <- (ggplot(mtcars, aes(mpg, disp)) + geom_point() + transition_manual(gear) +
    view_follow(range_y = function(y) y[1]))
  expect_error(follow_limits(plot), 'range_y.*two limits')
})
