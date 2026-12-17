test_that('a computed reveal preserves integer groups for stats', {
  stat <- ggproto(NULL, StatIdentity,
    setup_data = function(data, params) {
      stopifnot(is.integer(data$group))
      data$x <- 2 * data$x
      data
    }
  )
  df <- data.frame(
    x = rep(1:4, 2),
    y = c(1:4, 5:8),
    id = rep(c('a', 'b'), each = 4)
  )
  p <- ggplot(df, aes(x, y, group = id)) +
    layer(geom = 'line', stat = stat, position = 'identity') +
    transition_reveal(after_stat(x))

  built <- prerender(p, 7)
  expect_length(built$data[[1]], 7)
  expect_equal(built$scene$frame_vars$frame_along, 2:8)
  expect_length(unique(built$data[[1]][[7]]$group), 2)
})
