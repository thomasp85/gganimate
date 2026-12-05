test_that('reverse reveals keep line vertices in order within each frame', {
  x <- seq(0, 0.5, length.out = 256)
  d <- rbind(
    data.frame(x = x, y = 1 - pnorm(qnorm(x) / 5), series = 'a'),
    data.frame(x = x, y = 2 - pnorm(qnorm(x) / 5), series = 'b')
  )
  p <- ggplot(d, aes(x, y, group = series)) + geom_line()

  reverse <- prerender(p + transition_reveal(x, range = c(0.5, 0)), 100)
  reversed_paths <- unlist(lapply(reverse$data[[1]], function(frame) {
    lapply(split(frame$x, frame$group), diff)
  }), recursive = FALSE)
  expect_true(all(vapply(reversed_paths, function(dx) all(dx <= 0), logical(1))))
  final <- reverse$data[[1]][[100]]
  expect_equal(unname(split(final$x, final$group)), list(rev(x), rev(x)))

  forward <- prerender(p + transition_reveal(x), 100)
  final <- forward$data[[1]][[100]]
  expect_equal(unname(split(final$x, final$group)), list(x, x))

  vertical <- ggplot(d, aes(y, x, group = series)) +
    geom_line(orientation = 'y') + transition_reveal(x, range = c(0.5, 0))
  final <- prerender(vertical, 100)$data[[1]][[100]]
  expect_equal(unname(split(final$y, final$group)), list(rev(x), rev(x)))
})

test_that('revealing a path preserves its drawing order', {
  d <- data.frame(x = c(0, 3, 2, 1), y = c(0, 0, 1, 1), time = 1:4)
  p <- ggplot(d, aes(x, y)) + geom_path() + transition_reveal(time)
  built <- prerender(p, 10)
  expect_equal(built$data[[1]][[10]]$x, d$x)
})

test_that('reverse reveals preserve line segments at repeated positions', {
  d <- data.frame(x = rep(c(0, 0.5, 1), each = 2), y = 1:6)
  p <- ggplot(d, aes(x, y)) + geom_line() + transition_reveal(x, range = c(1, 0))
  final <- prerender(p, 10)$data[[1]][[10]]
  expect_equal(final$y, rev(d$y))
})
