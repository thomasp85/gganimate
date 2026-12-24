test_that('state transitions preserve text while interpolating colours', {
  labels <- c('0 pi', 'red', 'other', 'labels')
  d <- data.frame(x = 1:4, label = labels, colour = c('red', 'blue', 'green', 'black'))
  p <- ggplot(d, aes(x, x, group = 1, label = label, colour = colour)) +
    geom_text() + scale_colour_identity() +
    transition_states(x, state_length = 0, wrap = TRUE)

  frames <- prerender(p, 40)$data[[1]]
  frame_labels <- lapply(frames, `[[`, 'label')
  expect_true(all(vapply(frame_labels, is.character, logical(1))))
  expect_setequal(unlist(frame_labels), labels)
  expect_gt(length(unique(unlist(lapply(frames, `[[`, 'colour')))), nrow(d))
})

test_that('reveal transitions preserve colour-like text', {
  labels <- c('0 pi', 'red', '7.01B', '#004411')
  d <- data.frame(x = 1:4, label = labels)
  p <- ggplot(d, aes(x, x, group = 1, label = label)) +
    geom_label() + transition_reveal(x)

  frames <- prerender(p, 40)$data[[1]]
  expect_setequal(unlist(lapply(frames, `[[`, 'label')), labels)
})
