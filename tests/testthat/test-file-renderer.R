test_that("the fallback keeps frames from each animation in its own directory", {
  skip_if_not(capabilities('png'))
  dir <- tempfile()
  dir.create(dir)
  old_dir <- setwd(dir)
  old_options <- options(gganimate.renderer = NULL, knitr.in.progress = FALSE)
  old_renderer <- def_ren$renderer
  on.exit({
    setwd(old_dir)
    options(old_options)
    def_ren$renderer <- old_renderer
  })
  def_ren$renderer <- fallback_file_renderer

  p <- ggplot(mtcars, aes(mpg, disp)) + transition_states(gear)
  expect_warning(first <- animate(p + geom_point(colour = 'red'), nframes = 8,
                                  start_pause = 1, end_pause = 1), NA)
  first_hashes <- unname(tools::md5sum(first))
  expect_warning(second <- animate(p + geom_point(colour = 'blue'), nframes = 8,
                                   start_pause = 1, end_pause = 1), NA)

  expect_length(first, 8)
  expect_length(second, 8)
  expect_length(unique(second), 6)
  expect_identical(second[1], second[2])
  expect_identical(second[7], second[8])
  destinations <- dirname(c(first, second))
  expect_length(unique(destinations), 2)
  expect_true(all(dirname(normalizePath(destinations, winslash = '/')) ==
                    normalizePath(dir, winslash = '/')))
  expect_identical(unname(tools::md5sum(first)), first_hashes)
  second_hashes <- unname(tools::md5sum(second))
  expect_true(all(second_hashes != first_hashes))
  expect_identical(second_hashes,
                   unname(tools::md5sum(frame_vars(second)$frame_source)))
})

test_that("file renderer options still control placement and overwrites", {
  working_dir <- tempfile()
  dir.create(working_dir)
  old_dir <- setwd(working_dir)
  on.exit(setwd(old_dir))
  dir <- 'selected-frames'
  frame <- 'gganim_plot0001.png'
  writeLines('first', frame)
  renderer <- file_renderer(dir, prefix = 'custom')
  rendered <- renderer(frame, 1)
  expect_identical(rendered, file.path(dir, 'custom0001.png'))

  writeLines('second', frame)
  expect_warning(renderer(frame, 1), 'failed to copy frames')
  expect_identical(readLines(rendered), 'first')

  overwrite_renderer <- file_renderer(dir, prefix = 'custom', overwrite = TRUE)
  expect_warning(overwrite_renderer(frame, 1), NA)
  expect_identical(readLines(rendered), 'second')
})

test_that("knitting without a backend respects renderer overrides", {
  skip_if_not_installed('knitr')
  skip_if_not(capabilities('png'))
  old_options <- options(gganimate.renderer = NULL, knitr.in.progress = TRUE)
  old_chunk <- knitr::opts_current$get('gganimate')
  old_renderer <- def_ren$renderer
  old_has_proper <- def_ren$has_proper
  on.exit({
    options(old_options)
    knitr::opts_current$set(gganimate = old_chunk)
    def_ren$renderer <- old_renderer
    def_ren$has_proper <- old_has_proper
  })
  def_ren$renderer <- fallback_file_renderer
  def_ren$has_proper <- FALSE
  knitr::opts_current$set(gganimate = NULL)

  p <- ggplot(mtcars, aes(mpg, disp)) + geom_point() + transition_states(gear)
  expect_warning(result <- animate(p, nframes = 6), 'No renderer available')
  expect_null(result)

  options(gganimate.renderer = function(frames, fps) 'option')
  expect_identical(as.vector(animate(p, nframes = 6)), 'option')

  knitr::opts_current$set(gganimate = list(renderer = function(frames, fps) 'chunk'))
  expect_identical(as.vector(animate(p, nframes = 6)), 'chunk')

  direct <- animate(p, nframes = 6, renderer = function(frames, fps) 'explicit')
  expect_identical(as.vector(direct), 'explicit')
})
