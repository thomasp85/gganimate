test_that("ffmpeg_renderer preserves repeated and reordered frames", {
  ffmpeg <- Sys.which('ffmpeg')
  skip_if(ffmpeg == '', 'FFmpeg is not installed')

  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  frames <- file.path(dir, sprintf('gganim_plot%04d.ppm', 1:2))
  writeLines(c('P3', '2 2', '255', rep('255 0 0', 4)), frames[1L])
  writeLines(c('P3', '2 2', '255', rep('0 0 255', 4)), frames[2L])

  render <- ffmpeg_renderer(format = 'mp4', ffmpeg = ffmpeg)
  video <- render(frames[c(1, 2, 2, 1)], fps = 4)
  on.exit(unlink(video), add = TRUE)
  pixels <- file.path(dir, 'pixels.rgb')
  status <- system2(ffmpeg, c(
    '-v error', '-i', shQuote(as.character(video)), '-f rawvideo',
    '-pix_fmt rgb24', shQuote(pixels)
  ))
  expect_identical(status, 0L)

  bytes <- readBin(pixels, integer(), n = file.size(pixels), size = 1L, signed = FALSE)
  channels <- matrix(bytes, nrow = 12L)[1:3, , drop = FALSE]
  expect_identical(max.col(t(channels)), c(1L, 3L, 3L, 1L))
})
