test_that("enter_fade and exit_fade handle NA colour and fill aesthetics", {
  skip_if_not_installed('transformr')

  df_poly <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))
  p_poly <- ggplot(df_poly, aes(x, y)) +
    geom_polygon(fill = NA, colour = "black") +
    transition_layers(keep_layers = FALSE) +
    enter_fade() +
    exit_fade()
  expect_silent(ggplot_build(p_poly))

  p_poly_col <- ggplot(df_poly, aes(x, y)) +
    geom_polygon(colour = NA, fill = "blue") +
    transition_layers() +
    enter_fade()
  expect_silent(ggplot_build(p_poly_col))

  df_rib <- data.frame(x = 1:5, ymin = 1:5, ymax = 2:6)
  p_rib <- ggplot(df_rib, aes(x, ymin = ymin, ymax = ymax)) +
    geom_ribbon(fill = NA, colour = "black") +
    transition_layers() +
    enter_fade()
  expect_silent(ggplot_build(p_rib))
})

test_that("enter_recolour and exit_recolour handle NA fill and colour aesthetics", {
  skip_if_not_installed('transformr')

  df_poly <- data.frame(x = c(0, 1, 1, 0), y = c(0, 0, 1, 1))
  p_poly <- ggplot(df_poly, aes(x, y)) +
    geom_polygon(fill = NA, colour = "black") +
    transition_layers(keep_layers = FALSE) +
    enter_recolour() +
    exit_recolour()
  expect_silent(ggplot_build(p_poly))

  p_pts <- ggplot(mtcars, aes(mpg, disp)) +
    geom_point() +
    transition_states(gear, 2, 1) +
    enter_recolour() +
    exit_recolour()
  expect_silent(ggplot_build(p_pts))
})

test_that("fade and recolour preserve non-NA transformations while keeping NA types", {
  df <- data.frame(
    x = 1:2,
    colour = c("black", NA),
    fill = c(NA, NA),
    alpha = c(NA, NA),
    stringsAsFactors = FALSE
  )

  fade_fn <- enter_fade()$get_factories(list(list(geom = GeomPoint)))[[1]]
  faded <- fade_fn(df)
  expect_type(faded$fill, "logical")
  expect_type(faded$alpha, "logical")
  expect_identical(faded$colour, c("#00000000", NA))

  recolour_fn <- enter_recolour(colour = "white", fill = "red")$get_factories(
    list(list(geom = GeomPoint))
  )[[1]]
  recoloured <- recolour_fn(df)
  expect_type(recoloured$fill, "logical")
  expect_identical(recoloured$colour, c("white", NA))
})
