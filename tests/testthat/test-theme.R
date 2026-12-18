test_that("themes build and change diagram and plot colours", {
  for (t in pl_themes()) expect_s3_class(app_theme(t), "bs_theme")
  m <- models$extended
  g0 <- diagram_graph(m)
  old <- pl_set_theme("colorblind"); on.exit(options(plsstudio.theme = old))
  g1 <- diagram_graph(m)
  pal <- diagram_palette()
  expect_equal(unique(g1$nodes$color.border[g1$nodes$group == "Mode A"]), pal$oi_blue[2])
  expect_equal(unique(g1$nodes$color.border[g1$nodes$group == "Mode B"]), pal$oi_orange[2])
  expect_equal(unique(g0$nodes$color.border[g0$nodes$group == "Mode A"]), pal$teal[2])
  # a construct's own colour wins over the theme
  s <- m; s$style <- list(COMP = list(color = "rose"))
  expect_equal(diagram_graph(s)$nodes$color.border[diagram_graph(s)$nodes$id == "COMP"], pal$rose[2])
  expect_equal(plot_colors()$main, "#0072B2")
  pl_set_theme("light"); expect_equal(plot_colors()$main, "#0f766e")
  expect_error(pl_set_theme("neon"))
})

test_that("the app switches theme and shows the shortcut list", {
  shiny::testServer(app_server, {
    session$setInputs(theme = "colorblind")
    expect_equal(state$theme, "colorblind")
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m", `model-m_example` = "simple")
    f <- output[["model-svg"]]
    expect_match(paste(readLines(f), collapse = ""), "#0072B2", fixed = TRUE)
    session$setInputs(theme = "dark")
    expect_equal(state$theme, "dark")
    session$setInputs(show_keys = 1)
  })
  expect_s3_class(keys_modal(), "shiny.tag")
})
