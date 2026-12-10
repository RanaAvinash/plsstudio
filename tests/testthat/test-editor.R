test_that("new construct names come from the indicators' common prefix", {
  expect_equal(editor_construct_name(paste0("comp_", 1:3), character()), "COMP")
  expect_equal(editor_construct_name(paste0("comp_", 1:3), "COMP"), "COMP2")
  expect_equal(editor_construct_name("cusa", character()), "CUSA")
  expect_equal(editor_construct_name(c("abc", "xyz"), character()), "Construct")
})

test_that("diagram graph uses saved positions and handles drafts", {
  m <- models$simple
  lay <- list(COMP = list(x = 10, y = 20))
  s <- pl_spec(m$constructs, m$paths, layout = lay)
  g <- diagram_graph(s)
  expect_equal(unlist(g$nodes[g$nodes$id == "COMP", c("x", "y")], use.names = FALSE), c(10, 20))
  expect_true(all(c(paste0("i:", m$constructs[[1]]$indicators)) %in% g$nodes$id))
  expect_true("e:QUAL|COMP" %in% g$edges$id || any(startsWith(g$edges$id, "e:")))
  empty <- structure(list(constructs = list(), paths = list(), interactions = list(), hocs = list()), class = "pl_spec")
  g0 <- diagram_graph(empty)
  expect_equal(nrow(g0$nodes), 0)
  one <- structure(list(constructs = list(pl_construct("A", c("a1", "a2"))), paths = list(), interactions = list(), hocs = list()),
                   class = "pl_spec")
  g1 <- diagram_graph(one)
  expect_setequal(g1$nodes$id, c("A", "i:a1", "i:a2"))
  expect_equal(sum(startsWith(g1$edges$id, "e:")), 0)
})

test_that("layout survives JSON and does not change the model structure", {
  m <- models$simple
  s <- pl_spec(m$constructs, m$paths, layout = list(COMP = list(x = 1.5, y = -2)))
  s2 <- pl_spec_from_json(pl_spec_to_json(s))
  expect_equal(s2$layout$COMP$x, 1.5)
  expect_equal(s2$layout$COMP$y, -2)
  expect_identical(spec_structure_json(s), spec_structure_json(pl_spec(m$constructs, m$paths)))
})

test_that("canvas editing: drop, connect, move, delete, undo and redo", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m")
    session$setInputs(`model-dropped` = list(indicators = paste0("comp_", 1:3), x = 100, y = 50))
    expect_equal(state$constructs[[1]]$name, "COMP")
    expect_equal(state$layout$COMP$x, 100)
    session$setInputs(`model-dropped` = list(indicators = c("cusa"), x = 300, y = 50))
    session$setInputs(`model-dropped` = list(indicators = c("cusl_1", "cusl_2"), x = 500, y = 50))
    expect_length(state$constructs, 3)
    # dropping onto a construct adds indicators to it
    session$setInputs(`model-dropped` = list(indicators = "cusl_3", x = 0, y = 0, node = "CUSL"))
    expect_equal(state$constructs[[3]]$indicators, paste0("cusl_", 1:3))
    # indicators already in the model are not added twice
    session$setInputs(`model-dropped` = list(indicators = "cusa", x = 0, y = 0))
    expect_length(state$constructs, 3)
    session$setInputs(`model-link` = list(from = "COMP", to = "CUSA"))
    session$setInputs(`model-link` = list(from = "CUSA", to = "CUSL"))
    expect_length(state$paths, 2)
    session$setInputs(`model-link` = list(from = "CUSL", to = "COMP"))  # cycle, refused
    expect_length(state$paths, 2)
    expect_s3_class(state$spec, "pl_spec")
    session$setInputs(`model-moved` = list(positions = list(CUSA = list(x = 333, y = 77))))
    expect_equal(state$layout$CUSA$y, 77)
    session$setInputs(`model-del` = list(nodes = list("i:cusl_3"), edges = list("e:COMP|CUSA")))
    expect_equal(state$constructs[[3]]$indicators, paste0("cusl_", 1:2))
    expect_length(state$paths, 1)
    session$setInputs(`model-undo` = 1)
    expect_length(state$paths, 2)
    expect_equal(state$constructs[[3]]$indicators, paste0("cusl_", 1:3))
    session$setInputs(`model-redo` = 1)
    expect_length(state$paths, 1)
    session$setInputs(`model-undo` = 2)
    # deleting a construct removes its paths and position
    session$setInputs(`model-del` = list(nodes = list("CUSA"), edges = list()))
    expect_length(state$constructs, 2)
    expect_length(state$paths, 0)
    expect_null(state$layout$CUSA)
    session$setInputs(`model-undo` = 3)
    expect_length(state$paths, 2)
    # rename by double-click
    session$setInputs(`model-dbl` = list(node = "CUSA"))
    session$setInputs(`model-e_name` = "SAT", `model-e_mode` = "A", `model-e_ind` = "cusa", `model-e_save` = 1)
    expect_true("SAT" %in% vapply(state$constructs, `[[`, "", "name"))
    expect_true(all(vapply(state$paths, function(p) "CUSA" != p$from && "CUSA" != p$to, TRUE)))
    expect_equal(state$layout$SAT$x, 333)
    session$setInputs(`model-autolayout` = 1)
    expect_length(state$layout, 0)
  })
})

test_that("renaming updates interaction terms", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m", `model-m_example` = "extended")
    session$setInputs(`model-c_name` = "SC", `model-c_ind` = paste0("switch_", 1:4), `model-c_mode` = "A", `model-c_add` = 1)
    session$setInputs(`model-i_iv` = "CUSA", `model-i_mod` = "SC", `model-i_out` = "CUSL", `model-i_add` = 1)
    session$setInputs(`model-dbl` = list(node = "CUSA"))
    session$setInputs(`model-e_name` = "SAT", `model-e_mode` = "A", `model-e_ind` = "cusa", `model-e_save` = 1)
    expect_equal(state$interactions[[1]]$name, "SAT*SC")
    expect_true(any(vapply(state$paths, function(p) p$from == "SAT*SC", TRUE)))
    expect_s3_class(state$spec, "pl_spec")
  })
})

test_that("colours and notes are drawn, saved and kept out of the model structure", {
  m <- models$simple
  s <- pl_spec(m$constructs, m$paths, style = list(COMP = list(color = "rose")),
               notes = list(list(id = "1", text = "A note", x = 10, y = 20)))
  g <- diagram_graph(s)
  pal <- diagram_palette()
  expect_equal(g$nodes$color.background[g$nodes$id == "COMP"], pal$rose[1])
  expect_equal(g$nodes$color.background[g$nodes$id == "LIKE"], pal$teal[1])
  expect_equal(g$nodes$label[g$nodes$id == "n:1"], "A note")
  s2 <- pl_spec_from_json(pl_spec_to_json(s))
  expect_equal(s2$style$COMP$color, "rose")
  expect_equal(s2$notes[[1]]$text, "A note"); expect_equal(s2$notes[[1]]$y, 20)
  expect_identical(spec_structure_json(s), spec_structure_json(pl_spec(m$constructs, m$paths)))
  # estimates do not depend on the drawing
  expect_equal(pl_estimate(s, corp, set99)$paths$coef, pl_estimate(pl_spec(m$constructs, m$paths), corp, set99)$paths$coef)
})

test_that("SVG export draws every node and edge", {
  s <- moderation_model
  s$style <- list(COMP = list(color = "green")); s$notes <- list(list(id = "1", text = "x < y & z", x = 0, y = -300))
  r <- pl_estimate(s, corp, set99)
  svg <- pl_diagram_svg(s, r)
  g <- diagram_graph(s, r)
  expect_true(startsWith(svg, "<svg"))
  doc <- xml2::read_xml(svg)
  ns <- xml2::xml_ns(doc)
  shapes <- length(xml2::xml_find_all(doc, "//d1:ellipse | //d1:polygon", ns)) +
    length(xml2::xml_find_all(doc, "//d1:rect[@rx]", ns))
  expect_equal(shapes, nrow(g$nodes))
  expect_equal(length(xml2::xml_find_all(doc, "//d1:line | //d1:path[@marker-end]", ns)), nrow(g$edges))
  expect_match(svg, "x &lt; y &amp; z", fixed = TRUE)
  expect_match(svg, diagram_palette()$green[1], fixed = TRUE)
  expect_match(svg, sprintf("%.3f", r$paths$coef[r$paths$from == "QUAL" & r$paths$to == "COMP"]), fixed = TRUE)
  f <- tempfile(fileext = ".svg"); pl_diagram_svg(s, file = f); expect_true(file.size(f) > 1000)
  empty <- structure(list(constructs = list(), paths = list(), interactions = list(), hocs = list()), class = "pl_spec")
  expect_true(startsWith(pl_diagram_svg(empty), "<svg"))
})

test_that("editor adds, moves, edits and deletes notes and sets colours", {
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m", `model-m_example` = "simple")
    session$setInputs(`model-add_note` = list(x = 5, y = 6))
    expect_length(state$notes, 1)
    session$setInputs(`model-moved` = list(positions = list(`n:1` = list(x = 100, y = 200), COMP = list(x = 1, y = 2))))
    expect_equal(state$notes[[1]]$x, 100); expect_equal(state$layout$COMP$y, 2)
    expect_null(state$layout[["n:1"]])
    session$setInputs(`model-dbl` = list(node = "n:1"))
    session$setInputs(`model-n_text` = "Check HTMT", `model-n_save` = 1)
    expect_equal(state$notes[[1]]$text, "Check HTMT")
    expect_equal(state$spec$notes[[1]]$text, "Check HTMT")
    session$setInputs(`model-link` = list(from = "n:1", to = "COMP"))
    expect_length(state$paths, length(models$simple$paths))
    session$setInputs(`model-dbl` = list(node = "COMP"))
    session$setInputs(`model-e_name` = "COMPET", `model-e_mode` = "A", `model-e_ind` = paste0("comp_", 1:3),
                      `model-e_color` = "violet", `model-e_save` = 1)
    expect_equal(state$style$COMPET$color, "violet")
    expect_null(state$style[["COMP"]])
    session$setInputs(`model-del` = list(nodes = list("n:1"), edges = list()))
    expect_length(state$notes, 0)
    session$setInputs(`model-undo` = 1)
    expect_length(state$notes, 1)
    expect_true(file.exists(output[["model-svg"]]))
    session$setInputs(`model-m_clear` = 1)
    expect_length(state$notes, 0); expect_length(state$style, 0)
  })
})

test_that("indicators can be coloured one by one or with their construct", {
  m <- models$simple
  s <- pl_spec(m$constructs, m$paths, style = list(`i:comp_1` = list(color = "rose"), LIKE = list(color = "blue")))
  g <- diagram_graph(s)
  pal <- diagram_palette()
  bg <- function(id) g$nodes$color.background[g$nodes$id == id]
  expect_equal(bg("i:comp_1"), pal$rose[1])
  expect_equal(bg("i:comp_2"), "#f8fafc")
  expect_match(pl_diagram_svg(s), pal$rose[1], fixed = TRUE)
  expect_equal(pl_spec_from_json(pl_spec_to_json(s))$style[["i:comp_1"]]$color, "rose")
  shiny::testServer(app_server, {
    session$setInputs(`data-example` = 1, `data-missing` = "-99", `model-m_name` = "m", `model-m_example` = "simple")
    session$setInputs(`model-dbl` = list(node = "i:cusa"))
    session$setInputs(`model-i_color` = "green", `model-i_save` = 1)
    expect_equal(state$style[["i:cusa"]]$color, "green")
    session$setInputs(`model-dbl` = list(node = "LIKE"))
    session$setInputs(`model-e_name` = "LIKE", `model-e_mode` = "A", `model-e_ind` = paste0("like_", 1:3),
                      `model-e_color` = "violet", `model-e_icolor` = "construct", `model-e_save` = 1)
    expect_equal(vapply(paste0("i:like_", 1:3), function(k) state$style[[k]]$color, ""), rep("violet", 3), ignore_attr = TRUE)
    session$setInputs(`model-dbl` = list(node = "LIKE"))
    session$setInputs(`model-e_icolor` = "", `model-e_save` = 2)
    expect_null(state$style[["i:like_1"]])
    expect_equal(state$style$LIKE$color, "violet")
    session$setInputs(`model-undo` = 1)
    expect_equal(state$style[["i:like_1"]]$color, "violet")
  })
})
