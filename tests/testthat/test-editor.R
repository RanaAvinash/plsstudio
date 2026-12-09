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
