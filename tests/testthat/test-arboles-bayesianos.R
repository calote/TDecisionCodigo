test_that("arb_bayes_tree construye el arbol del caso editorial", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-500, 200, 550, -600, 600, 1200, -300, 600, 1050),
               nrow = 3, byrow = TRUE,
               dimnames = list(c("A1", "A2", "A3"), names(pE)))

  expect_equal(arboles_alternativas_dominadas(tv), "A1")

  tr <- arb_bayes_tree(pE, pXdE, tv[c("A2", "A3"), ], coste_estudio = 3)
  expect_s3_class(tr, "dtree")
  rb <- arboles_rollback(tr)
  expect_equal(unname(rb$values[["ND2"]]), 465, tolerance = 1e-8)
  expect_equal(unname(rb$values[["NX"]]), 466.5, tolerance = 1e-8)
  expect_equal(unname(rb$rema), 466.5, tolerance = 1e-8)
  expect_equal(rb$optimal$ND1, "NX")
  expect_equal(rb$optimal$ND3, "NR_ND3_A2")
  expect_equal(rb$optimal$ND4, "NR_ND4_A3")
})

test_that("arboles_bayes_estudio reproduce VEX, regla y tablas", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
               dimnames = list(c("A2", "A3"), names(pE)))
  res <- arboles_bayes_estudio(pE, pXdE, tv, coste_estudio = 3)

  expect_equal(as.numeric(res$informe$informe_benefcostes$valor_VEX), 4.5)
  expect_equal(res$regla, c(X1 = "A2", X2 = "A3"))
  expect_true(res$decision$comprar)
  expect_equal(res$decision$ganancia_neta, 1.5, tolerance = 1e-8)
  expect_equal(nrow(res$tablas$probabilidades), 3L)
  expect_equal(res$tablas$resumen$Valor[res$tablas$resumen$Magnitud == "VEX = REII - REMA"], "4.5")
})

test_that("arboles_subarbol conserva los valores del arbol completo", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
               dimnames = list(c("A2", "A3"), names(pE)))
  tr <- arb_bayes_tree(pE, pXdE, tv, coste_estudio = 3)
  priori <- arboles_subarbol(tr, "ND2")
  posteriori <- arboles_subarbol(tr, "NX")
  expect_equal(unname(arboles_rollback(priori)$rema), 465, tolerance = 1e-8)
  expect_equal(unname(arboles_rollback(posteriori)$rema), 466.5, tolerance = 1e-8)
})

test_that("arboles_regiones_bayes separa a priori de a posteriori", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
               dimnames = list(c("A2", "A3"), names(pE)))
  tr <- arb_bayes_tree(pE, pXdE, tv, coste_estudio = 3)
  regiones <- arboles_regiones_bayes(tr, etiquetas = c("A priori", "A posteriori"))
  expect_length(regiones, 2L)
  expect_true("ND2" %in% regiones[[1]]$ids)
  expect_true("NX" %in% regiones[[2]]$ids)
  expect_false("ND1" %in% unlist(lapply(regiones, `[[`, "ids")))
  dot <- arboles_to_dot(tr, regiones = regiones)
  expect_match(dot, "subgraph cluster_1")
  expect_match(dot, "subgraph cluster_2")
  expect_match(dot, "fillcolor=\"#fff4cc\"")
})

test_that("arboles_bayes_draw genera la version enunciado sin calculos", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
               dimnames = list(c("A2", "A3"), names(pE)))
  tr <- arb_bayes_tree(pE, pXdE, tv, coste_estudio = 3)
  f <- tempfile(fileext = ".svg")
  arboles_bayes_draw(tr, f, modo = "enunciado", rankdir = "LR")
  dot <- readLines(sub("\\.[^.]+$", ".dot", f))
  expect_false(any(grepl("\u03bc =", dot, fixed = TRUE)))
  expect_false(any(grepl("color=red", dot, fixed = TRUE)))
  expect_false(any(grepl("0.162162", dot, fixed = TRUE)))  # posterior oculta
  expect_true(any(grepl("E1, 0.3", dot, fixed = TRUE)))    # priori conservada
  expect_true(any(grepl("rankdir=LR", dot, fixed = TRUE)))
})

test_that("arboles_bayes_tabla emite markdown y Typst", {
  out <- capture.output(arboles_bayes_tabla(data.frame(a = 1:2, b = c("x", "y")),
                                            caption = "Prueba"))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "content-visible unless-format")
  expect_match(txt, "content-visible when-format")
  expect_match(txt, "#figure\\(")
  expect_match(txt, "| a | b |", fixed = TRUE)
})

test_that("nodos_cortos y arboles_bayes_tabla_prob funcionan", {
  pE <- c(0.6, 0.4)
  pXdE <- matrix(c(0.8, 0.2, 0.1, 0.9), nrow = 2, byrow = TRUE)
  tv <- matrix(c(50, 10, 40, 20), nrow = 2, byrow = TRUE)
  res <- arboles_bayes_estudio(pE, pXdE, tv, nodos_cortos = TRUE)
  expect_true("NR1" %in% res$arbol$nodes$id)
  expect_equal(unname(res$rollback$rema), 36.4, tolerance = 1e-8)
  out <- capture.output(arboles_bayes_tabla_prob(res, caption = "Prueba"))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "content-visible unless-format")
  expect_match(txt, "content-visible when-format")
  expect_match(txt, "#fecaca")
  expect_match(txt, "#f5d0fe")
})

test_that("arboles_probabilidad_bayes dibuja el arbol y resalta", {
  pE <- c(0.3, 0.4, 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE)
  f <- tempfile(fileext = ".svg")
  r <- arboles_probabilidad_bayes(pE, pXdE, resaltar = "X1",
                                  nb_est = c("E1", "E2", "E3"),
                                  nb_X = c("X1", "X2"), file = f)
  expect_equal(as.numeric(r$probs_conjunta[1, ]), c(0.06, 0.24))
  expect_equal(unname(r$probs_marginal_X), c(0.37, 0.63), tolerance = 1e-8)
  dot <- paste(readLines(sub("\\.[^.]+$", ".dot", f)), collapse = "\n")
  expect_match(dot, "fillcolor=\"#f4c2d7\"")
  expect_match(dot, "X1 \\u2261|0.06|0.16", fixed = FALSE)
})

test_that("arboles_bayes_magnitudes generaliza la tabla final (costes)", {
  pB <- c(0.35, 0.65)
  names(pB) <- c("quedan", "no_quedan")
  xB <- matrix(c(0.75, 0.25, 0.15, 0.85), nrow = 2, byrow = TRUE,
               dimnames = list(names(pB), c("anuncia plazas", "anuncia sin plazas")))
  tvB <- matrix(c(180, 180, 90, 300), nrow = 2, byrow = TRUE,
                dimnames = list(c("Comprar", "Esperar"), names(pB)))
  resB <- arboles_bayes_estudio(pB, xB, tvB, coste_estudio = 0, favorable = FALSE)
  m <- arboles_bayes_magnitudes(resB, alternativas = "Esperar",
                                modalidades_X = "anuncia plazas")
  fila <- function(patron) m$Valor[grepl(patron, m$Magnitud, fixed = TRUE)]
  expect_equal(unname(fila("sin información")), 180)
  expect_equal(unname(fila("Coste(Esperar)")), 226.5)
  expect_equal(unname(fila("VEIP")), 31.5, tolerance = 1e-8)
  expect_equal(unname(fila("P(anuncia plazas)")), 0.36, tolerance = 1e-8)
  expect_equal(unname(fila("con estudio (neto)")), 168.075, tolerance = 1e-8)
  expect_equal(unname(fila("VEX (máximo")), 11.925, tolerance = 1e-8)
  expect_equal(unname(fila("Rc (%)")), 28.08571, tolerance = 1e-4)
})

test_that("arboles_bayes_magnitudes generaliza la tabla final (beneficios)", {
  pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
  pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
                 dimnames = list(names(pE), c("X1", "X2")))
  tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
               dimnames = list(c("A2", "A3"), names(pE)))
  res <- arboles_bayes_estudio(pE, pXdE, tv, coste_estudio = 3)
  m <- arboles_bayes_magnitudes(res, alternativas = "A2", modalidades_X = "X1")
  fila <- function(patron) m$Valor[grepl(patron, m$Magnitud, fixed = TRUE)]
  expect_equal(unname(fila("sin información")), 465)
  expect_equal(unname(fila("E(A2)")), 420)
  expect_equal(unname(fila("VEIP")), 45, tolerance = 1e-8)
  expect_equal(unname(fila("P(X1)")), 0.37, tolerance = 1e-8)
  expect_equal(unname(fila("VEX (máximo")), 4.5, tolerance = 1e-8)
  expect_equal(unname(fila("con estudio (neto)")), 466.5, tolerance = 1e-8)
})

test_that("arboles_bayes_tabla_resumen y tabla_esperanzas emiten la notación del modelado", {
  pB <- c(0.35, 0.65)
  names(pB) <- c("quedan", "no_quedan")
  xB <- matrix(c(0.75, 0.25, 0.15, 0.85), nrow = 2, byrow = TRUE,
               dimnames = list(names(pB), c("anuncia plazas", "anuncia sin plazas")))
  tvB <- matrix(c(180, 180, 90, 300), nrow = 2, byrow = TRUE,
                dimnames = list(c("Comprar", "Esperar"), names(pB)))
  resB <- arboles_bayes_estudio(pB, xB, tvB, coste_estudio = 0, favorable = FALSE)
  out <- capture.output(arboles_bayes_tabla_resumen(
    resB, caption = "Magnitudes clave", estilo = "md",
    alternativas = "Esperar", modalidades_X = "anuncia plazas"))
  txt <- paste(out, collapse = "\n")
  expect_match(txt, "Coste esperado sin información", fixed = TRUE)
  expect_match(txt, "226.5", fixed = TRUE)
  expect_match(txt, "Magnitudes clave", fixed = TRUE)
  out2 <- capture.output(arboles_bayes_tabla_esperanzas(
    resB, caption = "Costes esperados (euros)", estilo = "md"))
  txt2 <- paste(out2, collapse = "\n")
  expect_match(txt2, "Si anuncia plazas", fixed = TRUE)
  expect_match(txt2, "Si anuncia sin plazas", fixed = TRUE)
  expect_match(txt2, "146.875", fixed = TRUE)
})

test_that("fnum formatea sin notación científica ni espacios", {
  expect_equal(fnum(0.1621622), format(0.1621622, digits = 6, trim = TRUE, scientific = FALSE))
  expect_equal(fnum(12200), "12200")
  expect_equal(fnum(c(0.37, 0.63), digits = 4), c("0.37", "0.63"))
})
