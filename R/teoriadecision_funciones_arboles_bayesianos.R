#
# ARBOLES DE DECISION BAYESIANOS: CONSTRUCCION, RESOLUCION Y TABLAS ------
#

## Puente entre los calculos bayesianos (distribuciones, VEX, entropia) y
## el mini-lenguaje de arboles (arb_D/arb_R/arb_P/arb_T). Construye el arbol
## de dos etapas del enunciado classico: sin estudio (a priori) frente a
## contratar un informador X (a posteriori), con el coste del estudio
## rebajado de los pagos de la rama "con estudio".


# Alternativas dominadas ------------

#' Alternativas dominadas en una tabla de valoraciones
#'
#' Detecta alternativas estrictamente dominadas por otra: hay otra
#' alternativa que es al menos tan buena en todos los estados y mejor en
#' alguno (para beneficios; se invierte la comparacion para costes). Estas
#' alternativas pueden eliminarse antes de dibujar el arbol.
#'
#' @param tv Matriz numerica de valoraciones (filas = alternativas,
#'   columnas = estados).
#' @param favorable Logico. `TRUE` para beneficios (se maximiza),
#'   `FALSE` para costes (se minimiza).
#'
#' @return Vector de caracteres con los nombres de las alternativas
#'   dominadas (vac\'io si no hay ninguna).
#'
#' @examples
#' tv <- matrix(c(-500, 200, 550,
#'                -600, 600, 1200,
#'                -300, 600, 1050), nrow = 3, byrow = TRUE)
#' rownames(tv) <- c("A1", "A2", "A3")
#' arboles_alternativas_dominadas(tv)
#'
#' @export
arboles_alternativas_dominadas = function(tv, favorable = TRUE) {
  stopifnot(is.matrix(tv), is.numeric(tv))
  sgn = if (favorable) 1 else -1
  v = sgn * tv
  dom = character()
  for (i in seq_len(nrow(v))) {
    for (j in seq_len(nrow(v))) {
      if (i == j) next
      if (all(v[j, ] >= v[i, ]) && any(v[j, ] > v[i, ])) {
        dom = c(dom, rownames(tv)[i])
        break
      }
    }
  }
  unique(dom)
}


# Construccion del arbol bayesiano ------------

#' Construye el arbol de decision bayesiano de dos etapas
#'
#' A partir de las probabilidades a priori de los estados, la verosimilitud
#' de la variable observadora `X` y la tabla de valoraciones, construye y
#' valida el arbol tipico de decision bayesiana:
#'
#' * `ND1` (ra\'iz): contratar o no el estudio;
#' * sin estudio: `ND2` decide entre alternativas con probabilidades a priori;
#' * con estudio: un nodo de azar `NX` con una rama por modalidad de `X`
#'   (probabilidad marginal `P(X_j)`), cada una lleva a un nodo de decision
#'   que usa las probabilidades a posteriori `P(E_i | X_j)`.
#'
#' El coste del estudio **no** es una rama: se resta de los pagos de todas
#' las hojas de la rama "con estudio" (como las probabilidades de esa rama
#' suman 1, es equivalente a restarlo en el nodo `NX`). En un problema de
#' costes (`favorable = FALSE`) los pagos se cambian de signo para que
#' `arboles_rollback()` pueda maximizar siempre.
#'
#' @param probs_estados Vector numerico con `P(E_i)` (debe sumar 1).
#' @param probs_X_cond_estados Matriz `P(X_j | E_i)`: una fila por estado,
#'   una columna por modalidad de `X`; cada fila debe sumar 1.
#' @param tv Matriz de valoraciones (filas = alternativas, columnas = estados).
#' @param coste_estudio Numerico no negativo: coste de contratar el estudio,
#'   en las mismas unidades que `tv`.
#' @param favorable Logico. `TRUE` beneficios (maximizar), `FALSE` costes
#'   (minimizar).
#' @param alternativas Subconjunto opcional de nombres (o indices) de
#'   alternativas a incluir; util tras eliminar dominadas.
#' @param nb_alt,nb_est,nb_X Vectores opcionales de nombres. Si faltan se
#'   toman de los `names`/`dimnames` de las entradas o se generan `A1`, `E1`,
#'   `X1`, ...
#' @param sin_estudio,con_estudio Etiquetas de las dos ramas de `ND1`.
#' @param nodos_cortos Logico. Si es `TRUE`, los nodos de azar se rotulan
#'   `NR1`, `NR2`, ... en lugar de `NR_ND2_A1`, etc. Da arboles mas
#'   compactos; el mapeo queda en `attr(tree, "bayes")$mapeo_nodos`.
#'
#' @return Objeto de clase `arbol_bayesiano` que hereda de `dtree` (por lo
#'   que sirve para `arboles_rollback()`, `arboles_to_dot()`,
#'   `arboles_draw_tree()`, ...). El atributo `bayes` guarda los datos
#'   utilizados, las probabilidades conjuntas, marginales y a posteriori.
#'
#' @examples
#' pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
#' pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
#'                dimnames = list(names(pE), c("X1", "X2")))
#' tv <- matrix(c(-500, 200, 550, -600, 600, 1200, -300, 600, 1050),
#'              nrow = 3, byrow = TRUE,
#'              dimnames = list(c("A1", "A2", "A3"), names(pE)))
#' tr <- arb_bayes_tree(pE, pXdE, tv[c("A2", "A3"), ], coste_estudio = 3)
#' arboles_rollback(tr)$rema   # 466.5
#'
#' @export
arb_bayes_tree = function(probs_estados, probs_X_cond_estados, tv,
                          coste_estudio = 0, favorable = TRUE,
                          alternativas = NULL,
                          nb_alt = NULL, nb_est = NULL, nb_X = NULL,
                          sin_estudio = "Sin estudio",
                          con_estudio = "Con estudio",
                          nodos_cortos = FALSE) {

  stopifnot(is.numeric(probs_estados), length(probs_estados) >= 1L,
            is.matrix(probs_X_cond_estados), is.numeric(probs_X_cond_estados),
            is.matrix(tv), is.numeric(tv),
            length(coste_estudio) == 1L, is.numeric(coste_estudio),
            is.finite(coste_estudio), coste_estudio >= 0)

  ne = length(probs_estados)
  nq = ncol(probs_X_cond_estados)
  if (nrow(probs_X_cond_estados) != ne)
    stop("`probs_X_cond_estados` debe tener una fila por estado (", ne, ")")
  if (ncol(tv) != ne)
    stop("`tv` debe tener una columna por estado (", ne, ")")
  if (abs(sum(probs_estados) - 1) > 1e-8)
    stop("`probs_estados` debe sumar 1 (suma ", sum(probs_estados), ")")
  if (any(abs(rowSums(probs_X_cond_estados) - 1) > 1e-8))
    stop("Cada fila de `probs_X_cond_estados` debe sumar 1")

  if (is.null(nb_est))
    nb_est = if (!is.null(names(probs_estados))) names(probs_estados) else
      paste0("E", seq_len(ne))
  if (is.null(nb_X))
    nb_X = if (!is.null(colnames(probs_X_cond_estados)))
      colnames(probs_X_cond_estados) else paste0("X", seq_len(nq))
  if (is.null(nb_alt))
    nb_alt = if (!is.null(rownames(tv))) rownames(tv) else
      paste0("A", seq_len(nrow(tv)))

  names(probs_estados) = nb_est
  rownames(probs_X_cond_estados) = nb_est
  colnames(probs_X_cond_estados) = nb_X
  rownames(tv) = nb_alt
  colnames(tv) = nb_est

  if (!is.null(alternativas)) {
    tv = tv[alternativas, , drop = FALSE]
    if (!is.null(rownames(tv)) && any(rownames(tv) == ""))
      rownames(tv) = paste0("A", seq_len(nrow(tv)))
  }

  conjunta = func_distribucion_conjunta(probs_estados, probs_X_cond_estados)
  marginal = func_distribucion_marginal_X(probs_estados, probs_X_cond_estados)
  posterior = func_distribucion_E_cond_X(probs_estados, probs_X_cond_estados)

  n_nodos = 0L
  mapeo = character()
  make_dec = function(id, probs, coste) {
    alts = rownames(tv)
    ramas = vector("list", length(alts))
    names(ramas) = alts
    for (k in seq_along(alts)) {
      hijos = vector("list", ne)
      names(hijos) = nb_est
      for (i in seq_len(ne)) {
        # Con favorable = FALSE se cambia el signo del pago: el rollback
        # maximiza siempre, y minimizar costes equivale a maximizar -costes.
        pago = if (favorable) tv[k, i] - coste else -(tv[k, i] + coste)
        hijos[[i]] = arb_P(probs[i], arb_T(pago))
      }
      id_largo = paste0("NR_", id, "_", alts[k])
      n_nodos <<- n_nodos + 1L
      id_riesgo = if (nodos_cortos) paste0("NR", n_nodos) else id_largo
      mapeo <<- c(mapeo, setNames(id_largo, id_riesgo))
      ramas[[k]] = do.call(arb_R, c(list(id_riesgo), hijos))
    }
    do.call(arb_D, c(list(id), ramas))
  }

  ramas_raiz = list()
  ramas_raiz[[1]] = make_dec("ND2", probs_estados, 0)
  ramas_X = vector("list", nq)
  names(ramas_X) = nb_X
  for (j in seq_len(nq))
    ramas_X[[j]] = arb_P(marginal[j],
                         make_dec(paste0("ND", 2L + j), posterior[, j],
                                  coste_estudio))
  ramas_raiz[[2]] = do.call(arb_R, c(list("NX"), ramas_X))
  names(ramas_raiz) = c(sin_estudio, con_estudio)
  root = do.call(arb_D, c(list("ND1"), ramas_raiz))

  tree = arboles_compile_tree(root)
  attr(tree, "bayes") = list(
    probs_estados = probs_estados, probs_X_cond_estados = probs_X_cond_estados,
    tv = tv, favorable = favorable, coste_estudio = coste_estudio,
    nb_alt = rownames(tv), nb_est = nb_est, nb_X = nb_X,
    etiquetas = c(sin_estudio = sin_estudio, con_estudio = con_estudio),
    probs_conjunta = conjunta, probs_marginal_X = marginal,
    probs_E_cond_X = posterior,
    mapeo_nodos = mapeo)
  class(tree) = c("arbol_bayesiano", class(tree))
  tree
}


# Extraccion de subarboles ------------

#' Extrae el subarbol que cuelga de un nodo
#'
#' Devuelve un `dtree` formado por un nodo y todos sus descendientes. Es
#' util para mostrar por separado, como en las transparencias clasicas, el
#' "estudio a priori" (nodo `ND2`) y el "estudio a posteriori" (nodo `NX`)
#' de un arbol bayesiano de dos etapas.
#'
#' @param tree Objeto de clase `dtree`.
#' @param id Identificador del nodo que sera la nueva raiz.
#'
#' @return Subarbol de clase `dtree` (validado).
#'
#' @examples
#' \dontrun{
#' tr <- arb_bayes_tree(pE, pXdE, tv)
#' priori = arboles_subarbol(tr, "ND2")
#' arboles_rollback(priori)$rema
#' }
#'
#' @export
arboles_subarbol = function(tree, id) {
  stopifnot(inherits(tree, "dtree"), length(id) == 1L,
            id %in% tree$nodes$id)
  ids = id
  repeat {
    nuevos = setdiff(tree$edges$to[tree$edges$from %in% ids], ids)
    if (!length(nuevos)) break
    ids = c(ids, nuevos)
  }
  nodes = tree$nodes[tree$nodes$id %in% ids, , drop = FALSE]
  edges = tree$edges[tree$edges$from %in% ids & tree$edges$to %in% ids, ,
                     drop = FALSE]
  pay = tree$payoff[names(tree$payoff) %in% ids]
  sub = structure(list(nodes = nodes, edges = edges, payoff = pay, root = id),
                  class = "dtree")
  arboles_validate_tree(sub)
  sub
}


# Regiones con color para el arbol bayesiano ------------

#' Regiones de color para el arbol bayesiano de dos etapas
#'
#' Prepara la lista de regiones que espera [arboles_to_dot()] para que
#' Graphviz dibuje con fondo de color suave las dos partes del arbol:
#' la rama «sin estudio» (a priori) y la rama «con estudio» (a
#' posteriori). Por defecto se usa amarillo claro para la primera y azul
#' claro para la segunda, como en las transparencias clasicas. El nodo
#' raiz queda fuera de las regiones.
#'
#' @param tree Arbol bayesiano (o cualquier `dtree` cuyo nodo raiz tenga
#'   dos ramas).
#' @param colores Vector de colores de relleno (se recicla si hacen falta
#'   mas regiones).
#' @param bordes Vector de colores de borde (se recicla).
#' @param etiquetas Etiquetas de las regiones. Si es `NULL` se toman de
#'   las etiquetas de las ramas del nodo raiz.
#'
#' @return Lista de regiones, cada una con `ids`, `color`, `border` y
#'   `label`.
#'
#' @examples
#' \dontrun{
#' tr <- arb_bayes_tree(pE, pXdE, tv)
#' regiones <- arboles_regiones_bayes(tr,
#'   etiquetas = c("Estudio a priori", "Estudio a posteriori"))
#' arboles_draw_tree(tr, "arbol.svg", regiones = regiones)
#' }
#'
#' @export
arboles_regiones_bayes = function(tree,
                                  colores = c("#fff4cc", "#e0f2fe"),
                                  bordes = c("#f0c674", "#93c5fd"),
                                  etiquetas = NULL) {
  stopifnot(inherits(tree, "dtree"))
  hijos = tree$edges$to[tree$edges$from == tree$root]
  if (length(hijos) < 2L)
    stop("El arbol debe tener al menos dos ramas en el nodo raiz")

  descendientes = function(id) {
    ids = id
    repeat {
      nuevos = setdiff(tree$edges$to[tree$edges$from %in% ids], ids)
      if (!length(nuevos)) break
      ids = c(ids, nuevos)
    }
    ids
  }

  if (is.null(etiquetas)) {
    etiquetas = tree$edges$label[tree$edges$from == tree$root &
                                 tree$edges$to %in% hijos]
    if (length(etiquetas) != length(hijos) || anyNA(etiquetas) ||
        any(!nzchar(etiquetas)))
      etiquetas = paste0("Region ", seq_along(hijos))
  }
  nr = length(hijos)
  colores = rep(colores, length.out = nr)
  bordes = rep(bordes, length.out = nr)
  etiquetas = rep(etiquetas, length.out = nr)

  lapply(seq_len(nr), function(k) {
    list(ids = descendientes(hijos[k]), color = colores[k],
         border = bordes[k], label = etiquetas[k])
  })
}


# Dibujo del arbol (resuelto o enunciado) ------------

#' Dibuja un arbol bayesiano resuelto o como enunciado
#'
#' Envoltorio de [arboles_draw_tree()] para arboles bayesianos. Con
#' `modo = "resuelto"` muestra las esperanzas (mu) y marca en rojo las
#' decisiones optimas. Con `modo = "enunciado"` dibuja solo la estructura
#' (cuadrados, circulos, triangulos, ramas y, si se piden, los fondos de
#' color), sin ningun calculo: util para entregar al alumno el esquema y
#' pedirle que obtenga las probabilidades y esperanzas.
#'
#' @param arbol Arbol devuelto por [arb_bayes_tree()] o
#'   `res$arbol` de [arboles_bayes_estudio()].
#' @param file Fichero de salida (`.svg` o `.png`).
#' @param modo `"resuelto"` (por defecto) o `"enunciado"`.
#' @param probs En el modo enunciado, que probabilidades de rama se
#'   conservan: `"dadas"` (solo las a priori; por defecto en ese modo),
#'   `"todas"` o `"ninguna"`. Las probabilidades marginales $P(X_j)$ y a
#'   posteriori P(E_i | X_j) se consideran calculos del alumno. Si es
#'   `NULL`, se usa `"dadas"` en el modo enunciado y `"todas"` en el
#'   resuelto.
#' @param regiones Regiones de color; si es `NULL` y `colorear` es `TRUE`,
#'   se generan con [arboles_regiones_bayes()].
#' @param colorear Logico: usar fondos a priori/a posteriori.
#' @param rankdir `"TB"` o `"LR"` (girado).
#' @param title Titulo opcional.
#' @param format Formato del fichero; `NULL` para deducirlo de la extension.
#' @param dpi Resolucion de los PNG.
#' @param ... Argumentos adicionales de [arboles_draw_tree()].
#'
#' @return `file`, invisiblemente.
#'
#' @examples
#' \dontrun{
#' tr <- arb_bayes_tree(pE, pXdE, tv)
#' arboles_bayes_draw(tr, "resuelto.svg", rankdir = "LR")
#' arboles_bayes_draw(tr, "enunciado.png", modo = "enunciado")
#' }
#'
#' @export
arboles_bayes_draw = function(arbol, file, modo = c("resuelto", "enunciado"),
                              probs = NULL,
                              regiones = NULL, colorear = TRUE,
                              rankdir = "TB", title = NULL,
                              format = NULL, dpi = 150, ...) {
  stopifnot(inherits(arbol, "dtree"))
  modo = match.arg(modo)
  if (is.null(probs)) probs = if (modo == "enunciado") "dadas" else "todas"
  probs = match.arg(probs, c("dadas", "todas", "ninguna"))
  meta = attr(arbol, "bayes")

  descendientes = function(id) {
    ids = id
    repeat {
      nuevos = setdiff(arbol$edges$to[arbol$edges$from %in% ids], ids)
      if (!length(nuevos)) break
      ids = c(ids, nuevos)
    }
    ids
  }

  tree = arbol
  if (modo == "enunciado" || probs != "todas") {
    hijos = arbol$edges$to[arbol$edges$from == arbol$root]
    if (length(hijos) >= 2L) {
      labs = arbol$edges$label[arbol$edges$from == arbol$root]
      sin = hijos[1L]
      con = hijos[2L]
      if (!is.null(meta$etiquetas)) {
        k = match(meta$etiquetas[c("sin_estudio", "con_estudio")], labs)
        if (!anyNA(k)) {
          sin = hijos[k[1]]
          con = hijos[k[2]]
        }
      }
      quitar = if (probs == "ninguna") c(descendientes(sin), descendientes(con))
                else if (probs == "dadas") descendientes(con)
                else character()
      if (length(quitar)) {
        idx = which(tree$edges$from %in% quitar & !is.na(tree$edges$prob))
        for (i in idx) {
          tree$edges$label[i] = trimws(strsplit(tree$edges$label[i], ",",
                                                fixed = TRUE)[[1]][1])
          tree$edges$prob[i] = NA_real_
        }
      }
    }
  }

  if (colorear && is.null(regiones) && !is.null(meta))
    regiones = arboles_regiones_bayes(arbol)

  args = list(tree = tree, file = file, title = title, rankdir = rankdir,
              show_values = (modo == "resuelto"),
              mark_optimal = (modo == "resuelto"),
              mark_starred = FALSE, regiones = regiones, dpi = dpi, ...)
  if (!is.null(format)) args$format = format
  do.call(arboles_draw_tree, args)
}


# Estudio bayesiano completo ------------

#' Estudio bayesiano completo con arbol, tablas y decision
#'
#' Combina [func_estudio_arbolbayesiano_completo()] con
#' [arb_bayes_tree()] y [arboles_rollback()]: resuelve el arbol por
#' induccion hacia atras, prepara las tablas del analisis (distribucion
#' conjunta/marginal/posterior, esperanzas, VEX por modalidad, entropia y
#' resumen economico) y determina si conviene contratar el estudio.
#'
#' @param probs_estados Vector numerico con `P(E_i)`.
#' @param probs_X_cond_estados Matriz `P(X_j | E_i)`.
#' @param tv Matriz de valoraciones (filas = alternativas).
#' @param coste_estudio Coste de la informacion adicional, en unidades de `tv`.
#' @param favorable Logico: `TRUE` beneficios, `FALSE` costes.
#' @param baselogaritmo Base de los logaritmos para la entropia (2 por defecto).
#' @param alternativas Subconjunto opcional de alternativas a conservar.
#' @param nb_alt,nb_est,nb_X Nombres opcionales.
#' @param sin_estudio,con_estudio Etiquetas de las ramas de `ND1`.
#' @param nodos_cortos Logico: pasar a [arb_bayes_tree()] para usar
#'   etiquetas `NR1`, `NR2`, ... en los nodos de azar.
#'
#' @return Lista de clase `estudio_bayesiano` con elementos:
#'   \describe{
#'     \item{arbol}{Arbol construido y validado (hereda de `dtree`).}
#'     \item{rollback}{Resultado de [arboles_rollback()].}
#'     \item{informe}{Resultado de `func_estudio_arbolbayesiano_completo()`.}
#'     \item{tablas}{Lista de data.frames: `probabilidades`, `esperanzas`,
#'       `mejor`, `vex`, `entropia` y `resumen`.}
#'     \item{regla}{Vector nombrado con la mejor alternativa tras cada `X_j`.}
#'     \item{decision}{Lista con `comprar`, `remasin`, `remacon`,
#'       `ganancia_neta` y `mensaje`.}
#'   }
#'
#' @examples
#' pE <- c(E1 = 0.3, E2 = 0.4, E3 = 0.3)
#' pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE,
#'                dimnames = list(names(pE), c("X1", "X2")))
#' tv <- matrix(c(-600, 600, 1200, -300, 600, 1050), nrow = 2, byrow = TRUE,
#'              dimnames = list(c("A2", "A3"), names(pE)))
#' res = arboles_bayes_estudio(pE, pXdE, tv, coste_estudio = 3)
#' res$decision$comprar       # TRUE
#' res$tablas$resumen
#'
#' @export
arboles_bayes_estudio = function(probs_estados, probs_X_cond_estados, tv,
                                 coste_estudio = 0, favorable = TRUE,
                                 baselogaritmo = 2, alternativas = NULL,
                                 nb_alt = NULL, nb_est = NULL, nb_X = NULL,
                                 sin_estudio = "Sin estudio",
                                 con_estudio = "Con estudio",
                                 nodos_cortos = FALSE) {

  args = list(probs_estados = probs_estados,
              probs_X_cond_estados = probs_X_cond_estados,
              tv = tv, coste_estudio = coste_estudio,
              favorable = favorable, alternativas = alternativas,
              nb_alt = nb_alt, nb_est = nb_est, nb_X = nb_X,
              sin_estudio = sin_estudio, con_estudio = con_estudio,
              nodos_cortos = nodos_cortos)
  tree = do.call(arb_bayes_tree, args)
  meta = attr(tree, "bayes")
  rb = arboles_rollback(tree)
  informe = func_estudio_arbolbayesiano_completo(
    probs_estados = meta$probs_estados,
    probs_X_cond_estados = meta$probs_X_cond_estados,
    tv = meta$tv, favorable = favorable, baselogaritmo = baselogaritmo,
    nb_alt = meta$nb_alt, nb_est = meta$nb_est, nb_X = meta$nb_X)
  bc = informe$informe_benefcostes
  en = informe$informe_entropia

  # --- Tabla de probabilidades: P(E), P(X|E), P(E,X) y P(E|X) ---
  tp = data.frame(Estado = meta$nb_est, check.names = FALSE)
  tp[["P(E)"]] = as.numeric(meta$probs_estados)
  for (j in seq_along(meta$nb_X)) {
    tp[[paste0("P(", meta$nb_X[j], "|E)")]] =
      as.numeric(meta$probs_X_cond_estados[, j])
    tp[[paste0("P(E,", meta$nb_X[j], ")")]] =
      as.numeric(meta$probs_conjunta[, j])
    tp[[paste0("P(E|", meta$nb_X[j], ")")]] =
      as.numeric(meta$probs_E_cond_X[, j])
  }

  # --- Esperanzas a priori y a posteriori ---
  te = data.frame(Alternativa = rownames(bc$mat_val_esperadas_aposteriori),
                  `A priori` = as.numeric(bc$val_esperadas_apriori),
                  check.names = FALSE)
  for (j in seq_along(meta$nb_X))
    te[[meta$nb_X[j]]] = as.numeric(bc$mat_val_esperadas_aposteriori[, j])
  # La mejor alternativa se presenta en su propia tabla para no convertir
  # a caracter las columnas numericas de `te`.
  tm = data.frame(
    Modalidad = c("A priori", meta$nb_X),
    `Mejor alternativa` = c(as.character(bc$mejor_alts_apriori[1]),
                            as.character(bc$mejor_alt_aposteriori)),
    `Esperanza` = c(as.numeric(bc$mejor_val_alt_apriori),
                    as.numeric(bc$mejor_val_alt_aposteriori)),
    check.names = FALSE)

  # --- Valor esperado de la informacion por modalidad ---
  vexi = as.data.frame(bc$valor_VEX_Xi, check.names = FALSE)
  tv_vex = data.frame(`Modalidad X` = rownames(vexi),
                      `P(X)` = as.numeric(bc$probs_marginal_X),
                      `Mejor alt.` = as.character(bc$mejor_alt_aposteriori),
                      REMAXi = as.numeric(vexi$REMAXi),
                      `RE(alt. a priori)` = as.numeric(vexi$REaltpriori),
                      VEXi = as.numeric(vexi$VEXi), check.names = FALSE)

  # --- Entropia ---
  te_ent = data.frame(Magnitud = c(
    "H(E)", paste0("H(E|", meta$nb_X, ")"), "H(E|X)",
    "I(E;X) = H(E) - H(E|X)", "Rc = I(E;X)/H(E)"),
    Valor = c(as.numeric(en$entropia_apriori),
              as.numeric(en$entropias_aposteriori),
              as.numeric(en$entropia_aposteriori),
              as.numeric(en$informacion_canal),
              as.numeric(en$coeficiente_redundancia)), check.names = FALSE)

  # --- Resumen economico y decision ---
  remasin = as.numeric(rb$values[["ND2"]])  # mejor valor sin estudio (a priori)
  # El valor de la rama con estudio se lee en el nodo NX; ya incluye el coste.
  remacon = as.numeric(rb$values[["NX"]])
  vex = as.numeric(bc$valor_VEX)
  neto = vex - coste_estudio
  comprar = neto > 1e-10
  tresumen = data.frame(
    Magnitud = c("REMA (sin estudio)",
                 "REII (con informacion perfecta)",
                 "VEX = REII - REMA",
                 "Coste del estudio",
                 "VEX - coste",
                 "Resultado esperado con estudio",
                 "Comprar la informacion?"),
    Valor = c(arboles_format_num(remasin), arboles_format_num(vex + remasin),
              arboles_format_num(vex), arboles_format_num(coste_estudio),
              arboles_format_num(neto), arboles_format_num(remacon),
              if (comprar) "SI" else "NO"), check.names = FALSE)

  regla = stats::setNames(as.character(bc$mejor_alt_aposteriori), meta$nb_X)
  mensaje = if (comprar) {
    paste0("Como el coste (", arboles_format_num(coste_estudio), ") es menor que el VEX (",
           arboles_format_num(vex), "), conviene contratar el estudio. Regla: ",
           paste(paste0(meta$nb_X, " -> ", regla), collapse = "; "), ".")
  } else {
    paste0("Como el coste (", arboles_format_num(coste_estudio), ") no es menor que el VEX (",
           arboles_format_num(vex), "), no conviene contratar el estudio: se elige ",
           as.character(bc$mejor_alts_apriori[1]), " a priori.")
  }

  res = list(arbol = tree, rollback = rb, informe = informe,
             tablas = list(probabilidades = tp, esperanzas = te,
                           mejor = tm, vex = tv_vex, entropia = te_ent,
                           resumen = tresumen),
             regla = regla,
             decision = list(comprar = comprar, remasin = remasin,
                             remacon = remacon, ganancia_neta = neto,
                             mensaje = mensaje))
  class(res) = "estudio_bayesiano"
  res
}


# Impresion resumida ------------

#' Imprime un estudio bayesiano
#'
#' @param x Objeto de clase `estudio_bayesiano`.
#' @param ... Argumentos ignorados.
#'
#' @return `x`, invisiblemente.
#'
#' @export
print.estudio_bayesiano = function(x, ...) {
  cat("Arbol de decision bayesiano\n")
  cat("----------------------------\n")
  cat(x$decision$mensaje, "\n")
  cat("\nTabla resumen:\n")
  print(x$tablas$resumen, row.names = FALSE)
  cat("\nRegla a posteriori:\n")
  print(x$regla)
  invisible(x)
}


# Tablas listas para Quarto (HTML + Typst) ------------

#' Emite una tabla lista para Quarto (HTML y Typst)
#'
#' Convierte un data.frame en una tabla markdown (que Pandoc transforma en
#' tabla HTML) y, envolviendola en bloques `content-visible`, en una tabla
#' Typst nativa (`#figure(table(...))`) para la salida PDF. Se usa dentro de
#' un chunk con `results: 'asis'`. Por defecto emite las dos versiones; con
#' `estilo = "md"` o `"typst"` emite solo una.
#'
#' @param x Data.frame (o matriz) a representar.
#' @param caption Titulo opcional de la tabla.
#' @param digits Digitos significativos para las columnas numericas.
#' @param estilo `"ambos"` (por defecto), `"md"` o `"typst"`.
#'
#' @return Invisible `NULL`; la tabla se escribe con `cat()`.
#'
#' @examples
#' \dontrun{
#' ```{r, results='asis'}
#' arboles_bayes_tabla(data.frame(E = c("E1", "E2"), P = c(0.3, 0.7)),
#'                     caption = "Probabilidades a priori")
#' ```
#' }
#'
#' @export
arboles_bayes_tabla = function(x, caption = NULL, digits = 6,
                               estilo = c("ambos", "md", "typst")) {
  estilo = match.arg(estilo)
  d = as.data.frame(x, stringsAsFactors = FALSE)
  nms = names(d)
  for (nm in nms) {
    if (is.numeric(d[[nm]]))
      d[[nm]] = arboles_format_num(d[[nm]], digits = digits)
    d[[nm]] = gsub("|", "\\|", as.character(d[[nm]]), fixed = TRUE)
    d[[nm]][is.na(d[[nm]])] = ""
  }

  # Markdown (HTML)
  md = c(paste0("| ", paste(nms, collapse = " | "), " |"),
         paste0("|", paste(rep("---", length(nms)), collapse = "|"), "|"))
  for (i in seq_len(nrow(d)))
    md = c(md, paste0("| ", paste(d[i, ], collapse = " | "), " |"))

  # Typst nativo
  cap = if (is.null(caption)) "" else arboles_esc_star(as.character(caption))
  t = c("#figure(", "  table(",
        sprintf("    columns: %d,", length(nms)),
        "    align: center + horizon,",
        "    stroke: 0.5pt,",
        paste0("    table.header(",
               paste(sprintf("[%s]", arboles_esc_star(nms)), collapse = ", "),
               "),"))
  for (i in seq_len(nrow(d)))
    t = c(t, paste0("    ",
                    paste(sprintf("[%s]", arboles_esc_star(d[i, ])),
                          collapse = ", "), ","))
  t = c(t, "  ),", sprintf("  caption: [%s],", cap), ")")

  out = character()
  if (estilo %in% c("md", "ambos")) {
    if (estilo == "ambos") out = c(out, "::: {.content-visible unless-format=\"typst\"}", "")
    out = c(out, md, "")
    if (!is.null(caption)) out = c(out, paste0("*", caption, "*"), "")
    if (estilo == "ambos") out = c(out, ":::")
  }
  if (estilo %in% c("typst", "ambos")) {
    if (estilo == "ambos")
      out = c(out, "", "::: {.content-visible when-format=\"typst\"}", "```{=typst}")
    out = c(out, t)
    if (estilo == "ambos") out = c(out, "```", ":::")
  }
  cat(paste(out, collapse = "\n"), "\n")
  invisible(NULL)
}


# Todas las tablas de un estudio ------------

#' Emite todas las tablas de un estudio bayesiano
#'
#' Atajo que aplica [arboles_bayes_tabla()] a cada una de las tablas
#' devueltas por [arboles_bayes_estudio()].
#'
#' @param res Resultado de [arboles_bayes_estudio()].
#' @param caption Prefijo para los titulos; se anade el nombre de cada tabla.
#' @param digits Digitos significativos.
#' @param estilo `"ambos"`, `"md"` o `"typst"` (ver [arboles_bayes_tabla()]).
#'
#' @return Invisible `NULL`.
#'
#' @examples
#' \dontrun{
#' ```{r, results='asis'}
#' arboles_bayes_tablas(res)
#' ```
#' }
#'
#' @export
arboles_bayes_tablas = function(res, caption = "", digits = 6,
                                estilo = c("ambos", "md", "typst")) {
  stopifnot(inherits(res, "estudio_bayesiano"))
  rotulos = c(probabilidades = "Distribucion de probabilidades",
              esperanzas = "Valoraciones esperadas",
              mejor = "Mejor alternativa segun la informacion disponible",
              vex = "Valor esperado de la informacion por modalidad",
              entropia = "Eficiencia de la informacion (entropia)",
              resumen = "Resumen economico y decision")
  for (nm in names(res$tablas)) {
    arboles_bayes_tabla(res$tablas[[nm]],
                        caption = paste(caption, rotulos[[nm]])[1],
                        digits = digits, estilo = estilo)
    cat("\n")
  }
  invisible(NULL)
}


# Tabla resumen de probabilidades con bloques de color ------------

#' Tabla resumen de probabilidades con bloques de color
#'
#' Emite, lista para Quarto, la tabla clásica del análisis bayesiano:
#' P(E_j), P(X_j | E_j), P(E_j,X_j) y P(E_j | X_j), con un
#' bloque de color distinto para cada grupo de columnas y la fila de
#' totales (marginales de $X$). Genera una tabla HTML con estilos en
#' línea y una tabla Typst nativa con `fill`, envueltas en bloques
#' `content-visible`, de modo que funciona con `format: html` y
#' `format: typst` en el mismo documento.
#'
#' @param res Resultado de [arboles_bayes_estudio()].
#' @param caption Titulo opcional de la tabla.
#' @param digits Digitos significativos para los numeros.
#'
#' @return Invisible `NULL`; la tabla se escribe con `cat()` (usar en un
#'   chunk con `results: 'asis'`).
#'
#' @examples
#' \dontrun{
#' ```{r, results='asis'}
#' arboles_bayes_tabla_prob(res)
#' ```
#' }
#'
#' @export
arboles_bayes_tabla_prob = function(res, caption = NULL, digits = 6) {
  stopifnot(inherits(res, "estudio_bayesiano"))
  meta = attr(res$arbol, "bayes")
  ne = length(meta$nb_est)
  nq = length(meta$nb_X)
  fmt = function(x) format(x, digits = digits, trim = TRUE, scientific = FALSE)
  nc = 2L + 2L * nq + nq

  cab = c("E_j", "P(E_j)",
          paste0("P(X", seq_len(nq), "|E_j)"),
          paste0("P(E_j,X", seq_len(nq), ")"),
          paste0("P(E_j|X", seq_len(nq), ")"))
  hdr = c("$E_j$", "$P(E_j)$",
          paste0("$P(X_", seq_len(nq), " | E_j)$"),
          paste0("$P(E_j,X_", seq_len(nq), ")$"),
          paste0("$P(E_j | X_", seq_len(nq), ")$"))
  cuerpo = matrix("", nrow = ne, ncol = nc)
  cuerpo[, 1] = meta$nb_est
  cuerpo[, 2] = fmt(as.numeric(meta$probs_estados))
  for (j in seq_len(nq)) {
    cuerpo[, 2L + j] = fmt(as.numeric(meta$probs_X_cond_estados[, j]))
    cuerpo[, 2L + nq + j] = fmt(as.numeric(meta$probs_conjunta[, j]))
    cuerpo[, 2L + 2L * nq + j] = fmt(as.numeric(meta$probs_E_cond_X[, j]))
  }
  total = c("", "1", rep("--", nq),
            paste0("P(X", seq_len(nq), ") = ",
                   fmt(as.numeric(meta$probs_marginal_X))),
            rep("1", nq))

  # --- HTML: tabla con fondos por bloque ---
  colores = c("transparent", "#bbf7d0", rep("#fecaca", nq),
              rep("#bfdbfe", nq), rep("#fde68a", nq))
  if (nq >= 2) colores[length(colores)] = "#f5d0fe"
  h = c('<table style="border-collapse:collapse;width:100%;text-align:center">',
        "<thead><tr>")
  for (k in seq_len(nc))
    h = c(h, sprintf('<th style="border:1px solid #334155;padding:4px">%s</th>', hdr[k]))
  h = c(h, "</tr></thead><tbody>")
  for (i in seq_len(ne)) {
    h = c(h, "<tr>")
    for (k in seq_len(nc))
      h = c(h, sprintf('<td style="background-color:%s;border:1px solid #334155;padding:4px">%s</td>',
                       colores[k], cuerpo[i, k]))
    h = c(h, "</tr>")
  }
  h = c(h, "<tr>")
  for (k in seq_len(nc))
    h = c(h, sprintf('<td style="background-color:%s;border:1px solid #334155;padding:4px"><em>%s</em></td>',
                     colores[k], total[k]))
  h = c(h, "</tr></tbody></table>")

  # --- Typst: #table con fill por bloque ---
  t = c("#figure(", "  table(", sprintf("    columns: %d,", nc),
        "    align: center + horizon,", "    stroke: 0.6pt,")
  t = c(t, "    fill: (x, y) => if y == 0 { white }",
        "      else if x == 1 { rgb(\"#bbf7d0\") }",
        sprintf("      else if x < %d { rgb(\"#fecaca\") }", 3L + nq - 1L),
        sprintf("      else if x < %d { rgb(\"#bfdbfe\") }", 3L + 2L * nq - 1L),
        sprintf("      else if x < %d { rgb(\"#fde68a\") }", 2L + 3L * nq - 1L),
        "      else { rgb(\"#f5d0fe\") },")
  t = c(t, paste0("    table.header(",
                  paste(sprintf("[%s]", hdr), collapse = ", "), "),"))
  for (i in seq_len(ne))
    t = c(t, paste0("    ",
                    paste(sprintf("[%s]", cuerpo[i, ]), collapse = ", "), ","))
  t = c(t, paste0("    ", paste(sprintf("[%s]", total), collapse = ", "), ","),
        "  ),", sprintf("  caption: [%s],",
                        if (is.null(caption)) "" else arboles_esc_star(caption)),
        ")")

  out = c("::: {.content-visible unless-format=\"typst\"}", "", h, "", ":::",
          "", "::: {.content-visible when-format=\"typst\"}", "```{=typst}",
          t, "```", ":::")
  cat(paste(out, collapse = "\n"), "\n")
  invisible(NULL)
}


# Arbol de probabilidades (probabilidad total y Bayes) ------------

#' Árbol de probabilidades para el teorema de Bayes
#'
#' Construye el árbol de dos etapas del teorema de la probabilidad total
#' y de Bayes: la raíz $\Omega$ se ramifica en los estados $E_i$ con
#' probabilidades a priori, y cada estado se ramifica en las modalidades
#' $X_j$ con las verosimilitudes $P(X_j\mid E_i)$. Cada terminal muestra
#' la probabilidad conjunta $P(E_i,X_j)$. La modalidad indicada en
#' `resaltar` se dibuja con fondo rosa, tal como en las transparencias
#' clásicas, para leer visualmente $P(X_j)=\sum_i P(E_i,X_j)$ y
#' $P(E_i\mid X_j)=P(E_i,X_j)/P(X_j)$.
#'
#' Devuelve además las distribuciones conjunta, marginal y a posteriori,
#' para su uso en tablas.
#'
#' @param probs_estados Vector numerico con `P(E_i)` (suma 1).
#' @param probs_X_cond_estados Matriz `P(X_j | E_i)`: una fila por estado,
#'   una columna por modalidad de `X` (cada fila suma 1).
#' @param resaltar Modalidad de `X` que se resalta (nombre o indice).
#'   `NULL` no resalta ninguna.
#' @param nb_est,nb_X Nombres opcionales de estados y modalidades.
#' @param digits Numero de decimales para las etiquetas.
#' @param titulo Titulo opcional del grafico.
#' @param file fichero de salida (`svg` o `png`). Si es `NULL` solo se
#'   devuelve el codigo DOT.
#' @param format Formato del fichero; se deduce de la extension.
#' @param rankdir `"LR"` (por defecto) o `"TB"`.
#' @param dpi Resolucion para PNG.
#'
#' @return Lista con `dot`, `probs_conjunta`, `probs_marginal_X`,
#'   `probs_E_cond_X` y `file` (si se dibujo).
#'
#' @examples
#' \dontrun{
#' pE <- c(0.3, 0.4, 0.3)
#' pXdE <- matrix(c(0.2, 0.8, 0.4, 0.6, 0.5, 0.5), nrow = 3, byrow = TRUE)
#' r <- arboles_probabilidad_bayes(pE, pXdE, resaltar = 1,
#'                                 file = "arbol_probabilidades.svg")
#' cat(r$dot)
#' }
#'
#' @export
arboles_probabilidad_bayes = function(probs_estados, probs_X_cond_estados,
                                      resaltar = NULL,
                                      nb_est = NULL, nb_X = NULL,
                                      digits = 2, titulo = NULL,
                                      file = NULL, format = c("svg", "png"),
                                      rankdir = "LR", dpi = 150) {
  stopifnot(is.numeric(probs_estados), length(probs_estados) >= 1L,
            is.matrix(probs_X_cond_estados), is.numeric(probs_X_cond_estados))
  ne = length(probs_estados)
  nq = ncol(probs_X_cond_estados)
  if (nrow(probs_X_cond_estados) != ne)
    stop("`probs_X_cond_estados` debe tener una fila por estado")
  if (abs(sum(probs_estados) - 1) > 1e-8)
    stop("`probs_estados` debe sumar 1")
  if (any(abs(rowSums(probs_X_cond_estados) - 1) > 1e-8))
    stop("Cada fila de `probs_X_cond_estados` debe sumar 1")

  if (is.null(nb_est))
    nb_est = if (!is.null(names(probs_estados))) names(probs_estados) else
      paste0("E", seq_len(ne))
  if (is.null(nb_X))
    nb_X = if (!is.null(colnames(probs_X_cond_estados)))
      colnames(probs_X_cond_estados) else paste0("X", seq_len(nq))
  names(probs_estados) = nb_est
  rownames(probs_X_cond_estados) = nb_est
  colnames(probs_X_cond_estados) = nb_X

  conjunta = func_distribucion_conjunta(probs_estados, probs_X_cond_estados)
  marginal = func_distribucion_marginal_X(probs_estados, probs_X_cond_estados)
  posterior = func_distribucion_E_cond_X(probs_estados, probs_X_cond_estados)

  if (!is.null(resaltar)) {
    if (is.numeric(resaltar)) resaltar = nb_X[resaltar]
    stopifnot(length(resaltar) == 1L, resaltar %in% nb_X)
  }

  fmt = function(x) format(x, digits = digits, trim = TRUE, scientific = FALSE)
  terminal = function(i, j) paste0("x", j, "_", i)
  L = c("digraph probabilidades {", paste0("  rankdir=", rankdir, ";"),
        '  graph [fontname="DejaVu Sans", bgcolor="white"];',
        '  node [fontname="DejaVu Sans", fontsize=12];',
        '  edge [fontname="DejaVu Sans", fontsize=11, arrowhead=none];')
  if (!is.null(titulo))
    L = c(L, sprintf('  labelloc=top; label="%s"; fontsize=14;', titulo))
  L = c(L, '  omega [label="\u03a9", shape=plaintext];')
  for (i in seq_len(ne)) {
    L = c(L, sprintf('  e%d [label="%s", shape=plaintext];', i, nb_est[i]))
    for (j in seq_len(nq)) {
      dest = terminal(i, j)
      etiqueta = sprintf("%s \u2261 %s", nb_X[j], fmt(conjunta[i, j]))
      if (!is.null(resaltar) && identical(nb_X[j], resaltar)) {
        L = c(L, sprintf(paste0('  %s [label="%s", shape=box, style=filled,',
                                ' fillcolor="#f4c2d7", color="#f4c2d7"];'),
                         dest, etiqueta))
      } else {
        L = c(L, sprintf('  %s [label="%s", shape=plaintext];', dest, etiqueta))
      }
    }
  }
  for (i in seq_len(ne)) {
    L = c(L, sprintf('  omega -> e%d [label="%s"];', i,
                     fmt(probs_estados[i])))
    for (j in seq_len(nq))
      L = c(L, sprintf('  e%d -> %s [label="%s"];', i, terminal(i, j),
                       fmt(probs_X_cond_estados[i, j])))
  }
  dot = paste(c(L, "}"), collapse = "\n")

  if (!is.null(file)) {
    if (missing(format)) {
      ext = tolower(sub("^.*\\.([^.]+)$", "\\1", basename(file)))
      if (ext %in% c("svg", "png")) format = ext
    }
    format = match.arg(format)
    if (Sys.which("dot") == "") stop("Graphviz (`dot`) no est\u00e1 en el PATH")
    dir = dirname(file)
    if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
    dot_file = sub("\\.[^.]+$", ".dot", file)
    writeLines(dot, dot_file)
    args = c(paste0("-T", format), dot_file, "-o", file)
    if (format == "png") args = c(paste0("-Gdpi=", dpi), args)
    if (system2("dot", args) != 0) stop("`dot` fall\u00f3 al dibujar el \u00e1rbol")
  }

  list(dot = dot, probs_conjunta = conjunta, probs_marginal_X = marginal,
       probs_E_cond_X = posterior, file = file)
}


# Magnitudes finales y esperanzas con la notacion del modelado ------------

#' Magnitudes finales de un estudio bayesiano
#'
#' Construye automaticamente la tabla de "magnitudes clave" que suele
#' cerrar la resolucion: resultado sin informacion, valor de alguna
#' alternativa concreta, VEIP, marginales de `X`, REII, VEX, coste del
#' estudio, ganancia neta, resultado con estudio y medidas de entropia.
#' Todos los valores monetarios se devuelven en unidades naturales
#' (beneficios o costes positivos, segun `favorable`), a diferencia de
#' los valores internos del `rollback`, que en costes son negativos.
#'
#' @param res Resultado de [arboles_bayes_estudio()].
#' @param veip Logico o numerico: `TRUE` (por defecto) calcula el VEIP
#'   con [func_VEIP_tv()]; `FALSE` o `NULL` lo omite; un numero lo usa
#'   directamente como VEIP en unidades naturales.
#' @param alternativas Nombres de alternativas para anadir su esperanza
#'   a priori (por ejemplo, una alternativa concreta de interes).
#'   `NULL` (por defecto) no anade ninguna.
#' @param modalidades_X Nombres de modalidades de `X` para anadir su
#'   probabilidad marginal. Por defecto se incluyen todas.
#' @param entropia Logico: incluir `H(E)`, `H(E|X)`, `I(E;X)` y `Rc (%)`.
#'
#' @return Data.frame con columnas `Magnitud` y `Valor` (numerico).
#'
#' @examples
#' pE <- c(hay = 0.35, no_hay = 0.65)
#' pXdE <- matrix(c(0.75, 0.25, 0.15, 0.85), nrow = 2, byrow = TRUE)
#' tv <- matrix(c(180, 180, 90, 300), nrow = 2, byrow = TRUE)
#' res <- arboles_bayes_estudio(pE, pXdE, tv, favorable = FALSE)
#' arboles_bayes_magnitudes(res, alternativas = "Esperar",
#'                          modalidades_X = "dice_hay")
#'
#' @export
arboles_bayes_magnitudes = function(res, veip = TRUE, alternativas = NULL,
                                    modalidades_X = NULL, entropia = TRUE) {
  stopifnot(inherits(res, "estudio_bayesiano"))
  meta = attr(res$arbol, "bayes")
  fav = isTRUE(meta$favorable)
  bc = res$informe$informe_benefcostes
  en = res$informe$informe_entropia

  if (is.null(modalidades_X)) modalidades_X = meta$nb_X
  stopifnot(all(modalidades_X %in% meta$nb_X))
  if (!is.null(alternativas)) {
    stopifnot(all(alternativas %in% rownames(meta$tv)))
  }

  RER_nat = as.numeric(bc$valor_RER)
  REII_nat = as.numeric(bc$valor_REII)
  VEX_nat = if (fav) as.numeric(bc$valor_VEX) else -as.numeric(bc$valor_VEX)
  coste = as.numeric(meta$coste_estudio)
  neto_nat = VEX_nat - coste
  con_nat = if (fav) as.numeric(res$decision$remacon) else -as.numeric(res$decision$remacon)

  mag = character()
  val = numeric()
  etiqueta = if (fav) "Beneficio esperado sin información (REMA)" else
    "Coste esperado sin información (REMA)"
  mag = c(mag, etiqueta); val = c(val, RER_nat)

  if (!is.null(alternativas)) {
    for (a in alternativas) {
      etiqueta = if (fav) paste0("E(", a, ") a priori") else
        paste0("Coste(", a, ") a priori")
      mag = c(mag, etiqueta)
      val = c(val, as.numeric(bc$val_esperadas_apriori[a]))
    }
  }

  if (!is.null(veip) && !identical(veip, FALSE)) {
    veip_nat = if (is.numeric(veip)) as.numeric(veip)[1] else {
      v = func_VEIP_tv(meta$tv, meta$probs_estados,
                       favorable = fav)$VEIP
      if (fav) as.numeric(v) else -as.numeric(v)
    }
    mag = c(mag, "VEIP (información perfecta)"); val = c(val, veip_nat)
  }

  for (x in modalidades_X) {
    mag = c(mag, paste0("P(", x, ")"))
    val = c(val, as.numeric(bc$probs_marginal_X[x]))
  }

  etiqueta = if (fav) "Beneficio esperado con información perfecta (REII)" else
    "Coste esperado con información perfecta (REII)"
  mag = c(mag, etiqueta); val = c(val, REII_nat)
  mag = c(mag, "VEX (máximo a pagar por el estudio)"); val = c(val, VEX_nat)
  mag = c(mag, "Coste del estudio"); val = c(val, coste)
  mag = c(mag, "VEX - coste (ganancia neta)"); val = c(val, neto_nat)
  etiqueta = if (fav) "Beneficio esperado con estudio (neto)" else
    "Coste esperado con estudio (neto)"
  mag = c(mag, etiqueta); val = c(val, con_nat)

  if (isTRUE(entropia)) {
    mag = c(mag, "H(E)", "H(E|X)", "I(E;X)", "Rc (%)")
    val = c(val, as.numeric(en$entropia_apriori),
            as.numeric(en$entropia_aposteriori),
            as.numeric(en$informacion_canal),
            100 * as.numeric(en$coeficiente_redundancia))
  }

  data.frame(Magnitud = mag, Valor = val, stringsAsFactors = FALSE,
             check.names = FALSE)
}

#' Emite la tabla de magnitudes finales lista para Quarto
#'
#' Atajo que construye la tabla con [arboles_bayes_magnitudes()] y la
#' emite con [arboles_bayes_tabla()] en Markdown (HTML) y Typst nativo.
#'
#' @param res Resultado de [arboles_bayes_estudio()].
#' @param caption Titulo opcional de la tabla.
#' @param digits Digitos significativos.
#' @param estilo `"ambos"` (por defecto), `"md"` o `"typst"`.
#' @param veip,alternativas,modalidades_X,entropia Argumentos pasados a
#'   [arboles_bayes_magnitudes()].
#'
#' @return Invisible `NULL`; la tabla se escribe con `cat()` (usar en un
#'   chunk con `results: 'asis'`).
#'
#' @examples
#' \dontrun{
#' ```{r, results='asis'}
#' arboles_bayes_tabla_resumen(res, caption = "Magnitudes clave")
#' ```
#' }
#'
#' @export
arboles_bayes_tabla_resumen = function(res, caption = NULL, digits = 6,
                                       estilo = c("ambos", "md", "typst"),
                                       veip = TRUE, alternativas = NULL,
                                       modalidades_X = NULL, entropia = TRUE) {
  estilo = match.arg(estilo)
  d = arboles_bayes_magnitudes(res, veip = veip, alternativas = alternativas,
                               modalidades_X = modalidades_X,
                               entropia = entropia)
  arboles_bayes_tabla(d, caption = caption, digits = digits, estilo = estilo)
  invisible(NULL)
}

#' Emite la tabla de esperanzas con la notacion del modelado
#'
#' A partir de `res` reconstruye la tabla de esperanzas a priori y a
#' posteriori con los nombres del modelado: primera columna de
#' alternativas, segunda con el valor a priori y una columna por
#' modalidad de `X` encabezada con `prefijo_post` mas el nombre de la
#' modalidad (por ejemplo, "Si anuncia plazas").
#'
#' @param res Resultado de [arboles_bayes_estudio()].
#' @param caption Titulo opcional de la tabla.
#' @param digits Digitos significativos.
#' @param estilo `"ambos"` (por defecto), `"md"` o `"typst"`.
#' @param nombre_priori Nombre de la columna a priori. Por defecto,
#'   "Beneficio esperado" o "Coste esperado" segun `favorable`.
#' @param prefijo_post Prefijo de las columnas a posteriori
#'   (por defecto `"Si "`).
#' @param primera_col Nombre de la primera columna (por defecto
#'   `"Alternativa"`).
#'
#' @return Invisible `NULL`; la tabla se escribe con `cat()`.
#'
#' @examples
#' \dontrun{
#' ```{r, results='asis'}
#' arboles_bayes_tabla_esperanzas(res, caption = "Costes esperados (euros)")
#' ```
#' }
#'
#' @export
arboles_bayes_tabla_esperanzas = function(res, caption = NULL, digits = 6,
                                          estilo = c("ambos", "md", "typst"),
                                          nombre_priori = NULL,
                                          prefijo_post = "Si ",
                                          primera_col = "Alternativa") {
  estilo = match.arg(estilo)
  stopifnot(inherits(res, "estudio_bayesiano"))
  meta = attr(res$arbol, "bayes")
  fav = isTRUE(meta$favorable)
  bc = res$informe$informe_benefcostes
  if (is.null(nombre_priori))
    nombre_priori = if (fav) "Beneficio esperado" else "Coste esperado"
  d = data.frame(Alternativa = rownames(bc$mat_val_esperadas_aposteriori),
                 check.names = FALSE)
  d[[nombre_priori]] = as.numeric(bc$val_esperadas_apriori)
  for (j in seq_along(meta$nb_X))
    d[[paste0(prefijo_post, meta$nb_X[j])]] =
      as.numeric(bc$mat_val_esperadas_aposteriori[, j])
  names(d)[1] = primera_col
  arboles_bayes_tabla(d, caption = caption, digits = digits, estilo = estilo)
  invisible(NULL)
}
