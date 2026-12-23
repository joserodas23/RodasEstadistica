#' Tabla de contingencia con prueba chi-cuadrado y gráfico
#'
#' Cruza dos variables cualitativas (por ejemplo, sexo y satisfacción), muestra
#' las frecuencias con porcentajes por fila, por columna o del total, y estudia
#' si hay **asociación** entre ellas:
#'
#' * **Prueba chi-cuadrado de independencia** (H0: las variables son
#'   independientes). Si alguna frecuencia esperada es menor que 5 se avisa, y
#'   en tablas 2 × 2 se añade la prueba exacta de Fisher.
#' * **V de Cramér** (0 = sin asociación, 1 = asociación perfecta):
#'   \eqn{V = \sqrt{\chi^2 / (n (\min(f, c) - 1))}}. Orientación: < 0.1
#'   insignificante, 0.1-0.3 débil, 0.3-0.5 moderada, > 0.5 fuerte.
#'
#' @param x,y Vectores de las dos variables (filas y columnas de la tabla).
#' @param nombre_x,nombre_y Nombres de las variables (por defecto se toman de
#'   los argumentos).
#' @param porcentaje `"fila"` (por defecto), `"columna"`, `"total"` o `"ninguno"`.
#' @param prueba Lógico. Hace la prueba chi-cuadrado.
#' @param alfa Nivel de significación.
#' @param grafico `"agrupadas"`, `"apiladas"`, `"apiladas_100"` (porcentajes)
#'   o `"ninguno"`.
#' @param colores Colores para las categorías de `y` (ver [grafico_barras()]).
#' @param decimales Decimales de los porcentajes.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param titulo_tabla Título de la tabla.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los resultados.
#'
#' @return Un objeto `tabla_rodas` con `$tabla` (frecuencias, objeto `table`),
#'   `$porcentajes`, `$esperadas`, `$prueba` (chi-cuadrado, gl, p, V de
#'   Cramér), `$graficos`, `$kable` y `$nota`.
#'
#' @examples
#' # 1) Sexo por satisfacción, con porcentajes por fila
#' tabla_contingencia(encuesta$sexo, encuesta$satisfaccion)
#'
#' # 2) Porcentajes por columna y barras al 100%
#' tabla_contingencia(encuesta$ciudad, encuesta$satisfaccion,
#'                    porcentaje = "columna", grafico = "apiladas_100")
#'
#' # 3) Tabla 2 x 2 pequeña: se añade la prueba exacta de Fisher
#' fuma <- c(rep("Fuma", 8), rep("No fuma", 12))
#' tos  <- c("Si", "Si", "Si", "Si", "Si", "No", "No", "No",
#'           "Si", "No", "No", "No", "No", "No", "No", "No", "No", "Si", "No", "No")
#' tabla_contingencia(fuma, tos, nombre_x = "Tabaco", nombre_y = "Tos")
#'
#' # 4) Solo frecuencias, sin gráfico
#' tabla_contingencia(encuesta$sexo, encuesta$ciudad, porcentaje = "ninguno",
#'                    grafico = "ninguno")
#'
#' # 5) Usar los resultados
#' res <- tabla_contingencia(encuesta$sexo, encuesta$satisfaccion,
#'                           mostrar_tabla = FALSE, grafico = "ninguno")
#' res$prueba$p
#' res$prueba$v_cramer
#'
#' @export
tabla_contingencia <- function(x, y,
                               nombre_x = NULL,
                               nombre_y = NULL,
                               porcentaje = "fila",
                               prueba = TRUE,
                               alfa = 0.05,
                               grafico = "agrupadas",
                               colores = NULL,
                               decimales = 1,
                               formato_tabla = "html",
                               titulo_tabla = NULL,
                               mostrar_tabla = TRUE) {
  if (is.null(nombre_x)) nombre_x <- .nombre_argumento(substitute(x))
  if (is.null(nombre_y)) nombre_y <- .nombre_argumento(substitute(y))
  if (length(x) != length(y)) stop("'x' e 'y' deben tener la misma longitud", call. = FALSE)
  if (!porcentaje %in% c("fila", "columna", "total", "ninguno")) {
    stop("'porcentaje' debe ser 'fila', 'columna', 'total' o 'ninguno'", call. = FALSE)
  }
  if (!grafico %in% c("agrupadas", "apiladas", "apiladas_100", "ninguno")) {
    stop("'grafico' debe ser 'agrupadas', 'apiladas', 'apiladas_100' o 'ninguno'", call. = FALSE)
  }
  validos <- !is.na(x) & !is.na(y)
  fx <- if (is.factor(x)) droplevels(factor(x[validos], ordered = FALSE)) else factor(x[validos])
  fy <- if (is.factor(y)) droplevels(factor(y[validos], ordered = FALSE)) else factor(y[validos])
  if (nlevels(fx) < 2 || nlevels(fy) < 2) {
    stop("Cada variable necesita al menos 2 categorias", call. = FALSE)
  }
  tab <- table(fx, fy, dnn = c(nombre_x, nombre_y))
  n <- sum(tab)
  m <- stats::addmargins(tab)
  dimnames(m) <- list(c(levels(fx), "Total"), c(levels(fy), "Total"))
  porcentajes <- switch(porcentaje,
                        fila = sweep(m, 1, m[, ncol(m)], "/") * 100,
                        columna = sweep(m, 2, m[nrow(m), ], "/") * 100,
                        total = m / n * 100,
                        ninguno = NULL)

  # ---- Prueba -------------------------------------------------------------------
  res_prueba <- NULL
  nota <- NULL
  if (prueba) {
    chi <- suppressWarnings(stats::chisq.test(tab, correct = FALSE))
    esperadas <- chi$expected
    v <- sqrt(unname(chi$statistic) / (n * (min(dim(tab)) - 1)))
    fuerza <- .interpretar(v, c(0.1, 0.3, 0.5), c("insignificante", "d\u00e9bil", "moderada", "fuerte"))
    res_prueba <- list(chi2 = unname(chi$statistic), gl = unname(chi$parameter),
                       p = chi$p.value, v_cramer = v, esperadas_menores_5 = sum(esperadas < 5))
    decision <- if (chi$p.value < alfa) {
      sprintf("hay evidencia de asociaci\u00f3n entre '%s' y '%s'", nombre_x, nombre_y)
    } else {
      sprintf("no hay evidencia de asociaci\u00f3n entre '%s' y '%s' (son compatibles con la independencia)",
              nombre_x, nombre_y)
    }
    nota <- sprintf("Chi-cuadrado(%d) = %s, %s (\u03b1 = %s): %s. V de Cram\u00e9r = %s (asociaci\u00f3n %s).",
                    res_prueba$gl, .num(res_prueba$chi2, 2), .texto_p(chi$p.value), format(alfa),
                    decision, .num(v, 3), fuerza)
    if (any(esperadas < 5)) {
      nota <- paste0(nota, sprintf(" Aviso: %d celda(s) con frecuencia esperada menor que 5; la prueba chi-cuadrado puede no ser fiable.",
                                   sum(esperadas < 5)))
      if (all(dim(tab) == 2)) {
        fisher <- stats::fisher.test(tab)
        res_prueba$p_fisher <- fisher$p.value
        nota <- paste0(nota, " Prueba exacta de Fisher: ", .texto_p(fisher$p.value), ".")
      }
    }
  } else {
    esperadas <- NULL
  }

  # ---- Grafico ------------------------------------------------------------------
  graficos <- list()
  if (grafico != "ninguno") {
    df <- as.data.frame(tab, stringsAsFactors = FALSE)
    names(df) <- c("x", "y", "fi")
    df$x <- factor(df$x, levels = levels(fx))
    df$y <- factor(df$y, levels = levels(fy))
    df$pct <- df$fi / stats::ave(df$fi, df$x, FUN = sum) * 100
    paleta <- .colores_categorias(colores, levels(fy))
    if (!all(levels(fy) %in% names(paleta))) paleta <- stats::setNames(rep(unname(paleta), length.out = nlevels(fy)), levels(fy))
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, fill = .data$y))
    if (grafico == "agrupadas") {
      p <- p + ggplot2::geom_col(ggplot2::aes(y = .data$fi), position = ggplot2::position_dodge(width = 0.8),
                                 width = 0.75) +
        ggplot2::geom_text(ggplot2::aes(y = .data$fi, label = .data$fi),
                           position = ggplot2::position_dodge(width = 0.8), vjust = -0.4, size = 3.3) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.1))) +
        ggplot2::labs(y = "Frecuencia")
    } else if (grafico == "apiladas") {
      p <- p + ggplot2::geom_col(ggplot2::aes(y = .data$fi), width = 0.65) +
        ggplot2::geom_text(ggplot2::aes(y = .data$fi, label = ifelse(.data$fi > 0, .data$fi, "")),
                           position = ggplot2::position_stack(vjust = 0.5), size = 3.3) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
        ggplot2::labs(y = "Frecuencia")
    } else {
      p <- p + ggplot2::geom_col(ggplot2::aes(y = .data$pct), width = 0.65) +
        ggplot2::geom_text(ggplot2::aes(y = .data$pct, label = ifelse(.data$pct >= 4, paste0(round(.data$pct), "%"), "")),
                           position = ggplot2::position_stack(vjust = 0.5), size = 3.3) +
        ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"), expand = c(0, 0)) +
        ggplot2::labs(y = paste("% dentro de cada", nombre_x))
    }
    p <- p + ggplot2::scale_fill_manual(values = paleta, name = nombre_y) +
      ggplot2::labs(title = paste(nombre_x, "y", nombre_y), x = nombre_x,
                    subtitle = if (prueba) sprintf("Chi-cuadrado = %s, %s; V de Cram\u00e9r = %s",
                                                   .num(res_prueba$chi2, 2), .texto_p(res_prueba$p),
                                                   .num(res_prueba$v_cramer, 3)) else NULL) +
      .tema_grafico() + ggplot2::theme(legend.position = "top")
    graficos$barras <- p
  }

  # ---- Tabla --------------------------------------------------------------------
  kable <- NULL
  if (mostrar_tabla) {
    celdas <- matrix(format(as.vector(m)), nrow = nrow(m))
    if (!is.null(porcentajes)) {
      celdas <- matrix(sprintf("%s (%s%%)", as.vector(m), .num(as.vector(porcentajes), decimales)),
                       nrow = nrow(m))
    }
    mostrar <- data.frame(rownames(m), celdas, stringsAsFactors = FALSE, check.names = FALSE)
    nombres <- c(nombre_x, colnames(m))
    titulo <- if (is.null(titulo_tabla)) {
      paste0(nombre_x, " \u00d7 ", nombre_y,
             switch(porcentaje, fila = " (% por fila)", columna = " (% por columna)",
                    total = " (% del total)", ninguno = ""))
    } else titulo_tabla
    k <- .formatear_kable(mostrar, nombres_columnas = nombres,
                          alineacion = c("l", rep("c", ncol(m))), formato_tabla = formato_tabla,
                          titulo_tabla = titulo, color_total = "#eeeeee")
    if (formato_tabla %in% c("html", "latex")) {
      encabezado <- stats::setNames(c(1, nlevels(fy), 1), c(" ", nombre_y, " "))
      k <- kableExtra::add_header_above(k, encabezado, bold = TRUE)
      k <- kableExtra::column_spec(k, ncol(mostrar), bold = TRUE, background = "#eeeeee")
    }
    kable <- k
  }

  resultado <- .nueva_tabla_rodas(tabla = tab, porcentajes = porcentajes, esperadas = esperadas,
                                  prueba = res_prueba, kable = kable, graficos = graficos,
                                  nota = nota)
  if (mostrar_tabla) resultado else invisible(resultado)
}
