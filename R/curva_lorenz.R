#' Curva de Lorenz y coeficiente de Gini
#'
#' Mide la **desigualdad** en el reparto de una variable positiva (ingresos,
#' ventas, tierras...). La curva de Lorenz muestra qué porcentaje del total
#' acumula cada porcentaje de la población, ordenada de menor a mayor. Cuanto
#' más se aleja la curva de la diagonal (igualdad perfecta), más desigualdad.
#'
#' El **coeficiente de Gini** es el doble del área entre la diagonal y la curva:
#' 0 = todos tienen lo mismo, 1 = una sola persona lo tiene todo. Se calcula
#' como \eqn{G = \sum_i (2i - n - 1) x_{(i)} / (n \sum x)}.
#' Orientación: < 0.2 muy baja, 0.2-0.3 baja, 0.3-0.4 moderada, 0.4-0.5 alta,
#' > 0.5 muy alta.
#'
#' @param x Vector numérico no negativo.
#' @param grupo Vector opcional del mismo largo que `x`: una curva por grupo.
#' @param nombre_variable Nombre de la variable (por defecto se toma del argumento).
#' @param colores Colores de las curvas.
#' @param titulo Título del gráfico.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los resultados.
#'
#' @return Un objeto `tabla_rodas` con `$tabla` (Gini, % del total del 20% con
#'   menos y del 20% con más, y la razón entre ambos, por grupo), `$gini`,
#'   `$graficos`, `$kable` y `$nota`.
#'
#' @examples
#' # 1) Desigualdad del ingreso en la encuesta
#' curva_lorenz(encuesta$ingreso)
#'
#' # 2) Comparar ciudades
#' curva_lorenz(encuesta$ingreso, grupo = encuesta$ciudad)
#'
#' # 3) Ejemplo extremo: uno tiene casi todo
#' curva_lorenz(c(1, 1, 1, 1, 96), nombre_variable = "Riqueza")
#'
#' # 4) Solo el coeficiente
#' res <- curva_lorenz(encuesta$ingreso, mostrar_tabla = FALSE)
#' res$gini
#'
#' @export
curva_lorenz <- function(x,
                         grupo = NULL,
                         nombre_variable = NULL,
                         colores = NULL,
                         titulo = NULL,
                         tema = "minimal",
                         decimales = 3,
                         formato_tabla = "html",
                         mostrar_tabla = TRUE) {
  if (is.null(nombre_variable)) nombre_variable <- .nombre_argumento(substitute(x))
  if (!is.numeric(x)) stop("'x' debe ser numerico", call. = FALSE)
  if (any(x < 0, na.rm = TRUE)) stop("La curva de Lorenz necesita valores no negativos", call. = FALSE)
  .validar_grupo(grupo, length(x))
  g_vec <- if (is.null(grupo)) rep("Todos", length(x)) else grupo
  validos <- !is.na(x) & !is.na(g_vec)
  x <- x[validos]
  g_fac <- if (is.factor(g_vec)) droplevels(g_vec[validos]) else factor(g_vec[validos])

  curvas <- list()
  filas <- list()
  for (nivel in levels(g_fac)) {
    v <- sort(x[g_fac == nivel])
    n <- length(v)
    if (n < 2 || sum(v) == 0) stop("El grupo '", nivel, "' necesita al menos 2 datos con suma positiva",
                                   call. = FALSE)
    curvas[[nivel]] <- data.frame(g = nivel, pob = c(0, seq_len(n) / n),
                                  acum = c(0, cumsum(v) / sum(v)), stringsAsFactors = FALSE)
    filas[[nivel]] <- .resumen_desigualdad(v, nivel)
  }
  if (!is.null(grupo)) filas[["Total"]] <- .resumen_desigualdad(sort(x), "Total")
  tabla <- do.call(rbind, filas)
  rownames(tabla) <- NULL
  datos_curva <- do.call(rbind, curvas)
  datos_curva$g <- factor(datos_curva$g, levels = levels(g_fac))

  gini <- stats::setNames(tabla$gini, tabla$Grupo)
  g_total <- utils::tail(tabla$gini, 1)
  nivel_desig <- .interpretar(g_total, c(0.2, 0.3, 0.4, 0.5),
                              c("muy baja", "baja", "moderada", "alta", "muy alta"))
  ultimo <- tabla[nrow(tabla), ]
  nota <- sprintf(paste0("Gini = %s: desigualdad %s. El 20%% con menos %s tiene el %s%% del total ",
                         "y el 20%% con m\u00e1s tiene el %s%%."),
                  .num(g_total, 3), nivel_desig, nombre_variable,
                  .num(ultimo$inferior20, 1), .num(ultimo$superior20, 1))

  # ---- Grafico ------------------------------------------------------------------
  p <- ggplot2::ggplot(datos_curva, ggplot2::aes(x = .data$pob, y = .data$acum)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40")
  if (is.null(grupo)) {
    color <- if (is.null(colores)) "#4E79A7" else colores[1]
    p <- p +
      ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$acum, ymax = .data$pob), fill = color, alpha = 0.2) +
      ggplot2::geom_line(color = color, linewidth = 1.1) +
      ggplot2::annotate("label", x = 0.3, y = 0.75, label = paste("Gini =", .num(g_total, 3)),
                        size = 4, fill = "white")
  } else {
    paleta <- .colores_categorias(if (is.null(colores)) c("#4E79A7", "#E15759", "#59A14F", "#F28E2B", "#B07AA1", "#76B7B2") else colores, levels(g_fac))
    if (!all(levels(g_fac) %in% names(paleta))) {
      paleta <- stats::setNames(rep(unname(paleta), length.out = nlevels(g_fac)), levels(g_fac))
    }
    etiquetas <- sprintf("%s (Gini = %s)", levels(g_fac), .num(gini[levels(g_fac)], 3))
    p <- p + ggplot2::geom_line(ggplot2::aes(color = .data$g), linewidth = 1.1) +
      ggplot2::scale_color_manual(values = paleta, labels = etiquetas, name = NULL)
  }
  porcentaje <- function(v) paste0(v * 100, "%")
  p <- p +
    ggplot2::scale_x_continuous(labels = porcentaje, breaks = seq(0, 1, 0.2), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(labels = porcentaje, breaks = seq(0, 1, 0.2), expand = c(0, 0)) +
    ggplot2::coord_fixed() +
    ggplot2::labs(title = if (is.null(titulo)) paste("Curva de Lorenz de", nombre_variable) else titulo,
                  subtitle = sprintf("Gini = %s (desigualdad %s)", .num(g_total, 3), nivel_desig),
                  caption = "Diagonal = igualdad perfecta; \u00e1rea sombreada = desigualdad",
                  x = "% acumulado de la poblaci\u00f3n (de menor a mayor)",
                  y = paste("% acumulado de", nombre_variable)) +
    .tema_grafico(tema) +
    ggplot2::theme(legend.position = "top", plot.margin = ggplot2::margin(10, 15, 10, 10))

  kable <- NULL
  if (mostrar_tabla) {
    t <- tabla
    nombres <- c("Grupo", "n", "Media", "Gini", "% del 20% inferior", "% del 20% superior", "Raz\u00f3n S80/S20")
    if (is.null(grupo)) { t$Grupo <- NULL; nombres <- nombres[-1] }
    kable <- .kable_simple(t, titulo = paste("Desigualdad de", nombre_variable),
                           formato_tabla = formato_tabla, decimales = decimales,
                           nombres = nombres, fila_total = !is.null(grupo))
  }
  resultado <- .nueva_tabla_rodas(tabla = tabla, gini = gini, kable = kable,
                                  graficos = list(lorenz = p), nota = nota)
  if (mostrar_tabla) resultado else invisible(resultado)
}

# Gini y participaciones para un vector ordenado de menor a mayor
.resumen_desigualdad <- function(v, nombre) {
  n <- length(v)
  total <- sum(v)
  gini <- sum((2 * seq_len(n) - n - 1) * v) / (n * total)
  # Participacion del 20% inferior/superior por interpolacion de la curva de Lorenz
  curva <- stats::approxfun(c(0, seq_len(n) / n), c(0, cumsum(v) / total))
  inferior <- curva(0.2) * 100
  superior <- (1 - curva(0.8)) * 100
  data.frame(Grupo = nombre, n = n, media = mean(v), gini = gini,
             inferior20 = inferior, superior20 = superior,
             razon = if (inferior > 0) superior / inferior else NA_real_,
             stringsAsFactors = FALSE)
}
