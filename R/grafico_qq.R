#' Gráfico Q-Q de normalidad con banda de confianza
#'
#' Compara los datos con lo que se esperaría si vinieran de una distribución
#' normal. Si los puntos siguen la recta (y quedan dentro de la banda), los
#' datos son compatibles con la normalidad. Los puntos fuera de la banda se
#' marcan en rojo. Se añade la prueba de Shapiro-Wilk.
#'
#' Formas típicas: puntos en forma de "S" = colas pesadas o ligeras; curva
#' hacia arriba en los extremos = asimetría positiva (cola a la derecha).
#'
#' @param x Vector numérico.
#' @param grupo Vector opcional del mismo largo que `x`: un panel por grupo.
#' @param banda Lógico. Dibuja la banda de confianza.
#' @param nivel_confianza Nivel de la banda (0.95 por defecto).
#' @param prueba Lógico. Muestra la prueba de Shapiro-Wilk.
#' @param color Color de los puntos.
#' @param titulo Título del gráfico.
#' @param nombre_variable Nombre de la variable (por defecto se toma del argumento).
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot`; el atributo `shapiro` tiene el resultado de la
#'   prueba por grupo.
#'
#' @seealso [anova_grupos()], que lo usa para los residuos.
#'
#' @examples
#' # 1) Estatura: compatible con la normal
#' grafico_qq(encuesta$estatura)
#'
#' # 2) Ingreso: asimetría positiva (se curva hacia arriba)
#' grafico_qq(encuesta$ingreso)
#'
#' # 3) Un panel por sexo
#' grafico_qq(encuesta$peso, grupo = encuesta$sexo)
#'
#' # 4) Sin banda ni prueba
#' grafico_qq(encuesta$edad, banda = FALSE, prueba = FALSE)
#'
#' @export
grafico_qq <- function(x,
                       grupo = NULL,
                       banda = TRUE,
                       nivel_confianza = 0.95,
                       prueba = TRUE,
                       color = "#4E79A7",
                       titulo = NULL,
                       nombre_variable = NULL,
                       tema = "minimal") {
  if (is.null(nombre_variable)) nombre_variable <- .nombre_argumento(substitute(x))
  if (!is.numeric(x)) stop("'x' debe ser numerico", call. = FALSE)
  .validar_grupo(grupo, length(x))
  g_vec <- if (is.null(grupo)) rep("Todos", length(x)) else grupo
  validos <- !is.na(x) & !is.na(g_vec)
  x <- x[validos]
  g_vec <- g_vec[validos]
  g_fac <- if (is.factor(g_vec)) droplevels(g_vec) else factor(g_vec)
  z_crit <- stats::qnorm(1 - (1 - nivel_confianza) / 2)

  partes <- list()
  pruebas <- list()
  for (nivel in levels(g_fac)) {
    v <- sort(x[g_fac == nivel])
    n <- length(v)
    if (n < 3) stop("El grupo '", nivel, "' tiene menos de 3 datos", call. = FALSE)
    pr <- stats::ppoints(n)
    teorico <- stats::qnorm(pr)
    q <- stats::quantile(v, c(0.25, 0.75), names = FALSE)
    pendiente <- diff(q) / diff(stats::qnorm(c(0.25, 0.75)))
    intercepto <- q[1] - pendiente * stats::qnorm(0.25)
    ajuste <- intercepto + pendiente * teorico
    ee <- pendiente / stats::dnorm(teorico) * sqrt(pr * (1 - pr) / n)
    sw <- if (n <= 5000 && stats::sd(v) > 0) stats::shapiro.test(v) else NULL
    etiqueta <- nivel
    if (prueba && !is.null(sw)) {
      etiqueta <- sprintf("%s (W = %s, %s)", nivel, .num(sw$statistic, 3), .texto_p(sw$p.value))
    }
    if (is.null(grupo)) etiqueta <- "Todos"
    partes[[nivel]] <- data.frame(panel = etiqueta, teorico = teorico, muestra = v,
                                  ajuste = ajuste, inf = ajuste - z_crit * ee,
                                  sup = ajuste + z_crit * ee, stringsAsFactors = FALSE)
    pruebas[[nivel]] <- data.frame(Grupo = nivel, n = n,
                                   W = if (is.null(sw)) NA else unname(sw$statistic),
                                   p = if (is.null(sw)) NA else sw$p.value)
  }
  datos <- do.call(rbind, partes)
  datos$panel <- factor(datos$panel, levels = unique(datos$panel))
  datos$fuera <- datos$muestra < datos$inf | datos$muestra > datos$sup
  shapiro <- do.call(rbind, pruebas)
  rownames(shapiro) <- NULL

  subtitulo <- NULL
  if (prueba && is.null(grupo) && !is.na(shapiro$p[1])) {
    conclusion <- if (shapiro$p[1] < 0.05) "se rechaza la normalidad" else
      "no se rechaza la normalidad"
    subtitulo <- sprintf("Shapiro-Wilk: W = %s, %s (%s, \u03b1 = 0.05)",
                         .num(shapiro$W[1], 3), .texto_p(shapiro$p[1]), conclusion)
  }

  g <- ggplot2::ggplot(datos, ggplot2::aes(x = .data$teorico, y = .data$muestra))
  if (banda) {
    g <- g + ggplot2::geom_ribbon(ggplot2::aes(ymin = .data$inf, ymax = .data$sup),
                                  fill = "grey85", alpha = 0.7)
  }
  g <- g +
    ggplot2::geom_line(ggplot2::aes(y = .data$ajuste), color = "grey30", linewidth = 0.8) +
    ggplot2::geom_point(ggplot2::aes(color = banda & .data$fuera), size = 1.8, alpha = 0.8) +
    ggplot2::scale_color_manual(values = c(`FALSE` = color, `TRUE` = "#d62728"), guide = "none") +
    ggplot2::labs(title = if (is.null(titulo)) paste("Gr\u00e1fico Q-Q normal de", nombre_variable) else titulo,
                  subtitle = subtitulo,
                  caption = if (banda) sprintf("Banda de confianza del %s%%; puntos rojos = fuera de la banda",
                                               format(nivel_confianza * 100)) else NULL,
                  x = "Cuantiles te\u00f3ricos (normal est\u00e1ndar)", y = "Cuantiles de la muestra") +
    .tema_grafico(tema)
  if (!is.null(grupo)) g <- g + ggplot2::facet_wrap(~panel, scales = "free_y")
  attr(g, "shapiro") <- shapiro
  g
}
