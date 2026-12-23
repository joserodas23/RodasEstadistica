#' Gráfico de una distribución con regiones de rechazo y valores críticos
#'
#' Dibuja la curva de densidad de la distribución Normal estándar (Z),
#' t de Student, Chi-cuadrado o F de Fisher y sombrea:
#'
#' * en rojo, la **región de rechazo** de H0 según el nivel de confianza y el
#'   tipo de prueba;
#' * en celeste, la **región de confianza** (solo con
#'   `tipo_prueba = "intervalo_confianza"`).
#'
#' Los valores críticos se marcan con líneas discontinuas. Si se indica el
#' estadístico de prueba (`valor_cal`), se dibuja en azul y el pie del gráfico
#' dice si **se rechaza o no se rechaza H0**.
#'
#' Los cuatro tipos de prueba sirven para las cuatro distribuciones. Por
#' ejemplo, la prueba de una varianza con Chi-cuadrado puede ser de cola
#' izquierda, de cola derecha o bilateral.
#'
#' @param distribucion `"z"`, `"t"`, `"chi"` o `"f"`.
#' @param nivel_confianza Número entre 0 y 1 (por ejemplo 0.95). El nivel de
#'   significancia es `alpha = 1 - nivel_confianza`.
#' @param tipo_prueba `"dos_colas"`, `"una_cola_derecha"`,
#'   `"una_cola_izquierda"` o `"intervalo_confianza"`. Si no se indica, es
#'   `"dos_colas"` para Z y t, y `"una_cola_derecha"` para Chi-cuadrado y F.
#' @param color_rechazo Color de la región de rechazo.
#' @param tamanio_texto Tamaño base del texto del gráfico.
#' @param gl Grados de libertad: un número para t y Chi-cuadrado, y
#'   `c(gl1, gl2)` para F. No se usa con Z.
#' @param valor_cal Estadístico de prueba calculado (opcional).
#' @param xlim_personalizado Límites del eje X, `c(min, max)` (opcional).
#' @param num_puntos Número de puntos con que se dibuja la curva.
#' @param rotar_etiquetas_x Lógico. Rota 45° los números del eje X.
#' @param tamanio_etiqueta_cal Tamaño de la etiqueta del valor calculado.
#'
#' @return Un objeto `ggplot`. Además lleva dos atributos útiles:
#'   `attr(p, "valores_criticos")` y, si se dio `valor_cal`,
#'   `attr(p, "rechaza_h0")` (`TRUE` / `FALSE`).
#'
#' @examples
#' # 1) Normal estándar, prueba bilateral al 95%: valores críticos ±1.96
#' graficar_distribucion("z", nivel_confianza = 0.95, tipo_prueba = "dos_colas")
#'
#' # 2) t de Student con 10 gl, cola derecha y estadístico calculado t = 2.5
#' graficar_distribucion("t", gl = 10, tipo_prueba = "una_cola_derecha", valor_cal = 2.5)
#'
#' # 3) Z de cola izquierda al 99% con un estadístico que NO cae en el rechazo
#' graficar_distribucion("z", nivel_confianza = 0.99,
#'                       tipo_prueba = "una_cola_izquierda", valor_cal = -1.2)
#'
#' # 4) Chi-cuadrado con 8 gl: prueba bilateral para una varianza
#' graficar_distribucion("chi", gl = 8, tipo_prueba = "dos_colas", valor_cal = 3.1)
#'
#' # 5) F de Fisher con (4, 20) gl, cola derecha (ANOVA)
#' graficar_distribucion("f", gl = c(4, 20), tipo_prueba = "una_cola_derecha",
#'                       valor_cal = 3.8)
#'
#' # 6) Intervalo de confianza del 90% con t de 15 gl
#' graficar_distribucion("t", gl = 15, nivel_confianza = 0.90,
#'                       tipo_prueba = "intervalo_confianza")
#'
#' # 7) Leer los valores críticos y la decisión desde el objeto
#' p <- graficar_distribucion("t", gl = 12, valor_cal = -2.4)
#' attr(p, "valores_criticos")
#' attr(p, "rechaza_h0")
#'
#' # 8) Cambiar colores y límites del eje X
#' graficar_distribucion("z", color_rechazo = "orange", xlim_personalizado = c(-3, 3))
#'
#' @export
graficar_distribucion <- function(distribucion = "z",
                                  nivel_confianza = 0.95,
                                  tipo_prueba = "dos_colas",
                                  color_rechazo = "red",
                                  tamanio_texto = 12,
                                  gl = NULL,
                                  valor_cal = NULL,
                                  xlim_personalizado = NULL,
                                  num_puntos = 1500,
                                  rotar_etiquetas_x = TRUE,
                                  tamanio_etiqueta_cal = 3.5) {

  # ---- 1. Validaciones ----
  distribucion <- tolower(distribucion)
  # En Chi-cuadrado y F lo habitual (ANOVA, independencia, bondad de ajuste) es
  # la cola derecha: es el valor por defecto si no se indica tipo_prueba
  if (missing(tipo_prueba) && distribucion %in% c("chi", "f")) {
    tipo_prueba <- "una_cola_derecha"
  }
  if (!distribucion %in% c("z", "t", "chi", "f")) {
    stop("'distribucion' debe ser 'z', 't', 'chi' o 'f'", call. = FALSE)
  }
  tipos <- c("dos_colas", "una_cola_derecha", "una_cola_izquierda", "intervalo_confianza")
  if (!tipo_prueba %in% tipos) {
    stop("'tipo_prueba' debe ser: '", paste(tipos, collapse = "', '"), "'", call. = FALSE)
  }
  if (!is.numeric(nivel_confianza) || length(nivel_confianza) != 1 ||
      nivel_confianza <= 0 || nivel_confianza >= 1) {
    stop("'nivel_confianza' debe ser un numero entre 0 y 1 (por ejemplo 0.95, no 95)", call. = FALSE)
  }
  if (!is.null(valor_cal) && (!is.numeric(valor_cal) || length(valor_cal) != 1)) {
    stop("'valor_cal' debe ser un solo numero", call. = FALSE)
  }
  if (!is.null(xlim_personalizado) &&
      (!is.numeric(xlim_personalizado) || length(xlim_personalizado) != 2 ||
       xlim_personalizado[1] >= xlim_personalizado[2])) {
    stop("'xlim_personalizado' debe ser c(min, max) con min < max", call. = FALSE)
  }
  n_gl <- switch(distribucion, z = 0, t = 1, chi = 1, f = 2)
  if (n_gl > 0) {
    nombre <- c(t = "t", chi = "Chi-cuadrado", f = "F")[distribucion]
    if (is.null(gl)) {
      stop("Debe indicar 'gl' (grados de libertad) para la distribucion ", nombre, call. = FALSE)
    }
    if (!is.numeric(gl) || length(gl) != n_gl || any(gl <= 0)) {
      stop(if (n_gl == 1) "'gl' debe ser un numero positivo"
           else "Para F, 'gl' debe ser c(gl1, gl2) con dos numeros positivos", call. = FALSE)
    }
  }

  # ---- 2. Funciones de la distribucion ----
  cola_unica <- distribucion %in% c("chi", "f")   # solo valores positivos
  dens <- switch(distribucion,
                 z = function(x) stats::dnorm(x),
                 t = function(x) stats::dt(x, df = gl),
                 chi = function(x) stats::dchisq(x, df = gl),
                 f = function(x) stats::df(x, df1 = gl[1], df2 = gl[2]))
  cuantil <- switch(distribucion,
                    z = function(p) stats::qnorm(p),
                    t = function(p) stats::qt(p, df = gl),
                    chi = function(p) stats::qchisq(p, df = gl),
                    f = function(p) stats::qf(p, df1 = gl[1], df2 = gl[2]))
  titulo <- switch(distribucion,
                   z = "Distribuci\u00f3n Normal est\u00e1ndar (Z)",
                   t = paste0("Distribuci\u00f3n t de Student (gl = ", gl, ")"),
                   chi = paste0("Distribuci\u00f3n Chi-cuadrado (gl = ", gl, ")"),
                   f = paste0("Distribuci\u00f3n F de Fisher (gl1 = ", gl[1], ", gl2 = ", gl[2], ")"))

  # ---- 3. Valores criticos ----
  alpha <- 1 - nivel_confianza
  valores_criticos <- switch(tipo_prueba,
                             dos_colas = cuantil(c(alpha / 2, 1 - alpha / 2)),
                             intervalo_confianza = cuantil(c(alpha / 2, 1 - alpha / 2)),
                             una_cola_derecha = cuantil(1 - alpha),
                             una_cola_izquierda = cuantil(alpha))
  valores_criticos <- round(valores_criticos, 4)

  # ---- 4. Limites del eje X ----
  if (!is.null(xlim_personalizado)) {
    xlim <- xlim_personalizado
  } else if (!cola_unica) {
    xlim <- c(-4, 4)
  } else if (distribucion == "chi") {
    xlim <- c(0, max(12, stats::qchisq(0.999, df = gl)))
  } else {
    xlim <- c(0, max(5, stats::qf(0.999, gl[1], gl[2]) * 1.2))
    if (all(gl >= 30)) xlim[2] <- min(xlim[2], max(2.5, stats::qf(0.9999, gl[1], gl[2])))
  }
  if (is.null(xlim_personalizado)) {
    xlim[2] <- max(xlim[2], valores_criticos * 1.1)
    if (!cola_unica) xlim[1] <- min(xlim[1], valores_criticos * 1.1)
    if (!is.null(valor_cal)) {
      if (valor_cal > xlim[2] * 0.95) xlim[2] <- valor_cal * 1.15
      if (!cola_unica && valor_cal < xlim[1] * 0.95) xlim[1] <- valor_cal * 1.15
    }
  }

  # ---- 5. Puntos de la curva ----
  x <- seq(xlim[1], xlim[2], length.out = num_puntos)
  if (cola_unica) {
    # mas puntos cerca de 0, donde la curva puede ser muy empinada
    x <- c(x, seq(max(xlim[1], 1e-6), min(1, xlim[2] / 3), length.out = round(num_puntos / 3)))
  }
  x <- sort(unique(c(x, valores_criticos[valores_criticos >= xlim[1] & valores_criticos <= xlim[2]])))
  y <- suppressWarnings(dens(x))
  validos <- is.finite(y)
  x <- x[validos]
  y <- y[validos]
  # recortar picos infinitos (Chi-cuadrado con gl = 1, F con gl1 = 1)
  # (el tope se fija respecto a la densidad en la mediana, para no aplanar curvas finitas)
  tope <- 20 * suppressWarnings(dens(cuantil(0.5)))
  if (is.finite(tope) && tope > 0) y <- pmin(y, tope)
  datos <- data.frame(x = x, y = y)
  y_max <- max(y)

  # ---- 6. Regiones ----
  rechazo <- switch(tipo_prueba,
                    dos_colas = list(c(xlim[1], valores_criticos[1]), c(valores_criticos[2], xlim[2])),
                    intervalo_confianza = list(c(xlim[1], valores_criticos[1]), c(valores_criticos[2], xlim[2])),
                    una_cola_derecha = list(c(valores_criticos, xlim[2])),
                    una_cola_izquierda = list(c(xlim[1], valores_criticos)))
  area <- function(rango, relleno) {
    d <- datos[datos$x >= rango[1] & datos$x <= rango[2], , drop = FALSE]
    if (nrow(d) < 2) return(NULL)
    ggplot2::geom_area(data = d, ggplot2::aes(x = .data$x, y = .data$y),
                       fill = relleno, alpha = 0.85)
  }

  p <- ggplot2::ggplot(datos, ggplot2::aes(x = .data$x, y = .data$y))
  if (tipo_prueba == "intervalo_confianza") {
    p <- p + area(valores_criticos, "lightblue")
  }
  for (r in rechazo) p <- p + area(r, color_rechazo)
  p <- p +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_hline(yintercept = 0, color = "black", linewidth = 0.8) +
    ggplot2::geom_vline(xintercept = valores_criticos, linetype = "dashed", linewidth = 0.8)

  # ---- 7. Decision ----
  rechaza <- NULL
  pie <- "RDS"
  if (!is.null(valor_cal)) {
    rechaza <- switch(tipo_prueba,
                      una_cola_derecha = valor_cal > valores_criticos,
                      una_cola_izquierda = valor_cal < valores_criticos,
                      valor_cal < valores_criticos[1] || valor_cal > valores_criticos[2])
    if (tipo_prueba == "intervalo_confianza") {
      pie <- paste0("Cal = ", sprintf("%.2f", valor_cal),
                    if (rechaza) " est\u00e1 fuera del intervalo" else " est\u00e1 dentro del intervalo",
                    "  |  RDS")
    } else {
      pie <- paste0("Decisi\u00f3n: Cal = ", sprintf("%.2f", valor_cal),
                    if (rechaza) " cae en la regi\u00f3n de rechazo: se rechaza H0"
                    else " no cae en la regi\u00f3n de rechazo: no se rechaza H0",
                    "  |  RDS")
    }
  }

  # ---- 8. Eje X, textos y tema ----
  breaks_x <- .crear_breaks(xlim, valores_criticos, valor_cal, incluir_cero = !cola_unica)
  subtitulo <- paste0("Nivel de confianza: ", nivel_confianza * 100, "%  (\u03b1 = ",
                      signif(alpha, 3), ")  -  ", gsub("_", " ", tipo_prueba))
  # Chi-cuadrado y F con gl pequenos tienen un pico enorme cerca de 0:
  # se recorta el eje Y para que se vean bien las colas
  limites_y <- NULL
  if (cola_unica) {
    tope_y <- 4 * dens(cuantil(0.5))
    if (y_max > tope_y) limites_y <- c(0, tope_y)
  }

  p <- p +
    ggplot2::labs(title = titulo, subtitle = subtitulo, x = NULL, y = "Densidad", caption = pie) +
    ggplot2::scale_x_continuous(breaks = breaks_x, labels = function(v) sprintf("%.2f", v)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.15))) +
    ggplot2::coord_cartesian(xlim = xlim, ylim = limites_y) +
    ggplot2::theme_minimal(base_size = tamanio_texto) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = tamanio_texto + 4, face = "bold", hjust = 0.5),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      axis.text.x = if (rotar_etiquetas_x) ggplot2::element_text(angle = 45, hjust = 1, vjust = 1)
                    else ggplot2::element_text(),
      panel.grid.major = ggplot2::element_line(color = "gray90"),
      panel.grid.minor = ggplot2::element_line(color = "gray95"),
      plot.margin = ggplot2::margin(20, 20, 20, 20),
      plot.caption = ggplot2::element_text(size = tamanio_texto - 3,
                                           color = if (is.null(valor_cal)) "gray50" else "black",
                                           hjust = 1)
    )

  # ---- 9. Valor calculado ----
  if (!is.null(valor_cal)) {
    ancho <- diff(xlim)
    x_etiqueta <- min(max(valor_cal, xlim[1] + ancho * 0.08), xlim[2] - ancho * 0.08)
    if (any(abs(valor_cal - valores_criticos) < ancho * 0.05)) {
      x_etiqueta <- x_etiqueta + ancho * 0.07 * ifelse(valor_cal >= mean(valores_criticos), 1, -1)
    }
    y_top <- if (is.null(limites_y)) y_max else limites_y[2]
    p <- p +
      ggplot2::geom_vline(xintercept = valor_cal, color = "blue", linewidth = 0.8) +
      ggplot2::annotate("label", x = x_etiqueta, y = y_top * 0.9,
                        label = paste("Cal =", sprintf("%.2f", valor_cal)),
                        color = "white", fill = "#0066cc", size = tamanio_etiqueta_cal,
                        fontface = "bold")
  }

  attr(p, "valores_criticos") <- valores_criticos
  attr(p, "rechaza_h0") <- rechaza
  p
}

# Elige los numeros del eje X: extremos, 0, valores criticos y valor calculado.
# Quita los que quedan demasiado cerca (menos del 6% del ancho del eje),
# conservando siempre los valores criticos y el valor calculado.
.crear_breaks <- function(xlim, valores_criticos, valor_cal = NULL, incluir_cero = TRUE) {
  distancia <- diff(xlim) * 0.06
  importantes <- valores_criticos
  # el valor calculado se omite del eje si esta pegado a un valor critico
  # (ya aparece en su etiqueta azul)
  if (!is.null(valor_cal) && all(abs(valor_cal - valores_criticos) >= distancia)) {
    importantes <- c(importantes, valor_cal)
  }
  otros <- c(xlim, if (incluir_cero) 0 else xlim[1])
  if (!incluir_cero && length(valores_criticos) == 1 && valores_criticos > 2) {
    otros <- c(otros, round(valores_criticos / 2, 1))
  }
  resultado <- importantes
  for (v in unique(otros)) {
    if (v >= xlim[1] && v <= xlim[2] && all(abs(v - resultado) >= distancia)) {
      resultado <- c(resultado, v)
    }
  }
  sort(unique(round(resultado, 2)))
}
