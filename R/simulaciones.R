#' Simulación del teorema central del límite
#'
#' Toma muchas muestras de una población (que puede no ser normal), calcula la
#' media de cada una y dibuja el histograma de esas medias para varios tamaños
#' de muestra. Al crecer n, las medias se parecen cada vez más a la normal
#' \eqn{N(\mu, \sigma / \sqrt{n})} que predice el teorema (curva roja).
#'
#' Poblaciones: `"exponencial"` (μ = 1, σ = 1, muy asimétrica), `"uniforme"`
#' (0 a 1), `"poisson"` (λ = 1), `"bernoulli"` (p = 0.2), `"chi"` (2 gl) y
#' `"normal"` (μ = 0, σ = 1).
#'
#' @param poblacion Distribución de la población (ver arriba).
#' @param tamanos Tamaños de muestra a comparar.
#' @param repeticiones Número de muestras para cada tamaño.
#' @param semilla Número para que la simulación salga siempre igual
#'   (opcional).
#' @param color Color de las barras.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot`; el atributo `medias` tiene las medias simuladas.
#'
#' @examples
#' # 1) Población exponencial (asimétrica): las medias se vuelven normales
#' simular_tcl("exponencial", semilla = 1)
#'
#' # 2) Lanzar una moneda cargada (Bernoulli p = 0.2): proporción muestral
#' simular_tcl("bernoulli", tamanos = c(5, 20, 50, 200), semilla = 1)
#'
#' # 3) Población uniforme con más repeticiones
#' simular_tcl("uniforme", tamanos = c(1, 2, 5, 10), repeticiones = 5000, semilla = 1)
#'
#' @export
simular_tcl <- function(poblacion = "exponencial",
                        tamanos = c(1, 5, 10, 30),
                        repeticiones = 1000,
                        semilla = NULL,
                        color = "#9ecae1",
                        tema = "minimal") {
  poblaciones <- list(
    exponencial = list(r = function(n) stats::rexp(n, 1), mu = 1, sigma = 1, nombre = "exponencial (\u03bc = 1, \u03c3 = 1)"),
    uniforme = list(r = function(n) stats::runif(n), mu = 0.5, sigma = sqrt(1 / 12), nombre = "uniforme (0, 1)"),
    poisson = list(r = function(n) stats::rpois(n, 1), mu = 1, sigma = 1, nombre = "Poisson (\u03bb = 1)"),
    bernoulli = list(r = function(n) stats::rbinom(n, 1, 0.2), mu = 0.2, sigma = sqrt(0.16), nombre = "Bernoulli (p = 0.2)"),
    chi = list(r = function(n) stats::rchisq(n, 2), mu = 2, sigma = 2, nombre = "chi-cuadrado (2 gl)"),
    normal = list(r = function(n) stats::rnorm(n), mu = 0, sigma = 1, nombre = "normal (0, 1)")
  )
  if (!poblacion %in% names(poblaciones)) {
    stop("'poblacion' debe ser: '", paste(names(poblaciones), collapse = "', '"), "'", call. = FALSE)
  }
  if (!is.numeric(tamanos) || any(tamanos < 1)) stop("'tamanos' deben ser enteros >= 1", call. = FALSE)
  if (!is.null(semilla)) set.seed(semilla)
  pob <- poblaciones[[poblacion]]
  tamanos <- sort(unique(round(tamanos)))

  medias <- do.call(rbind, lapply(tamanos, function(n) {
    data.frame(n = n, media = vapply(seq_len(repeticiones), function(i) mean(pob$r(n)), numeric(1)))
  }))
  etiqueta <- function(n) paste0("n = ", n)
  medias$panel <- factor(etiqueta(medias$n), levels = etiqueta(tamanos))

  curvas <- do.call(rbind, lapply(tamanos, function(n) {
    de <- pob$sigma / sqrt(n)
    rango <- range(medias$media[medias$n == n])
    x <- seq(min(rango[1], pob$mu - 3.5 * de), max(rango[2], pob$mu + 3.5 * de), length.out = 300)
    data.frame(panel = etiqueta(n), x = x, y = stats::dnorm(x, pob$mu, de))
  }))
  curvas$panel <- factor(curvas$panel, levels = etiqueta(tamanos))

  g <- ggplot2::ggplot(medias, ggplot2::aes(x = .data$media)) +
    ggplot2::geom_histogram(ggplot2::aes(y = ggplot2::after_stat(density)), bins = 30,
                            fill = color, color = "white") +
    ggplot2::geom_line(data = curvas, ggplot2::aes(x = .data$x, y = .data$y),
                       color = "#d62728", linewidth = 0.9) +
    ggplot2::facet_wrap(~panel, scales = "free") +
    ggplot2::labs(title = "Teorema central del l\u00edmite",
                  subtitle = paste0("Poblaci\u00f3n ", pob$nombre, "; ", repeticiones,
                                    " muestras de cada tama\u00f1o"),
                  caption = "Curva roja: normal N(\u03bc, \u03c3/\u221an) que predice el teorema",
                  x = "Media muestral", y = "Densidad") +
    .tema_grafico(tema)
  attr(g, "medias") <- medias[, c("n", "media")]
  g
}

#' Simulación de la ley de los grandes números
#'
#' Lanza una moneda (o cualquier experimento con probabilidad de éxito `p`)
#' muchas veces y dibuja cómo la **frecuencia relativa** de éxitos se acerca a
#' `p` a medida que aumenta el número de lanzamientos.
#'
#' @param p Probabilidad de éxito (0.5 para una moneda justa).
#' @param lanzamientos Número de lanzamientos de cada serie.
#' @param series Número de series independientes que se dibujan.
#' @param semilla Número para que la simulación salga siempre igual (opcional).
#' @param escala_log Lógico. Eje x en escala logarítmica (se ve mejor el
#'   comienzo).
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot`; el atributo `datos` tiene las frecuencias.
#'
#' @examples
#' # 1) Moneda justa: tres series de 1000 lanzamientos
#' simular_lgn(p = 0.5, semilla = 1)
#'
#' # 2) Sacar un 6 con un dado (p = 1/6), 5 series de 5000 lanzamientos
#' simular_lgn(p = 1/6, lanzamientos = 5000, series = 5, semilla = 1)
#'
#' # 3) Escala normal en el eje x
#' simular_lgn(p = 0.5, escala_log = FALSE, semilla = 1)
#'
#' @export
simular_lgn <- function(p = 0.5,
                        lanzamientos = 1000,
                        series = 3,
                        semilla = NULL,
                        escala_log = TRUE,
                        tema = "minimal") {
  if (!is.numeric(p) || p < 0 || p > 1) stop("'p' debe estar entre 0 y 1", call. = FALSE)
  if (lanzamientos < 2) stop("'lanzamientos' debe ser al menos 2", call. = FALSE)
  if (!is.null(semilla)) set.seed(semilla)
  datos <- do.call(rbind, lapply(seq_len(series), function(s) {
    exitos <- stats::rbinom(lanzamientos, 1, p)
    data.frame(serie = paste("Serie", s), lanzamiento = seq_len(lanzamientos),
               frecuencia = cumsum(exitos) / seq_len(lanzamientos))
  }))
  g <- ggplot2::ggplot(datos, ggplot2::aes(x = .data$lanzamiento, y = .data$frecuencia,
                                           color = .data$serie)) +
    ggplot2::geom_hline(yintercept = p, linetype = "dashed", linewidth = 0.8) +
    ggplot2::geom_line(linewidth = 0.6, alpha = 0.85) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(title = "Ley de los grandes n\u00fameros",
                  subtitle = paste0("La frecuencia relativa de \u00e9xitos se acerca a p = ",
                                    signif(p, 4), " (l\u00ednea discontinua)"),
                  x = "N\u00famero de lanzamientos", y = "Frecuencia relativa de \u00e9xitos",
                  color = NULL) +
    .tema_grafico(tema) + ggplot2::theme(legend.position = "top")
  if (escala_log) g <- g + ggplot2::scale_x_log10()
  attr(g, "datos") <- datos
  g
}
