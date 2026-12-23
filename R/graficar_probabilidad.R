#' Probabilidades (áreas) de distribuciones continuas con gráfico
#'
#' Sombrea el área bajo la curva y calcula la probabilidad. También hace el
#' cálculo inverso: dada una probabilidad, encuentra el valor (percentil).
#'
#' Distribuciones: `"normal"` (con `media` y `de`), `"t"` (`gl`), `"chi"`
#' (`gl`), `"f"` (`gl = c(gl1, gl2)`), `"exponencial"` (`tasa`) y
#' `"uniforme"` (`minimo`, `maximo`).
#'
#' Tipos (`tipo`):
#' * `"menor"`: P(X < a)
#' * `"mayor"`: P(X > a)
#' * `"entre"`: P(a < X < b)
#' * `"fuera"`: P(X < a) + P(X > b)
#'
#' En lugar de `a` (y `b`) se puede dar `probabilidad`: con `"menor"` se busca el
#' valor que deja esa probabilidad a la izquierda, con `"mayor"` a la derecha, y
#' con `"entre"` / `"fuera"` se buscan los dos valores que dejan esa
#' probabilidad en el centro / repartida en las dos colas.
#'
#' @param distribucion `"normal"`, `"t"`, `"chi"`, `"f"`, `"exponencial"` o `"uniforme"`.
#' @param media,de Media y desviación estándar de la normal.
#' @param gl Grados de libertad (dos valores para la F).
#' @param tasa Tasa \eqn{\lambda} de la exponencial (media = 1 / tasa).
#' @param minimo,maximo Límites de la uniforme.
#' @param tipo `"menor"`, `"mayor"`, `"entre"` o `"fuera"`.
#' @param a,b Valores de corte.
#' @param probabilidad Probabilidad conocida para el cálculo inverso.
#' @param color,color_resaltado Colores de la curva y del área.
#' @param titulo Título (por defecto, la distribución y sus parámetros).
#' @param decimales Decimales que se muestran.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot` con los atributos `probabilidad` y `valores`
#'   (los cortes usados): `attr(g, "probabilidad")`.
#'
#' @seealso [graficar_discreta()], [graficar_distribucion()] para pruebas de
#'   hipótesis.
#'
#' @examples
#' # 1) Normal estándar: P(Z < 1.96)
#' graficar_probabilidad("normal", tipo = "menor", a = 1.96)
#'
#' # 2) Estaturas N(165, 8): probabilidad de medir entre 160 y 175 cm
#' graficar_probabilidad("normal", media = 165, de = 8, tipo = "entre", a = 160, b = 175)
#'
#' # 3) Probabilidad de superar 180 cm
#' graficar_probabilidad("normal", media = 165, de = 8, tipo = "mayor", a = 180)
#'
#' # 4) Cálculo inverso: estatura que deja al 90% por debajo (percentil 90)
#' graficar_probabilidad("normal", media = 165, de = 8, tipo = "menor", probabilidad = 0.90)
#'
#' # 5) Los dos valores t que dejan el 95% central con 12 gl
#' graficar_probabilidad("t", gl = 12, tipo = "entre", probabilidad = 0.95)
#'
#' # 6) Exponencial: un foco dura en promedio 1000 h; P(dure menos de 500 h)
#' graficar_probabilidad("exponencial", tasa = 1 / 1000, tipo = "menor", a = 500)
#'
#' # 7) Chi-cuadrado con 5 gl: P(X > 11.07)
#' graficar_probabilidad("chi", gl = 5, tipo = "mayor", a = 11.07)
#'
#' # 8) Uniforme entre 0 y 10: P(X fuera de [2, 7])
#' graficar_probabilidad("uniforme", minimo = 0, maximo = 10, tipo = "fuera", a = 2, b = 7)
#'
#' # 9) Leer el resultado
#' g <- graficar_probabilidad("normal", tipo = "mayor", a = 2)
#' attr(g, "probabilidad")
#'
#' @export
graficar_probabilidad <- function(distribucion = "normal",
                                  media = 0, de = 1,
                                  gl = NULL,
                                  tasa = 1,
                                  minimo = 0, maximo = 1,
                                  tipo = "menor",
                                  a = NULL, b = NULL,
                                  probabilidad = NULL,
                                  color = "#3182bd",
                                  color_resaltado = "#e6550d",
                                  titulo = NULL,
                                  decimales = 4,
                                  tema = "minimal") {

  distribuciones <- c("normal", "t", "chi", "f", "exponencial", "uniforme")
  if (!distribucion %in% distribuciones) {
    stop("'distribucion' debe ser: '", paste(distribuciones, collapse = "', '"), "'", call. = FALSE)
  }
  if (!tipo %in% c("menor", "mayor", "entre", "fuera")) {
    stop("'tipo' debe ser 'menor', 'mayor', 'entre' o 'fuera'", call. = FALSE)
  }
  necesita_gl <- c(t = 1, chi = 1, f = 2)
  if (distribucion %in% names(necesita_gl) &&
      (is.null(gl) || length(gl) != necesita_gl[[distribucion]] || any(gl <= 0))) {
    stop("La distribucion ", distribucion, " necesita ", necesita_gl[[distribucion]],
         " valor(es) positivo(s) en 'gl'", call. = FALSE)
  }
  if (distribucion == "normal" && de <= 0) stop("'de' debe ser mayor que 0", call. = FALSE)
  if (distribucion == "exponencial" && tasa <= 0) stop("'tasa' debe ser mayor que 0", call. = FALSE)
  if (distribucion == "uniforme" && minimo >= maximo) stop("'minimo' debe ser menor que 'maximo'", call. = FALSE)

  f <- switch(distribucion,
    normal = list(d = function(x) stats::dnorm(x, media, de), p = function(x) stats::pnorm(x, media, de),
                  q = function(u) stats::qnorm(u, media, de),
                  nombre = sprintf("Normal(\u03bc = %s, \u03c3 = %s)", media, de),
                  rango = c(media - 4 * de, media + 4 * de)),
    t = list(d = function(x) stats::dt(x, gl), p = function(x) stats::pt(x, gl),
             q = function(u) stats::qt(u, gl), nombre = sprintf("t de Student (gl = %s)", gl),
             rango = c(-1, 1) * max(4, stats::qt(0.995, gl))),
    chi = list(d = function(x) stats::dchisq(x, gl), p = function(x) stats::pchisq(x, gl),
               q = function(u) stats::qchisq(u, gl), nombre = sprintf("Chi-cuadrado (gl = %s)", gl),
               rango = c(0, stats::qchisq(0.999, gl))),
    f = list(d = function(x) stats::df(x, gl[1], gl[2]), p = function(x) stats::pf(x, gl[1], gl[2]),
             q = function(u) stats::qf(u, gl[1], gl[2]),
             nombre = sprintf("F de Fisher (gl = %s, %s)", gl[1], gl[2]),
             rango = c(0, stats::qf(0.995, gl[1], gl[2]))),
    exponencial = list(d = function(x) stats::dexp(x, tasa), p = function(x) stats::pexp(x, tasa),
                       q = function(u) stats::qexp(u, tasa),
                       nombre = sprintf("Exponencial(\u03bb = %s)", signif(tasa, 4)),
                       rango = c(0, stats::qexp(0.995, tasa))),
    uniforme = list(d = function(x) stats::dunif(x, minimo, maximo), p = function(x) stats::punif(x, minimo, maximo),
                    q = function(u) stats::qunif(u, minimo, maximo),
                    nombre = sprintf("Uniforme(%s, %s)", minimo, maximo),
                    rango = c(minimo, maximo) + c(-0.15, 0.15) * (maximo - minimo))
  )

  # ---- Valores de corte (directos o por calculo inverso) ---------------------
  dos <- tipo %in% c("entre", "fuera")
  if (!is.null(probabilidad)) {
    if (probabilidad <= 0 || probabilidad >= 1) stop("'probabilidad' debe estar entre 0 y 1", call. = FALSE)
    if (tipo == "menor") a <- f$q(probabilidad)
    if (tipo == "mayor") a <- f$q(1 - probabilidad)
    if (tipo == "entre") { a <- f$q((1 - probabilidad) / 2); b <- f$q((1 + probabilidad) / 2) }
    if (tipo == "fuera") { a <- f$q(probabilidad / 2); b <- f$q(1 - probabilidad / 2) }
  }
  if (is.null(a) || (dos && is.null(b))) {
    stop(if (dos) "Indique 'a' y 'b' (o 'probabilidad')" else "Indique 'a' (o 'probabilidad')", call. = FALSE)
  }
  if (dos && a > b) stop("'a' debe ser menor que 'b'", call. = FALSE)

  prob <- switch(tipo,
                 menor = f$p(a),
                 mayor = 1 - f$p(a),
                 entre = f$p(b) - f$p(a),
                 fuera = f$p(a) + 1 - f$p(b))

  # ---- Grafico ----------------------------------------------------------------
  rango <- range(c(f$rango, a, b))
  puntos_x <- seq(rango[1], rango[2], length.out = 1000)
  if (distribucion %in% c("chi", "f", "exponencial")) puntos_x <- pmax(puntos_x, 0)
  # Puntos extra en los cortes y en los saltos de la uniforme para que el area quede exacta
  extra <- c(a, b)
  if (distribucion == "uniforme") extra <- c(extra, minimo, maximo, minimo - 1e-9, maximo + 1e-9)
  curva <- data.frame(x = sort(unique(c(puntos_x, extra))))
  curva$y <- f$d(curva$x)
  curva$y[!is.finite(curva$y)] <- NA
  tope <- stats::quantile(curva$y, 0.995, na.rm = TRUE) * 1.15
  curva$y <- pmin(curva$y, tope)

  zonas <- switch(tipo,
                  menor = list(c(-Inf, a)),
                  mayor = list(c(a, Inf)),
                  entre = list(c(a, b)),
                  fuera = list(c(-Inf, a), c(b, Inf)))
  g <- ggplot2::ggplot(curva, ggplot2::aes(x = .data$x, y = .data$y))
  for (z in zonas) {
    sub <- curva[curva$x >= z[1] & curva$x <= z[2], ]
    if (nrow(sub) > 1) {
      g <- g + ggplot2::geom_area(data = sub, fill = color_resaltado, alpha = 0.55)
    }
  }
  cortes <- if (dos) c(a, b) else a
  expresion <- switch(tipo,
                      menor = sprintf("P(X < %s)", .num_corto(a)),
                      mayor = sprintf("P(X > %s)", .num_corto(a)),
                      entre = sprintf("P(%s < X < %s)", .num_corto(a), .num_corto(b)),
                      fuera = sprintf("P(X < %s) + P(X > %s)", .num_corto(a), .num_corto(b)))
  pie <- NULL
  if (distribucion == "normal" && !(media == 0 && de == 1)) {
    zs <- (cortes - media) / de
    pie <- paste0("Valores estandarizados: z = (x - \u03bc) / \u03c3 = ",
                  paste(.num(zs, 3), collapse = " y "))
  }
  if (!is.null(probabilidad)) {
    pie <- paste(c(pie, paste0("Valor(es) buscado(s) para una probabilidad de ", probabilidad, ": ",
                               paste(.num_corto(cortes), collapse = " y "))), collapse = "\n")
  }

  g <- g +
    ggplot2::geom_line(color = color, linewidth = 1, na.rm = TRUE) +
    ggplot2::geom_vline(xintercept = cortes, linetype = "dashed", color = "grey25") +
    ggplot2::annotate("label", x = cortes, y = tope * 0.97, label = .num_corto(cortes),
                      size = 3.4, fill = "white") +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(title = if (is.null(titulo)) f$nombre else titulo,
                  subtitle = paste(expresion, "=", .num(prob, decimales)),
                  caption = pie, x = "x", y = "Densidad") +
    .tema_grafico(tema)

  attr(g, "probabilidad") <- prob
  attr(g, "valores") <- cortes
  g
}
