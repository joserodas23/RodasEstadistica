#' Probabilidades de distribuciones discretas con gráfico
#'
#' Dibuja la función de probabilidad \eqn{P(X = k)} de una distribución
#' discreta, colorea la zona pedida y calcula su probabilidad exacta.
#'
#' | `distribucion` | Parámetros | X cuenta... |
#' |---|---|---|
#' | `"binomial"` | `n`, `p` | éxitos en `n` ensayos independientes |
#' | `"poisson"` | `lambda` | sucesos en un intervalo (media `lambda`) |
#' | `"hipergeometrica"` | `N`, `K`, `n` | éxitos al sacar `n` elementos **sin reposición** de una población de `N` con `K` éxitos |
#' | `"geometrica"` | `p` | ensayos **hasta el primer éxito** (1, 2, 3, ...) |
#' | `"binomial_negativa"` | `r`, `p` | ensayos hasta conseguir `r` éxitos (r, r+1, ...) |
#'
#' Tipos de probabilidad (`tipo`): `"igual"` P(X = k), `"menor"` P(X < k),
#' `"menor_igual"` P(X ≤ k), `"mayor"` P(X > k), `"mayor_igual"` P(X ≥ k) y
#' `"entre"` P(a ≤ X ≤ b). Si no se indica, se deduce: con `valor` se usa
#' `"igual"`, con `a` y `b` se usa `"entre"`, y sin nada solo se dibuja la
#' distribución.
#'
#' @param distribucion Nombre de la distribución (ver la tabla).
#' @param n,p,lambda,N,K,r Parámetros de la distribución.
#' @param tipo Tipo de probabilidad (ver arriba).
#' @param valor El valor k para `"igual"`, `"menor"`, `"mayor"`, etc.
#' @param a,b Límites para `tipo = "entre"` (incluidos).
#' @param aprox_normal Lógico. Solo binomial y Poisson: superpone la curva
#'   normal y calcula la probabilidad aproximada con corrección por continuidad.
#' @param mostrar_valores Lógico. Escribe la probabilidad encima de cada barra
#'   (por defecto, solo si hay 25 barras o menos).
#' @param color,color_resaltado Colores de las barras normales y de la zona pedida.
#' @param titulo Título (por defecto, el nombre de la distribución y sus parámetros).
#' @param decimales Decimales de las probabilidades.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot` con los atributos `probabilidad`, `media`,
#'   `varianza` y `tabla` (cada valor con \eqn{P(X = k)} y \eqn{P(X \le k)}),
#'   que se leen con `attr(g, "probabilidad")`.
#'
#' @seealso [graficar_probabilidad()] para distribuciones continuas.
#'
#' @examples
#' # 1) Binomial: probabilidad de exactamente 3 éxitos en 10 ensayos con p = 0.3
#' graficar_discreta("binomial", n = 10, p = 0.3, valor = 3)
#'
#' # 2) Binomial: a lo sumo 2 piezas defectuosas de 15 (p = 0.1)
#' graficar_discreta("binomial", n = 15, p = 0.1, tipo = "menor_igual", valor = 2)
#'
#' # 3) Poisson: al menos 5 llamadas por hora si la media es 3
#' graficar_discreta("poisson", lambda = 3, tipo = "mayor_igual", valor = 5)
#'
#' # 4) Hipergeométrica: de un lote de 20 con 6 defectuosas se sacan 5;
#' #    probabilidad de entre 1 y 2 defectuosas
#' graficar_discreta("hipergeometrica", N = 20, K = 6, n = 5, a = 1, b = 2)
#'
#' # 5) Geométrica: el primer éxito llega como muy tarde en el 4.º intento
#' graficar_discreta("geometrica", p = 0.25, tipo = "menor_igual", valor = 4)
#'
#' # 6) Binomial negativa: el 3.er éxito llega justo en el 7.º intento
#' graficar_discreta("binomial_negativa", r = 3, p = 0.4, valor = 7)
#'
#' # 7) Aproximación normal a la binomial
#' graficar_discreta("binomial", n = 40, p = 0.5, a = 18, b = 24, aprox_normal = TRUE)
#'
#' # 8) Solo la distribución, y leer la tabla de probabilidades
#' g <- graficar_discreta("poisson", lambda = 2)
#' g
#' head(attr(g, "tabla"))
#'
#' @export
graficar_discreta <- function(distribucion = "binomial",
                              n = NULL, p = NULL, lambda = NULL,
                              N = NULL, K = NULL, r = NULL,
                              tipo = NULL,
                              valor = NULL,
                              a = NULL, b = NULL,
                              aprox_normal = FALSE,
                              mostrar_valores = NULL,
                              color = "#9ecae1",
                              color_resaltado = "#e6550d",
                              titulo = NULL,
                              decimales = 4,
                              tema = "minimal") {

  distribuciones <- c("binomial", "poisson", "hipergeometrica", "geometrica", "binomial_negativa")
  if (!distribucion %in% distribuciones) {
    stop("'distribucion' debe ser: '", paste(distribuciones, collapse = "', '"), "'", call. = FALSE)
  }
  falta <- function(...) {
    entorno <- parent.frame()
    nombres <- c(...)
    vacios <- nombres[vapply(nombres, function(nm) is.null(get(nm, envir = entorno)), logical(1))]
    if (length(vacios) > 0) {
      stop("La distribucion ", distribucion, " necesita: ", paste(vacios, collapse = ", "), call. = FALSE)
    }
  }
  es_prob <- function(v) is.numeric(v) && v >= 0 && v <= 1

  # ---- Definicion de cada distribucion --------------------------------------
  if (distribucion == "binomial") {
    falta("n", "p")
    if (!es_prob(p)) stop("'p' debe estar entre 0 y 1", call. = FALSE)
    soporte <- 0:n
    fmp <- function(k) stats::dbinom(k, n, p)
    fda <- function(k) stats::pbinom(k, n, p)
    media <- n * p; varianza <- n * p * (1 - p)
    nombre <- sprintf("Binomial(n = %s, p = %s)", n, p)
  } else if (distribucion == "poisson") {
    falta("lambda")
    if (lambda <= 0) stop("'lambda' debe ser mayor que 0", call. = FALSE)
    maximo <- max(stats::qpois(0.9995, lambda), valor, b, 5)
    soporte <- 0:maximo
    fmp <- function(k) stats::dpois(k, lambda)
    fda <- function(k) stats::ppois(k, lambda)
    media <- lambda; varianza <- lambda
    nombre <- sprintf("Poisson(\u03bb = %s)", lambda)
  } else if (distribucion == "hipergeometrica") {
    falta("N", "K", "n")
    if (K > N || n > N) stop("Debe cumplirse K <= N y n <= N", call. = FALSE)
    soporte <- max(0, n - (N - K)):min(n, K)
    fmp <- function(k) stats::dhyper(k, K, N - K, n)
    fda <- function(k) stats::phyper(k, K, N - K, n)
    media <- n * K / N
    varianza <- n * (K / N) * (1 - K / N) * (N - n) / (N - 1)
    nombre <- sprintf("Hipergeom\u00e9trica(N = %s, K = %s, n = %s)", N, K, n)
  } else if (distribucion == "geometrica") {
    falta("p")
    if (!es_prob(p) || p == 0) stop("'p' debe estar entre 0 y 1 (mayor que 0)", call. = FALSE)
    maximo <- max(stats::qgeom(0.999, p) + 1, valor, b, 5)
    soporte <- 1:maximo
    fmp <- function(k) ifelse(k >= 1, stats::dgeom(k - 1, p), 0)
    fda <- function(k) ifelse(k >= 1, stats::pgeom(k - 1, p), 0)
    media <- 1 / p; varianza <- (1 - p) / p^2
    nombre <- sprintf("Geom\u00e9trica(p = %s)", p)
  } else {
    falta("r", "p")
    if (!es_prob(p) || p == 0) stop("'p' debe estar entre 0 y 1 (mayor que 0)", call. = FALSE)
    maximo <- max(stats::qnbinom(0.999, r, p) + r, valor, b, r + 5)
    soporte <- r:maximo
    fmp <- function(k) ifelse(k >= r, stats::dnbinom(k - r, r, p), 0)
    fda <- function(k) ifelse(k >= r, stats::pnbinom(k - r, r, p), 0)
    media <- r / p; varianza <- r * (1 - p) / p^2
    nombre <- sprintf("Binomial negativa(r = %s, p = %s)", r, p)
  }

  # ---- Probabilidad pedida ----------------------------------------------------
  if (is.null(tipo)) {
    tipo <- if (!is.null(a) && !is.null(b)) "entre" else if (!is.null(valor)) "igual" else "ninguno"
  }
  tipos <- c("ninguno", "igual", "menor", "menor_igual", "mayor", "mayor_igual", "entre")
  if (!tipo %in% tipos) stop("'tipo' debe ser: '", paste(tipos, collapse = "', '"), "'", call. = FALSE)
  if (tipo == "entre" && (is.null(a) || is.null(b))) {
    stop("Con tipo = 'entre' indique 'a' y 'b'", call. = FALSE)
  }
  if (!tipo %in% c("ninguno", "entre") && is.null(valor)) {
    stop("Indique 'valor' (el k de la probabilidad)", call. = FALSE)
  }
  if (tipo == "entre" && a > b) stop("'a' debe ser menor o igual que 'b'", call. = FALSE)

  k <- valor
  prob <- switch(tipo,
                 ninguno = NA_real_,
                 igual = fmp(k),
                 menor = fda(k - 1),
                 menor_igual = fda(k),
                 mayor = 1 - fda(k),
                 mayor_igual = 1 - fda(k - 1),
                 entre = fda(b) - fda(a - 1))
  en_zona <- switch(tipo,
                    ninguno = rep(FALSE, length(soporte)),
                    igual = soporte == k,
                    menor = soporte < k,
                    menor_igual = soporte <= k,
                    mayor = soporte > k,
                    mayor_igual = soporte >= k,
                    entre = soporte >= a & soporte <= b)
  expresion <- switch(tipo,
                      ninguno = NULL,
                      igual = sprintf("P(X = %s)", k),
                      menor = sprintf("P(X < %s)", k),
                      menor_igual = sprintf("P(X \u2264 %s)", k),
                      mayor = sprintf("P(X > %s)", k),
                      mayor_igual = sprintf("P(X \u2265 %s)", k),
                      entre = sprintf("P(%s \u2264 X \u2264 %s)", a, b))

  datos <- data.frame(x = soporte, prob = fmp(soporte), zona = en_zona)
  tabla <- data.frame(x = soporte, P_igual = datos$prob, P_acumulada = fda(soporte))

  # ---- Grafico ----------------------------------------------------------------
  if (is.null(mostrar_valores)) mostrar_valores <- length(soporte) <= 25
  subtitulo <- if (tipo == "ninguno") NULL else paste(expresion, "=", .num(prob, decimales))
  pie <- sprintf("Media = %s  |  Varianza = %s  |  Desv. est. = %s",
                 .num(media, 3), .num(varianza, 3), .num(sqrt(varianza), 3))

  g <- ggplot2::ggplot(datos, ggplot2::aes(x = .data$x, y = .data$prob, fill = .data$zona)) +
    ggplot2::geom_col(width = 0.75, color = "white") +
    ggplot2::scale_fill_manual(values = c(`FALSE` = color, `TRUE` = color_resaltado), guide = "none") +
    ggplot2::scale_x_continuous(breaks = if (length(soporte) <= 25) soporte else scales::breaks_pretty(10)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.1)))
  if (mostrar_valores) {
    g <- g + ggplot2::geom_text(ggplot2::aes(label = ifelse(.data$prob >= 0.0005, .num(.data$prob, 3), "")),
                                vjust = -0.4, size = 2.9, angle = if (length(soporte) > 15) 90 else 0,
                                hjust = if (length(soporte) > 15) -0.1 else 0.5)
  }

  if (aprox_normal) {
    if (!distribucion %in% c("binomial", "poisson")) {
      warning("'aprox_normal' solo se aplica a la binomial y a la Poisson", call. = FALSE)
    } else {
      de <- sqrt(varianza)
      curva <- data.frame(x = seq(min(soporte) - 0.5, max(soporte) + 0.5, length.out = 400))
      curva$y <- stats::dnorm(curva$x, media, de)
      g <- g + ggplot2::geom_line(data = curva, ggplot2::aes(x = .data$x, y = .data$y),
                                  inherit.aes = FALSE, color = "grey20", linewidth = 0.8)
      if (tipo != "ninguno") {
        aprox <- switch(tipo,
                        igual = stats::pnorm(k + 0.5, media, de) - stats::pnorm(k - 0.5, media, de),
                        menor = stats::pnorm(k - 0.5, media, de),
                        menor_igual = stats::pnorm(k + 0.5, media, de),
                        mayor = 1 - stats::pnorm(k + 0.5, media, de),
                        mayor_igual = 1 - stats::pnorm(k - 0.5, media, de),
                        entre = stats::pnorm(b + 0.5, media, de) - stats::pnorm(a - 0.5, media, de))
        subtitulo <- paste0(subtitulo, "  |  Aproximaci\u00f3n normal = ", .num(aprox, decimales))
      }
      if (distribucion == "binomial" && (n * p < 5 || n * (1 - p) < 5)) {
        pie <- paste0(pie, "\nAviso: np o n(1-p) < 5, la aproximaci\u00f3n normal no es buena.")
      } else {
        pie <- paste0(pie, "\nCurva: normal con la misma media y desviaci\u00f3n (correcci\u00f3n por continuidad \u00b10.5)")
      }
    }
  }

  g <- g +
    ggplot2::labs(title = if (is.null(titulo)) nombre else titulo,
                  subtitle = subtitulo, caption = pie,
                  x = "x", y = "P(X = x)") +
    .tema_grafico(tema)

  attr(g, "probabilidad") <- prob
  attr(g, "media") <- media
  attr(g, "varianza") <- varianza
  attr(g, "tabla") <- tabla
  g
}
