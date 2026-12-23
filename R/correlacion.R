#' Correlación y regresión lineal simple con diagrama de dispersión
#'
#' Mide la relación entre dos variables numéricas, prueba si la correlación es
#' distinta de cero y dibuja el diagrama de dispersión con la recta de
#' regresión y su ecuación.
#'
#' * `"pearson"`: relación **lineal**; da el intervalo de confianza de r.
#' * `"spearman"`: relación **monótona** (con rangos); robusta a atípicos.
#' * `"kendall"`: también con rangos, útil con muestras pequeñas.
#'
#' Interpretación orientativa de |r|: < 0.2 muy débil, 0.2-0.4 débil, 0.4-0.6
#' moderada, 0.6-0.8 fuerte, > 0.8 muy fuerte. Recuerde: correlación no
#' implica causalidad.
#'
#' @param datos Data frame.
#' @param x,y Nombres de las columnas numéricas (x = explicativa, y = respuesta).
#' @param metodo `"pearson"`, `"spearman"` o `"kendall"`.
#' @param grupo Nombre de una columna opcional para calcular la correlación en
#'   cada grupo (una recta y un color por grupo).
#' @param recta Lógico. Dibuja la recta de regresión con su banda de confianza.
#' @param alfa Nivel de significación.
#' @param color Color de los puntos (sin grupo).
#' @param titulo Título del gráfico.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los resultados.
#'
#' @return Un objeto `tabla_rodas` con `$tabla` (n, r, IC, p, R², intercepto
#'   y pendiente; una fila por grupo y Total), `$modelo` (el `lm`),
#'   `$graficos`, `$kable` y `$nota`.
#'
#' @seealso [matriz_correlacion()] para muchas variables a la vez.
#'
#' @examples
#' # 1) Estatura y peso
#' correlacion(encuesta, x = "estatura", y = "peso")
#'
#' # 2) Edad e ingreso con Spearman (el ingreso es asimétrico)
#' correlacion(encuesta, "edad", "ingreso", metodo = "spearman")
#'
#' # 3) Una recta por sexo
#' correlacion(encuesta, "estatura", "peso", grupo = "sexo")
#'
#' # 4) Usar el modelo para predecir el peso de alguien de 170 cm
#' res <- correlacion(encuesta, "estatura", "peso", mostrar_tabla = FALSE)
#' predict(res$modelo, newdata = data.frame(x = 170))
#'
#' @export
correlacion <- function(datos, x, y,
                        metodo = "pearson",
                        grupo = NULL,
                        recta = TRUE,
                        alfa = 0.05,
                        color = "#4E79A7",
                        titulo = NULL,
                        tema = "minimal",
                        decimales = 3,
                        formato_tabla = "html",
                        mostrar_tabla = TRUE) {
  if (!is.data.frame(datos)) stop("'datos' debe ser un data frame", call. = FALSE)
  for (col in c(x, y, grupo)) {
    if (!col %in% names(datos)) stop("La columna '", col, "' no existe en 'datos'", call. = FALSE)
  }
  if (!is.numeric(datos[[x]]) || !is.numeric(datos[[y]])) {
    stop("'", x, "' e '", y, "' deben ser numericas", call. = FALSE)
  }
  if (!metodo %in% c("pearson", "spearman", "kendall")) {
    stop("'metodo' debe ser 'pearson', 'spearman' o 'kendall'", call. = FALSE)
  }
  df <- data.frame(x = datos[[x]], y = datos[[y]])
  if (!is.null(grupo)) df$g <- datos[[grupo]]
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (nrow(df) < 3) stop("Se necesitan al menos 3 pares de datos completos", call. = FALSE)
  if (!is.null(grupo)) df$g <- if (is.factor(df$g)) droplevels(df$g) else factor(df$g)

  calcular <- function(d, nombre) {
    ct <- suppressWarnings(stats::cor.test(d$x, d$y, method = metodo, exact = FALSE,
                                           conf.level = 1 - alfa))
    ajuste <- stats::lm(y ~ x, data = d)
    coefs <- stats::coef(ajuste)
    ic <- if (!is.null(ct$conf.int)) ct$conf.int else c(NA, NA)
    data.frame(Grupo = nombre, n = nrow(d), r = unname(ct$estimate), ic_inf = ic[1], ic_sup = ic[2],
               p = ct$p.value, R2 = summary(ajuste)$r.squared,
               intercepto = unname(coefs[1]), pendiente = unname(coefs[2]),
               stringsAsFactors = FALSE)
  }
  filas <- list()
  if (!is.null(grupo)) {
    for (nivel in levels(df$g)) {
      d <- df[df$g == nivel, ]
      if (nrow(d) >= 3) filas[[nivel]] <- calcular(d, nivel)
    }
  }
  filas[["Total"]] <- calcular(df, "Total")
  tabla <- do.call(rbind, filas)
  rownames(tabla) <- NULL
  modelo <- stats::lm(y ~ x, data = df)

  total <- tabla[nrow(tabla), ]
  simbolo <- c(pearson = "r", spearman = "\u03c1", kendall = "\u03c4")[[metodo]]
  fuerza <- .interpretar(total$r, c(0.2, 0.4, 0.6, 0.8),
                         c("muy d\u00e9bil", "d\u00e9bil", "moderada", "fuerte", "muy fuerte"))
  sentido <- if (total$r > 0) "positiva" else "negativa"
  decision <- if (total$p < alfa) "es significativa" else "no es significativa"
  signo <- if (total$pendiente >= 0) "+" else "-"
  ecuacion <- sprintf("%s = %s %s %s \u00b7 %s", y, .num(total$intercepto, 3), signo,
                      .num(abs(total$pendiente), 3), x)
  nota <- sprintf(paste0("%s = %s: correlaci\u00f3n %s %s, que %s (%s, \u03b1 = %s). ",
                         "Recta de regresi\u00f3n: %s; R\u00b2 = %s (la recta explica el %s%% de la variaci\u00f3n de %s)."),
                  simbolo, .num(total$r, 3), sentido, fuerza, decision, .texto_p(total$p),
                  format(alfa), ecuacion, .num(total$R2, 3), .num(100 * total$R2, 1), y)

  # ---- Grafico ------------------------------------------------------------------
  if (is.null(grupo)) {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_point(color = color, alpha = 0.7, size = 2)
    if (recta) {
      p <- p + ggplot2::geom_smooth(method = "lm", formula = y ~ x, color = "#d62728",
                                    fill = "#d62728", alpha = 0.15)
    }
    p <- p + ggplot2::annotate("label", x = -Inf, y = Inf, hjust = 0, vjust = 1,
                               label = paste0(ecuacion, "\nR\u00b2 = ", .num(total$R2, 3)),
                               size = 3.5, fill = "white")
  } else {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$x, y = .data$y, color = .data$g)) +
      ggplot2::geom_point(alpha = 0.7, size = 2)
    if (recta) {
      p <- p + ggplot2::geom_smooth(ggplot2::aes(fill = .data$g), method = "lm", formula = y ~ x,
                                    alpha = 0.12)
    }
    etiquetas_g <- tabla[tabla$Grupo != "Total", ]
    p <- p + ggplot2::scale_color_discrete(
      name = grupo,
      labels = sprintf("%s (%s = %s)", etiquetas_g$Grupo, simbolo, .num(etiquetas_g$r, 2))) +
      ggplot2::guides(fill = "none") + ggplot2::theme(legend.position = "top")
  }
  p <- p +
    ggplot2::labs(title = if (is.null(titulo)) paste("Relaci\u00f3n entre", x, "y", y) else titulo,
                  subtitle = sprintf("%s = %s (%s, %s); %s",
                                     simbolo, .num(total$r, 3), sentido, fuerza, .texto_p(total$p)),
                  x = x, y = y) +
    .tema_grafico(tema)
  if (!is.null(grupo)) p <- p + ggplot2::theme(legend.position = "top")

  kable <- NULL
  if (mostrar_tabla) {
    t <- tabla
    t$p <- .formatear_p(t$p)
    nombres <- c("Grupo", "n", simbolo, "IC inf.", "IC sup.", "p", "R\u00b2", "Intercepto", "Pendiente")
    if (metodo != "pearson") {
      t$ic_inf <- NULL; t$ic_sup <- NULL
      nombres <- nombres[!nombres %in% c("IC inf.", "IC sup.")]
    }
    if (is.null(grupo)) { t$Grupo <- NULL; nombres <- nombres[-1] }
    kable <- .kable_simple(t, titulo = paste("Correlaci\u00f3n de", c(pearson = "Pearson",
                                                                   spearman = "Spearman",
                                                                   kendall = "Kendall")[[metodo]],
                                            "entre", x, "y", y),
                           formato_tabla = formato_tabla, decimales = decimales,
                           nombres = nombres, fila_total = !is.null(grupo))
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, modelo = modelo, kable = kable,
                                  graficos = list(dispersion = p), nota = nota)
  if (mostrar_tabla) resultado else invisible(resultado)
}

#' Matriz de correlaciones con mapa de calor
#'
#' Calcula las correlaciones entre todas las parejas de variables numéricas y
#' las dibuja como un mapa de calor (azul = negativa, rojo = positiva), con
#' asteriscos según la significación: * p < 0.05, ** p < 0.01, *** p < 0.001.
#'
#' @param datos Data frame.
#' @param variables Nombres de las columnas numéricas. Por defecto, todas.
#' @param metodo `"pearson"`, `"spearman"` o `"kendall"`.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan las matrices.
#'
#' @return Un objeto `tabla_rodas` con `$tabla` (matriz de correlaciones),
#'   `$p` (matriz de valores p), `$graficos` y `$kable`.
#'
#' @examples
#' # 1) Todas las variables numéricas de la encuesta
#' matriz_correlacion(encuesta)
#'
#' # 2) Algunas variables, con Spearman
#' matriz_correlacion(encuesta, c("edad", "peso", "ingreso"), metodo = "spearman")
#'
#' # 3) Solo la matriz
#' res <- matriz_correlacion(encuesta, mostrar_tabla = FALSE)
#' round(res$tabla, 2)
#'
#' @export
matriz_correlacion <- function(datos,
                               variables = NULL,
                               metodo = "pearson",
                               decimales = 2,
                               formato_tabla = "html",
                               mostrar_tabla = TRUE) {
  if (!is.data.frame(datos)) stop("'datos' debe ser un data frame", call. = FALSE)
  if (is.null(variables)) variables <- names(datos)[vapply(datos, is.numeric, logical(1))]
  if (!all(variables %in% names(datos))) stop("Alguna de las 'variables' no existe", call. = FALSE)
  if (length(variables) < 2) stop("Se necesitan al menos 2 variables numericas", call. = FALSE)
  if (!all(vapply(datos[variables], is.numeric, logical(1)))) {
    stop("Todas las 'variables' deben ser numericas", call. = FALSE)
  }
  if (!metodo %in% c("pearson", "spearman", "kendall")) {
    stop("'metodo' debe ser 'pearson', 'spearman' o 'kendall'", call. = FALSE)
  }
  k <- length(variables)
  r <- matrix(1, k, k, dimnames = list(variables, variables))
  p <- matrix(NA_real_, k, k, dimnames = list(variables, variables))
  for (i in seq_len(k - 1)) {
    for (j in (i + 1):k) {
      ct <- suppressWarnings(stats::cor.test(datos[[variables[i]]], datos[[variables[j]]],
                                             method = metodo, exact = FALSE))
      r[i, j] <- r[j, i] <- unname(ct$estimate)
      p[i, j] <- p[j, i] <- ct$p.value
    }
  }
  estrellas <- function(pv) ifelse(is.na(pv), "", ifelse(pv < 0.001, "***", ifelse(pv < 0.01, "**",
                                                                                  ifelse(pv < 0.05, "*", ""))))
  largo <- expand.grid(fila = variables, columna = variables, stringsAsFactors = FALSE)
  largo$r <- r[cbind(largo$fila, largo$columna)]
  largo$p <- p[cbind(largo$fila, largo$columna)]
  posicion <- stats::setNames(seq_len(k), variables)
  largo <- largo[posicion[largo$fila] >= posicion[largo$columna], ]
  largo$etiqueta <- ifelse(largo$fila == largo$columna, "1",
                           paste0(.num(largo$r, decimales), estrellas(largo$p)))
  largo$fila <- factor(largo$fila, levels = rev(variables))
  largo$columna <- factor(largo$columna, levels = variables)

  g <- ggplot2::ggplot(largo, ggplot2::aes(x = .data$columna, y = .data$fila, fill = .data$r)) +
    ggplot2::geom_tile(color = "white", linewidth = 0.8) +
    ggplot2::geom_text(ggplot2::aes(label = .data$etiqueta), size = 3.6) +
    ggplot2::scale_fill_gradient2(low = "#2166ac", mid = "white", high = "#b2182b",
                                  midpoint = 0, limits = c(-1, 1), name = "r") +
    ggplot2::coord_fixed() +
    ggplot2::labs(title = "Matriz de correlaciones",
                  subtitle = paste("M\u00e9todo:", metodo),
                  caption = "* p < 0.05   ** p < 0.01   *** p < 0.001", x = NULL, y = NULL) +
    .tema_grafico() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1),
                   panel.grid = ggplot2::element_blank())

  kable <- NULL
  if (mostrar_tabla) {
    texto <- matrix(paste0(.num(r, decimales), estrellas(p)), k, k)
    diag(texto) <- "1"
    texto[upper.tri(texto)] <- ""
    mostrar <- data.frame(Variable = variables, texto, stringsAsFactors = FALSE, check.names = FALSE)
    kable <- .formatear_kable(mostrar, nombres_columnas = c("Variable", variables),
                              alineacion = c("l", rep("c", k)), formato_tabla = formato_tabla,
                              titulo_tabla = "Matriz de correlaciones",
                              pie_tabla = "* p < 0.05; ** p < 0.01; *** p < 0.001")
  }
  resultado <- .nueva_tabla_rodas(tabla = r, p = p, kable = kable, graficos = list(mapa = g))
  if (mostrar_tabla) resultado else invisible(resultado)
}
