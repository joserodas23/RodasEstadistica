#' Entropía de Shannon e índices de diversidad
#'
#' Mide qué tan **repartidas** están las categorías de una variable cualitativa.
#' La entropía vale 0 cuando todos los casos están en una sola categoría y es
#' máxima cuando todas las categorías tienen la misma frecuencia.
#'
#' Índices que se calculan:
#'
#' * **Entropía de Shannon**: \eqn{H = -\sum p_i \log(p_i)}. La unidad depende
#'   de la base del logaritmo: base 2 = bits, base \eqn{e} = nats, base 10 = dits.
#' * **H máxima**: \eqn{\log(k)}, con \eqn{k} = número de categorías posibles.
#' * **Equidad de Pielou**: \eqn{J = H / H_{max}}, entre 0 y 1. Permite comparar
#'   variables con distinto número de categorías.
#' * **Índice de Simpson** (Gini-Simpson): \eqn{1 - \sum p_i^2}, la probabilidad
#'   de que dos casos elegidos al azar sean de categorías distintas.
#' * **Categorías efectivas**: \eqn{base^H}, el número de categorías igual de
#'   frecuentes que darían la misma entropía.
#'
#' Con `correccion = TRUE` se aplica la corrección de Miller-Madow,
#' \eqn{H + (k_{obs} - 1) / (2n)} (en nats), porque con muestras pequeñas la
#' entropía calculada sale más baja que la real.
#'
#' @param x Vector de una variable cualitativa (texto o factor).
#' @param grupo Vector opcional, del mismo largo que `x`, para calcular la
#'   entropía de cada grupo (por ejemplo, por ciudad) y compararlas.
#' @param base Base del logaritmo: 2 (bits, por defecto), `exp(1)` (nats) o 10.
#' @param correccion Lógico. Corrección de Miller-Madow para muestras pequeñas.
#' @param niveles Vector con todas las categorías posibles. Sirve para contar
#'   también las que no aparecen en los datos (cambia la H máxima).
#' @param grafico Lógico. Si `TRUE` incluye un gráfico.
#' @param color Color de las barras.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los números.
#'
#' @return Un objeto `tabla_rodas` con:
#' * `$tabla`: cada categoría con su frecuencia, \eqn{p_i} y su aporte
#'   \eqn{-p_i \log(p_i)} a la entropía.
#' * `$indices`: n, k, H, H máxima, equidad, Simpson y categorías efectivas
#'   (una fila por grupo y una fila Total si se indica `grupo`).
#' * `$graficos`, `$kable` y `$nota` (interpretación).
#'
#' @seealso [tabla_cualitativa()]
#'
#' @examples
#' # 1) Entropía en bits de la satisfacción de la encuesta
#' entropia_shannon(encuesta$satisfaccion)
#'
#' # 2) Casos extremos para entender la medida
#' entropia_shannon(rep("A", 20))                      # H = 0: sin diversidad
#' entropia_shannon(rep(c("A", "B", "C", "D"), 5))     # H máxima: 2 bits, J = 1
#'
#' # 3) Comparar la diversidad de respuestas entre ciudades
#' entropia_shannon(encuesta$satisfaccion, grupo = encuesta$ciudad)
#'
#' # 4) En nats (logaritmo natural), como en ecología
#' especies <- c(rep("Roble", 12), rep("Pino", 5), rep("Haya", 2), "Abeto")
#' entropia_shannon(especies, base = exp(1))
#'
#' # 5) Muestra pequeña: corrección de Miller-Madow
#' entropia_shannon(especies, base = exp(1), correccion = TRUE)
#'
#' # 6) Contar una categoría posible que no apareció
#' entropia_shannon(c("Si", "Si", "No"), niveles = c("Si", "No", "No sabe"))
#'
#' # 7) Solo los números
#' res <- entropia_shannon(encuesta$satisfaccion, mostrar_tabla = FALSE, grafico = FALSE)
#' res$indices$H
#'
#' @export
entropia_shannon <- function(x,
                             grupo = NULL,
                             base = 2,
                             correccion = FALSE,
                             niveles = NULL,
                             grafico = TRUE,
                             color = "#7FA7D6",
                             decimales = 3,
                             formato_tabla = "html",
                             mostrar_tabla = TRUE) {

  if (!is.numeric(base) || length(base) != 1 || base <= 1) {
    stop("'base' debe ser un numero mayor que 1 (2, exp(1) o 10)", call. = FALSE)
  }
  .validar_grupo(grupo, length(x))
  unidad <- if (isTRUE(all.equal(base, 2))) "bits" else
    if (isTRUE(all.equal(base, exp(1)))) "nats" else
      if (isTRUE(all.equal(base, 10))) "dits" else paste0("unidades de base ", format(base))

  if (is.null(niveles) && is.factor(x)) niveles <- levels(x)

  # Tabla por categoria (todos los datos)
  fi <- .frecuencias_categoricas(as.character(x), niveles)
  n <- sum(fi)
  p <- as.numeric(fi) / n
  aporte <- ifelse(p > 0, -p * log(p) / log(base), 0)
  tabla <- data.frame(Categoria = names(fi), fi = as.numeric(fi), pi = p,
                      aporte = aporte, stringsAsFactors = FALSE)

  # Indices: total y por grupo
  indices <- .indices_diversidad(as.numeric(fi), base, correccion)
  if (!is.null(grupo)) {
    validos <- !is.na(x) & !is.na(grupo)
    g <- if (is.factor(grupo)) droplevels(grupo[validos]) else factor(grupo[validos])
    xs <- as.character(x[validos])
    categorias <- names(fi)
    por_grupo <- lapply(levels(g), function(nivel) {
      f <- table(factor(xs[g == nivel], levels = categorias))
      .indices_diversidad(as.numeric(f), base, correccion)
    })
    indices <- rbind(do.call(rbind, por_grupo), indices)
    indices <- data.frame(Grupo = c(levels(g), "Total"), indices, stringsAsFactors = FALSE)
  }
  rownames(indices) <- NULL

  # Interpretacion
  J <- utils::tail(indices$equidad, 1)
  nivel <- if (is.na(J)) "no se puede calcular (una sola categoria)" else
    .interpretar(J, c(0.5, 0.8), c("concentrada en pocas categor\u00edas (diversidad baja)",
                                   "moderadamente repartida (diversidad media)",
                                   "muy repartida entre las categor\u00edas (diversidad alta)"))
  nota <- sprintf("H = %s %s de un m\u00e1ximo de %s (equidad J = %s): la variable est\u00e1 %s.",
                  .num(utils::tail(indices$H, 1), decimales), unidad,
                  .num(utils::tail(indices$H_max, 1), decimales),
                  if (is.na(J)) "-" else .num(J, decimales), nivel)
  if (!is.null(grupo)) {
    mayor <- indices$Grupo[-nrow(indices)][which.max(indices$H[-nrow(indices)])]
    nota <- paste0(nota, " El grupo con m\u00e1s diversidad es '", mayor, "'.")
  }

  # Grafico
  graficos <- list()
  if (grafico) {
    if (is.null(grupo)) {
      tabla_g <- tabla
      tabla_g$Categoria <- factor(tabla_g$Categoria, levels = tabla_g$Categoria)
      graficos$aporte <- ggplot2::ggplot(tabla_g, ggplot2::aes(x = .data$Categoria, y = .data$aporte)) +
        ggplot2::geom_col(fill = color, width = 0.65) +
        ggplot2::geom_text(ggplot2::aes(label = .num(.data$aporte, decimales)),
                           vjust = -0.4, size = 3.6) +
        ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.12))) +
        ggplot2::labs(title = "Aporte de cada categor\u00eda a la entrop\u00eda",
                      subtitle = sprintf("H = %s %s  |  H m\u00e1x = %s  |  Equidad J = %s",
                                         .num(indices$H, decimales), unidad,
                                         .num(indices$H_max, decimales),
                                         if (is.na(J)) "-" else .num(J, decimales)),
                      x = NULL, y = expression(-p[i] %.% log(p[i]))) +
        .tema_grafico()
    } else {
      ig <- indices[-nrow(indices), ]
      ig$Grupo <- factor(ig$Grupo, levels = ig$Grupo)
      graficos$grupos <- ggplot2::ggplot(ig, ggplot2::aes(x = .data$Grupo, y = .data$H)) +
        ggplot2::geom_col(fill = color, width = 0.6) +
        ggplot2::geom_hline(yintercept = indices$H_max[1], linetype = "dashed", color = "grey30") +
        ggplot2::geom_text(ggplot2::aes(y = .data$H / 2,
                                        label = paste0("H = ", .num(.data$H, 2),
                                                       "\nJ = ", .num(.data$equidad, 2))),
                           color = "white", fontface = "bold", size = 3.8) +
        ggplot2::scale_y_continuous(limits = c(0, indices$H_max[1] * 1.2),
                                    expand = ggplot2::expansion(mult = c(0, 0))) +
        ggplot2::labs(title = "Entrop\u00eda de Shannon por grupo",
                      subtitle = paste("L\u00ednea discontinua = H m\u00e1xima (todas las categor\u00edas igual de frecuentes)"),
                      x = NULL, y = paste0("H (", unidad, ")")) +
        .tema_grafico()
    }
  }

  # Tablas
  kable <- NULL
  if (mostrar_tabla) {
    t1 <- rbind(tabla, data.frame(Categoria = "Total", fi = n, pi = 1,
                                  aporte = sum(tabla$aporte)))
    k1 <- .kable_simple(t1, titulo = "Aporte de cada categor\u00eda",
                        formato_tabla = formato_tabla, decimales = decimales,
                        fila_total = TRUE,
                        nombres = c("Categor\u00eda", "fi", "pi", "-pi\u00b7log(pi)"))
    nombres_ind <- c("n", "k", paste0("H (", unidad, ")"), "H m\u00e1x.", "Equidad J",
                     "Simpson", "Categ. efectivas")
    if (!is.null(grupo)) nombres_ind <- c("Grupo", nombres_ind)
    k2 <- .kable_simple(indices, titulo = "\u00cdndices de diversidad",
                        formato_tabla = formato_tabla, decimales = decimales,
                        fila_total = !is.null(grupo), nombres = nombres_ind,
                        pie = if (correccion) "H con correcci\u00f3n de Miller-Madow." else NULL)
    kable <- if (is.null(grupo)) list(k1, k2) else list(k2)
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, indices = indices, kable = kable,
                                  graficos = graficos, nota = nota, base = base)
  if (mostrar_tabla) resultado else invisible(resultado)
}

# Indices de diversidad para un vector de frecuencias
.indices_diversidad <- function(fi, base = 2, correccion = FALSE) {
  n <- sum(fi)
  k <- length(fi)
  k_obs <- sum(fi > 0)
  p <- fi[fi > 0] / n
  H_nats <- if (n > 0) -sum(p * log(p)) else NA_real_
  if (correccion && n > 0) H_nats <- H_nats + (k_obs - 1) / (2 * n)
  H <- H_nats / log(base)
  H_max <- log(k) / log(base)
  data.frame(
    n = n,
    k = k,
    H = H,
    H_max = H_max,
    equidad = if (k > 1) H / H_max else NA_real_,
    simpson = if (n > 0) 1 - sum(p^2) else NA_real_,
    efectivas = exp(H_nats)
  )
}
