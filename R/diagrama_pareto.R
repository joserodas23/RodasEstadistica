#' Diagrama de Pareto
#'
#' Ordena las categorías de mayor a menor frecuencia y añade la línea del
#' porcentaje acumulado. Sirve para encontrar las **pocas causas que explican
#' la mayoría** de los casos (regla 80/20), por ejemplo los tipos de defecto
#' más frecuentes en control de calidad. Las categorías que hacen falta para
#' llegar al `limite` (80 % por defecto) se destacan con otro color.
#'
#' @param x Vector de una variable cualitativa, **o** un vector numérico con
#'   nombres que ya contiene las frecuencias (`c(Rayado = 40, Golpe = 25, ...)`).
#' @param limite Porcentaje acumulado de referencia (80 por defecto).
#' @param color,color_resto Colores de las categorías "vitales" y del resto.
#' @param color_linea Color de la línea acumulada.
#' @param mostrar_valores Lógico. Escribe la frecuencia y el % acumulado.
#' @param titulo Título del gráfico.
#' @param eje_x,eje_y Nombres de los ejes.
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot`; el atributo `tabla` tiene las frecuencias
#'   ordenadas con su porcentaje y su porcentaje acumulado.
#'
#' @examples
#' # 1) Defectos encontrados en una línea de producción
#' defectos <- c(rep("Rayado", 42), rep("Golpe", 25), rep("Mancha", 12),
#'               rep("Grieta", 8), rep("Color", 5), rep("Otro", 3))
#' diagrama_pareto(defectos)
#'
#' # 2) Con las frecuencias ya contadas
#' quejas <- c(Demora = 120, `Mala atención` = 75, Precio = 30,
#'             Producto = 20, Limpieza = 10)
#' diagrama_pareto(quejas, titulo = "Motivos de queja")
#'
#' # 3) Otro límite (70%) y leer la tabla
#' g <- diagrama_pareto(defectos, limite = 70)
#' g
#' attr(g, "tabla")
#'
#' @export
diagrama_pareto <- function(x,
                            limite = 80,
                            color = "#4E79A7",
                            color_resto = "#BAB0AC",
                            color_linea = "#E15759",
                            mostrar_valores = TRUE,
                            titulo = "Diagrama de Pareto",
                            eje_x = NULL,
                            eje_y = "Frecuencia",
                            tema = "minimal") {
  if (is.numeric(x) && !is.null(names(x))) {
    if (any(x < 0)) stop("Las frecuencias no pueden ser negativas", call. = FALSE)
    fi <- x
  } else {
    fi <- table(as.character(x[!is.na(x)]))
    fi <- stats::setNames(as.numeric(fi), names(fi))
  }
  if (length(fi) < 2) stop("Se necesitan al menos 2 categorias", call. = FALSE)
  if (limite <= 0 || limite > 100) stop("'limite' debe estar entre 0 y 100", call. = FALSE)
  fi <- sort(fi, decreasing = TRUE)
  total <- sum(fi)
  tabla <- data.frame(Categoria = names(fi), fi = unname(fi),
                      porcentaje = unname(fi) / total * 100,
                      acumulado = cumsum(unname(fi)) / total * 100,
                      stringsAsFactors = FALSE)
  # Categorias vitales: hasta la primera que alcanza el limite (incluida)
  tabla$vital <- seq_len(nrow(tabla)) <= which(tabla$acumulado >= limite - 1e-9)[1]
  tabla$Categoria <- factor(tabla$Categoria, levels = tabla$Categoria)
  escala <- total / 100
  n_vitales <- sum(tabla$vital)

  g <- ggplot2::ggplot(tabla, ggplot2::aes(x = .data$Categoria)) +
    ggplot2::geom_col(ggplot2::aes(y = .data$fi, fill = .data$vital), width = 0.7) +
    ggplot2::geom_hline(yintercept = limite * escala, linetype = "dashed", color = "grey40") +
    ggplot2::geom_line(ggplot2::aes(y = .data$acumulado * escala, group = 1),
                       color = color_linea, linewidth = 1) +
    ggplot2::geom_point(ggplot2::aes(y = .data$acumulado * escala), color = color_linea, size = 2.5) +
    ggplot2::scale_fill_manual(values = c(`TRUE` = color, `FALSE` = color_resto), guide = "none") +
    ggplot2::scale_y_continuous(
      limits = c(0, total * 1.08), expand = c(0, 0),
      sec.axis = ggplot2::sec_axis(~ . / escala, name = "% acumulado",
                                   breaks = seq(0, 100, 20), labels = function(v) paste0(v, "%"))
    )
  if (mostrar_valores) {
    g <- g +
      # Frecuencia dentro de las barras altas y encima de las bajas
      ggplot2::geom_text(data = tabla[tabla$fi >= 0.08 * total, ],
                         ggplot2::aes(y = .data$fi / 2, label = .data$fi),
                         color = "white", fontface = "bold", size = 3.4) +
      ggplot2::geom_text(data = tabla[tabla$fi < 0.08 * total, ],
                         ggplot2::aes(y = .data$fi, label = .data$fi), vjust = -0.5,
                         color = "grey20", fontface = "bold", size = 3.4) +
      ggplot2::geom_text(ggplot2::aes(y = .data$acumulado * escala,
                                      label = paste0(round(.data$acumulado), "%")),
                         vjust = -0.9, color = color_linea, size = 3.2)
  }
  g <- g +
    ggplot2::labs(title = titulo,
                  subtitle = sprintf("%d de %d categor\u00edas (%s%%) explican el %s%% de los casos",
                                     n_vitales, nrow(tabla), round(100 * n_vitales / nrow(tabla)),
                                     round(tabla$acumulado[n_vitales])),
                  caption = sprintf("L\u00ednea discontinua = %s%%", limite),
                  x = eje_x, y = eje_y) +
    .tema_grafico(tema) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = if (nrow(tabla) > 6) 30 else 0,
                                                       hjust = if (nrow(tabla) > 6) 1 else 0.5))
  tabla_salida <- tabla
  tabla_salida$Categoria <- as.character(tabla_salida$Categoria)
  attr(g, "tabla") <- tabla_salida
  g
}
