#' Gráfico de barras para una variable cualitativa
#'
#' Dibuja una barra por categoría con su porcentaje y, entre paréntesis, su
#' frecuencia absoluta, por ejemplo `40% (8)`. Sin bordes y con cuadrícula
#' horizontal suave.
#'
#' @param datos Vector de caracteres o factor. Los `NA` se eliminan.
#' @param ordenar `"frecuencia"` (por defecto), `"alfabetico"` (por nombre) o
#'   `"ninguno"` (orden de `niveles`, del factor, o alfabético).
#' @param decrecer Lógico. Con `ordenar = "frecuencia"`, de mayor a menor.
#' @param niveles Vector con el orden de las categorías (útil para ordinales,
#'   junto con `ordenar = "ninguno"`).
#' @param colores `NULL` (paleta suave), un nombre de paleta de RColorBrewer
#'   (por ejemplo `"Set2"`), un solo color para todas las barras, o un vector
#'   de colores (con nombres para asignarlos a cada categoría).
#' @param titulo_grafico,subtitulo_grafico,caption_grafico Textos del gráfico.
#' @param eje_x_nombre,eje_y_nombre Nombres de los ejes.
#' @param mostrar_grilla Lógico. Cuadrícula horizontal.
#' @param mostrar_valores Lógico. Etiqueta sobre cada barra.
#' @param tipo_valor Qué mide el eje Y: `"porcentaje"` o `"frecuencia"`.
#' @param horizontal Lógico. Barras horizontales (útil con nombres largos).
#' @param tamano_texto_valores,tamano_texto_ejes,tamano_texto_titulo Tamaños de texto.
#' @param ancho_barras Ancho de las barras, entre 0 y 1.
#' @param color_fondo Color de fondo.
#' @param valor_y_min,valor_y_max Límites del eje Y (opcional).
#'
#' @return Un objeto `ggplot`, que se puede seguir modificando con `+`.
#'
#' @seealso [tabla_cualitativa()], [grafico_circular()]
#'
#' @examples
#' especies <- c("Anchoveta", "Caballa", "Jurel", "Anchoveta", "Sardina",
#'               "Anchoveta", "Caballa", "Jurel", "Anchoveta", "Merluza")
#'
#' # 1) Gráfico básico: ordenado de mayor a menor frecuencia
#' grafico_barras(especies)
#'
#' # 2) Ordenado alfabéticamente y con título
#' grafico_barras(especies, ordenar = "alfabetico",
#'                titulo_grafico = "Especies capturadas",
#'                subtitulo_grafico = "Figura 1. Porcentaje y número de capturas")
#'
#' # 3) Eje Y con frecuencias absolutas y paleta de RColorBrewer
#' grafico_barras(especies, tipo_valor = "frecuencia", colores = "Set2",
#'                eje_y_nombre = "N\u00famero de capturas")
#'
#' # 4) Un color propio para cada especie
#' grafico_barras(especies, colores = c(Anchoveta = "#1b9e77", Caballa = "#d95f02",
#'                                      Jurel = "#7570b3", Sardina = "#e7298a",
#'                                      Merluza = "#66a61e"))
#'
#' # 5) Variable ordinal en su orden natural y barras horizontales
#' nivel <- c("Medio", "Alto", "Bajo", "Medio", "Medio", "Alto")
#' grafico_barras(nivel, ordenar = "ninguno", niveles = c("Bajo", "Medio", "Alto"),
#'                horizontal = TRUE, colores = "steelblue")
#'
#' # 6) Modificar el gráfico con ggplot2
#' g <- grafico_barras(especies)
#' g + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
#'
#' @export
grafico_barras <- function(datos,
                           ordenar = "frecuencia",
                           decrecer = TRUE,
                           niveles = NULL,
                           colores = NULL,
                           titulo_grafico = "Distribuci\u00f3n de frecuencias",
                           subtitulo_grafico = NULL,
                           caption_grafico = NULL,
                           eje_x_nombre = "Categor\u00edas",
                           eje_y_nombre = NULL,
                           mostrar_grilla = TRUE,
                           mostrar_valores = TRUE,
                           tipo_valor = "porcentaje",
                           horizontal = FALSE,
                           tamano_texto_valores = 3.5,
                           tamano_texto_ejes = 10,
                           tamano_texto_titulo = 14,
                           ancho_barras = 0.7,
                           color_fondo = "white",
                           valor_y_min = NULL,
                           valor_y_max = NULL) {

  if (!tipo_valor %in% c("porcentaje", "frecuencia")) {
    stop("'tipo_valor' debe ser 'porcentaje' o 'frecuencia'", call. = FALSE)
  }
  tabla_frec <- .ordenar_tabla(.frecuencias_categoricas(datos, niveles), ordenar, decrecer)

  df <- data.frame(Categoria = names(tabla_frec), fi = as.numeric(tabla_frec))
  df$hi <- round(df$fi / sum(df$fi) * 100, 2)
  df$Categoria <- factor(df$Categoria, levels = df$Categoria)   # fija el orden de las barras
  df$y <- if (tipo_valor == "porcentaje") df$hi else df$fi
  df$etiqueta <- paste0(df$hi, "% (", df$fi, ")")

  if (is.null(eje_y_nombre)) {
    eje_y_nombre <- if (tipo_valor == "porcentaje") "Porcentaje (%)" else "Frecuencia (fi)"
  }
  colores_grafico <- .colores_categorias(colores, levels(df$Categoria))

  p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$Categoria, y = .data$y, fill = .data$Categoria)) +
    ggplot2::geom_col(width = ancho_barras, show.legend = FALSE, color = NA) +
    ggplot2::scale_fill_manual(values = colores_grafico) +
    ggplot2::labs(title = titulo_grafico, subtitle = subtitulo_grafico,
                  caption = caption_grafico, x = eje_x_nombre, y = eje_y_nombre) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0, face = "bold", size = tamano_texto_titulo),
      plot.subtitle = ggplot2::element_text(hjust = 0),
      plot.caption = ggplot2::element_text(hjust = 1, face = "italic"),
      axis.text = ggplot2::element_text(size = tamano_texto_ejes),
      axis.title = ggplot2::element_text(size = tamano_texto_ejes + 2),
      panel.background = ggplot2::element_rect(fill = color_fondo, color = NA),
      plot.background = ggplot2::element_rect(fill = color_fondo, color = NA),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = if (mostrar_grilla) ggplot2::element_line(color = "gray90")
                           else ggplot2::element_blank()
    )

  if (mostrar_valores) {
    p <- p + ggplot2::geom_text(ggplot2::aes(label = .data$etiqueta),
                                vjust = if (horizontal) 0.5 else -0.5,
                                hjust = if (horizontal) -0.1 else 0.5,
                                size = tamano_texto_valores)
  }

  y_min <- if (is.null(valor_y_min)) 0 else valor_y_min
  y_max <- if (is.null(valor_y_max)) max(df$y) * 1.15 else valor_y_max
  p <- p + ggplot2::scale_y_continuous(limits = c(y_min, y_max),
                                       breaks = scales::breaks_pretty(n = 6),
                                       expand = ggplot2::expansion(mult = c(0, 0.02)))

  if (horizontal) {
    p <- p + ggplot2::coord_flip() +
      ggplot2::scale_x_discrete(limits = rev(levels(df$Categoria))) +
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     panel.grid.major.x = if (mostrar_grilla) ggplot2::element_line(color = "gray90")
                                          else ggplot2::element_blank())
  }
  p
}
