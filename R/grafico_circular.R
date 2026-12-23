#' Gráfico circular (de pastel o de dona) para una variable cualitativa
#'
#' Dibuja un gráfico circular limpio, sin ejes ni bordes, con el porcentaje y
#' la frecuencia de cada categoría, por ejemplo `40% (8)`. Las categorías muy
#' pequeñas pueden quedarse sin etiqueta (`minimo_porcentaje_etiquetas`) para
#' que no se amontonen.
#'
#' @param datos Vector de caracteres o factor. Los `NA` se eliminan.
#' @param ordenar `"frecuencia"` (por defecto), `"alfabetico"` o `"ninguno"`.
#'   Los sectores se dibujan en ese orden, en el sentido de las agujas del reloj.
#' @param decrecer Lógico. Con `ordenar = "frecuencia"`, de mayor a menor.
#' @param niveles Vector con el orden de las categorías (con `ordenar = "ninguno"`).
#' @param colores `NULL`, un nombre de paleta de RColorBrewer o un vector de
#'   colores (con nombres para asignarlos a cada categoría).
#' @param titulo_grafico,subtitulo_grafico,caption_grafico Textos del gráfico.
#' @param mostrar_valores Lógico. Etiquetas dentro de los sectores.
#' @param mostrar_porcentaje Lógico. Si `FALSE` la etiqueta solo muestra la frecuencia.
#' @param mostrar_leyenda Lógico. Mostrar la leyenda.
#' @param posicion_leyenda `"right"`, `"left"`, `"bottom"` o `"top"`.
#' @param tamano_texto_valores,tamano_texto_leyenda,tamano_texto_titulo Tamaños de texto.
#' @param minimo_porcentaje_etiquetas Porcentaje mínimo para mostrar la etiqueta.
#' @param etiquetas_con_caja Lógico. Etiquetas con fondo blanco.
#' @param relacion_circular Relación de aspecto (1 = círculo).
#' @param dona Lógico. Si `TRUE` dibuja un gráfico de dona (con hueco en el centro).
#'
#' @return Un objeto `ggplot`, que se puede seguir modificando con `+`.
#'
#' @seealso [tabla_cualitativa()], [grafico_barras()]
#'
#' @examples
#' cafe <- c("Arábica", "Robusta", "Arábica", "Arábica", "Liberica",
#'           "Robusta", "Arábica", "Robusta", "Arábica", "Arábica")
#'
#' # 1) Gráfico circular básico (sectores de mayor a menor)
#' grafico_circular(cafe)
#'
#' # 2) Con título y paleta de RColorBrewer
#' grafico_circular(cafe, titulo_grafico = "Variedad de café",
#'                  subtitulo_grafico = "Figura 2. Fincas encuestadas",
#'                  colores = "Pastel1")
#'
#' # 3) Gráfico de dona con etiquetas en caja y leyenda abajo
#' grafico_circular(cafe, dona = TRUE, etiquetas_con_caja = TRUE,
#'                  posicion_leyenda = "bottom")
#'
#' # 4) Solo frecuencias, sin porcentajes
#' grafico_circular(cafe, mostrar_porcentaje = FALSE)
#'
#' # 5) Colores propios por categoría
#' grafico_circular(cafe, colores = c("Arábica" = "#6f4e37",
#'                                    "Robusta" = "#c4a484",
#'                                    "Liberica" = "#e5d3b3"))
#'
#' @export
grafico_circular <- function(datos,
                             ordenar = "frecuencia",
                             decrecer = TRUE,
                             niveles = NULL,
                             colores = NULL,
                             titulo_grafico = "Distribuci\u00f3n de frecuencias",
                             subtitulo_grafico = NULL,
                             caption_grafico = NULL,
                             mostrar_valores = TRUE,
                             mostrar_porcentaje = TRUE,
                             mostrar_leyenda = TRUE,
                             posicion_leyenda = "right",
                             tamano_texto_valores = 3.5,
                             tamano_texto_leyenda = 10,
                             tamano_texto_titulo = 14,
                             minimo_porcentaje_etiquetas = 5,
                             etiquetas_con_caja = FALSE,
                             relacion_circular = 1,
                             dona = FALSE) {

  tabla_frec <- .ordenar_tabla(.frecuencias_categoricas(datos, niveles), ordenar, decrecer)

  df <- data.frame(Categoria = names(tabla_frec), fi = as.numeric(tabla_frec))
  df$hi <- round(df$fi / sum(df$fi) * 100, 2)
  df$Categoria <- factor(df$Categoria, levels = df$Categoria)   # fija el orden de los sectores
  texto <- if (mostrar_porcentaje) paste0(df$hi, "% (", df$fi, ")") else as.character(df$fi)
  df$etiqueta <- ifelse(df$hi >= minimo_porcentaje_etiquetas, texto, "")

  colores_grafico <- .colores_categorias(colores, levels(df$Categoria))
  x_sector <- if (dona) 2 else 1

  p <- ggplot2::ggplot(df, ggplot2::aes(x = x_sector, y = .data$fi, fill = .data$Categoria)) +
    ggplot2::geom_col(width = 1, colour = NA) +
    # direction = -1 dibuja en sentido horario empezando arriba
    ggplot2::coord_polar(theta = "y", start = 0, direction = -1) +
    ggplot2::scale_fill_manual(values = colores_grafico) +
    ggplot2::labs(title = titulo_grafico, subtitle = subtitulo_grafico, caption = caption_grafico) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = if (mostrar_leyenda) posicion_leyenda else "none",
      legend.text = ggplot2::element_text(size = tamano_texto_leyenda),
      legend.title = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(hjust = 0.5, face = "bold", size = tamano_texto_titulo,
                                         margin = ggplot2::margin(b = 10)),
      plot.subtitle = ggplot2::element_text(hjust = 0.5),
      plot.caption = ggplot2::element_text(hjust = 0)
    )
  if (dona) p <- p + ggplot2::xlim(c(0.2, 2.5))
  if (relacion_circular != 1) p <- p + ggplot2::theme(aspect.ratio = relacion_circular)

  if (mostrar_valores) {
    geom_etiqueta <- if (etiquetas_con_caja) ggplot2::geom_label else ggplot2::geom_text
    # Centro de cada sector (ggplot apila la primera categoria arriba)
    df$posicion <- sum(df$fi) - (cumsum(df$fi) - df$fi / 2)
    p <- p + geom_etiqueta(data = df[df$etiqueta != "", , drop = FALSE],
                           ggplot2::aes(y = .data$posicion, label = .data$etiqueta),
                           size = tamano_texto_valores, show.legend = FALSE)
  }
  p
}
