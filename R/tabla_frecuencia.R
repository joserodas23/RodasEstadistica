#' Tabla de frecuencias por intervalos y sus gráficos en un solo paso
#'
#' Atajo que combina [tabla_cuantitativa()] y [graficos_cuantitativos()]:
#' construye la tabla de frecuencias (xi, fi, Fi, hi%, Hi%) y, si se pide,
#' el histograma, el polígono de frecuencias y la ojiva con los mismos intervalos.
#'
#' @inheritParams tabla_cuantitativa
#' @param mostrar_tabla Lógico. Si `TRUE` muestra la tabla y los gráficos.
#' @param grafico `"ninguno"`, `"histograma"`, `"poligono"`, `"ojiva"` o
#'   `"todos"` (los tres).
#' @param color_grafico Color de los gráficos.
#' @param titulo_grafico,subtitulo_grafico,caption_grafico Textos de los gráficos.
#' @param eje_x_nombre,eje_y_nombre Nombres de los ejes de los gráficos.
#'
#' @return Un objeto `tabla_rodas` con todo lo de [tabla_cuantitativa()] más
#'   `$graficos`, una lista con los gráficos `ggplot` pedidos.
#'
#' @seealso [tabla_cuantitativa()], [graficos_cuantitativos()]
#'
#' @examples
#' # Tiempo (minutos) que tardan 50 clientes en ser atendidos
#' set.seed(42)
#' tiempos <- round(rexp(50, rate = 1/8), 1)
#'
#' # 1) Solo la tabla (intervalos según Sturges)
#' tabla_frecuencia(tiempos, formato_tabla = "simple")
#'
#' # 2) Tabla + histograma
#' tabla_frecuencia(tiempos, k = 6, grafico = "histograma", formato_tabla = "simple")
#'
#' # 3) Tabla + histograma, polígono y ojiva con un título común
#' tabla_frecuencia(tiempos, k = 6, grafico = "todos",
#'                  titulo_grafico = "Tiempo de atención",
#'                  eje_x_nombre = "Minutos",
#'                  formato_tabla = "simple")
#'
#' # 4) Intervalos escritos como [a b] y cortes manuales
#' tabla_frecuencia(tiempos, metodo = "manual",
#'                  breaks = seq(0, 60, by = 10),
#'                  intervalo_cerrado = TRUE,
#'                  formato_tabla = "simple")
#'
#' # 5) Etiquetas propias (una por intervalo: aquí 3 intervalos)
#' tabla_frecuencia(tiempos, metodo = "manual",
#'                  breaks = c(0, 5, 15, 60),
#'                  labels = c("Rápido", "Normal", "Lento"),
#'                  formato_tabla = "simple")
#'
#' # 6) Guardar el resultado sin mostrar nada y usar sus partes
#' res <- tabla_frecuencia(tiempos, grafico = "todos", mostrar_tabla = FALSE)
#' res$tabla               # números
#' res$graficos$ojiva      # un gráfico concreto
#'
#' @export
tabla_frecuencia <- function(datos,
                             k = NULL,
                             digitos = 2,
                             metodo = "sturges",
                             breaks = NULL,
                             mostrar_tabla = TRUE,
                             color_encabezado = "steelblue",
                             grafico = "ninguno",
                             color_grafico = "steelblue",
                             titulo_grafico = NULL,
                             subtitulo_grafico = NULL,
                             caption_grafico = NULL,
                             eje_x_nombre = NULL,
                             eje_y_nombre = NULL,
                             intervalo_cerrado = FALSE,
                             labels = NULL,
                             formato_tabla = "html") {

  tipos <- c("ninguno", "histograma", "poligono", "ojiva", "todos")
  if (!grafico %in% tipos) {
    stop("'grafico' debe ser: '", paste(tipos, collapse = "', '"), "'", call. = FALSE)
  }

  resultado <- tabla_cuantitativa(datos, k = k, digitos = digitos, metodo = metodo,
                                  breaks = breaks, mostrar_tabla = mostrar_tabla,
                                  color_encabezado = color_encabezado,
                                  intervalo_cerrado = intervalo_cerrado,
                                  labels = labels, formato_tabla = formato_tabla)

  pedidos <- if (grafico == "todos") c("histograma", "poligono", "ojiva")
             else if (grafico == "ninguno") character(0) else grafico
  resultado$graficos <- stats::setNames(lapply(pedidos, function(g) {
    graficos_cuantitativos(tabla_datos = resultado$tabla,
                           puntos_corte = resultado$puntos_corte,
                           grafico = g,
                           color_grafico = color_grafico,
                           titulo_grafico = titulo_grafico,
                           subtitulo_grafico = subtitulo_grafico,
                           caption_grafico = caption_grafico,
                           eje_x_nombre = eje_x_nombre,
                           eje_y_nombre = eje_y_nombre,
                           mostrar_grafico = FALSE)
  }), pedidos)

  if (mostrar_tabla) resultado else invisible(resultado)
}
