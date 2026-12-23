#' Gráficos para una variable cuantitativa agrupada en intervalos
#'
#' Dibuja los gráficos clásicos de la estadística descriptiva para datos
#' agrupados:
#'
#' * **histograma**: barras contiguas (sin espacios) sobre cada intervalo.
#' * **poligono**: une las marcas de clase; se cierra en cero en ambos extremos.
#' * **poligono_barras**: histograma con el polígono encima.
#' * **ojiva**: frecuencias acumuladas (Fi) sobre los límites superiores,
#'   empezando en 0 en el límite inferior del primer intervalo.
#' * **boxplot**: diagrama de cajas con los datos y la media.
#' * **todos**: todos los anteriores juntos.
#'
#' @param datos Vector numérico **o** el resultado de [tabla_cuantitativa()].
#' @param k,metodo,breaks Igual que en [tabla_cuantitativa()]; solo se usan si
#'   `datos` es un vector numérico.
#' @param puntos_corte,tabla_datos Alternativa a `datos`: una tabla de
#'   frecuencias (data frame con columnas `xi`, `fi`, `Fi`) y sus puntos de corte.
#' @param grafico `"histograma"`, `"poligono"`, `"poligono_barras"`, `"ojiva"`,
#'   `"boxplot"` o `"todos"`.
#' @param color_grafico Color principal.
#' @param color_secundario Color de la línea del polígono, de los puntos y de la
#'   media en el boxplot.
#' @param titulo_grafico,subtitulo_grafico,caption_grafico Textos del gráfico.
#' @param eje_x_nombre,eje_y_nombre Nombres de los ejes.
#' @param mostrar_grafico Lógico. Si `FALSE` el gráfico se devuelve sin mostrarlo.
#' @param tema_grafico `"minimal"`, `"classic"`, `"bw"`, `"light"` o `"dark"`.
#' @param mostrar_datos_boxplot Lógico. Puntos de los datos sobre el boxplot.
#' @param mostrar_media_boxplot Lógico. Línea de la media en el boxplot.
#' @param formato_salida `"grafico"` (por defecto), `"datos"` o `"ambos"`.
#'
#' @return
#' * Con un solo gráfico: un objeto `ggplot` (se puede seguir modificando con `+`).
#' * Con `grafico = "todos"`: una lista de gráficos que al imprimirse se
#'   muestran juntos (si está instalado `gridExtra`).
#' * Con `formato_salida = "datos"` o `"ambos"`: una lista con la tabla, los
#'   cortes y, en `"ambos"`, los gráficos.
#'
#' @seealso [tabla_cuantitativa()], [tabla_frecuencia()]
#'
#' @examples
#' set.seed(123)
#' edades <- round(rnorm(60, mean = 35, sd = 10))
#'
#' # 1) Histograma (por defecto)
#' graficos_cuantitativos(edades)
#'
#' # 2) Polígono de frecuencias con 6 intervalos
#' graficos_cuantitativos(edades, k = 6, grafico = "poligono")
#'
#' # 3) Histograma con el polígono encima
#' graficos_cuantitativos(edades, grafico = "poligono_barras",
#'                        titulo_grafico = "Edad de los encuestados",
#'                        eje_x_nombre = "Edad (años)")
#'
#' # 4) Ojiva: cuántos datos hay por debajo de cada límite
#' graficos_cuantitativos(edades, grafico = "ojiva")
#'
#' # 5) Diagrama de cajas con la media
#' graficos_cuantitativos(edades, grafico = "boxplot", color_grafico = "orange")
#'
#' # 6) Todos los gráficos juntos
#' graficos_cuantitativos(edades, grafico = "todos")
#'
#' # 7) Usar una tabla hecha antes con tabla_cuantitativa()
#' tabla <- tabla_cuantitativa(edades, k = 5, mostrar_tabla = FALSE)
#' graficos_cuantitativos(tabla, grafico = "poligono_barras")
#'
#' # 8) Guardar el gráfico y modificarlo con ggplot2
#' g <- graficos_cuantitativos(edades, mostrar_grafico = FALSE)
#' g + ggplot2::labs(caption = "Fuente: encuesta 2025")
#'
#' @export
graficos_cuantitativos <- function(datos = NULL,
                                   k = NULL,
                                   metodo = "sturges",
                                   breaks = NULL,
                                   puntos_corte = NULL,
                                   tabla_datos = NULL,
                                   grafico = "histograma",
                                   color_grafico = "steelblue",
                                   color_secundario = "tomato",
                                   titulo_grafico = NULL,
                                   subtitulo_grafico = NULL,
                                   caption_grafico = NULL,
                                   eje_x_nombre = NULL,
                                   eje_y_nombre = NULL,
                                   mostrar_grafico = TRUE,
                                   tema_grafico = "minimal",
                                   mostrar_datos_boxplot = TRUE,
                                   mostrar_media_boxplot = TRUE,
                                   formato_salida = "grafico") {

  tipos <- c("histograma", "poligono", "poligono_barras", "ojiva", "boxplot", "todos")
  if (!grafico %in% tipos) {
    stop("'grafico' debe ser: '", paste(tipos, collapse = "', '"), "'", call. = FALSE)
  }
  if (!formato_salida %in% c("grafico", "datos", "ambos")) {
    stop("'formato_salida' debe ser 'grafico', 'datos' o 'ambos'", call. = FALSE)
  }
  temas <- list(minimal = ggplot2::theme_minimal(), classic = ggplot2::theme_classic(),
                bw = ggplot2::theme_bw(), light = ggplot2::theme_light(),
                dark = ggplot2::theme_dark())
  if (!tema_grafico %in% names(temas)) {
    stop("'tema_grafico' debe ser: '", paste(names(temas), collapse = "', '"), "'", call. = FALSE)
  }
  tema <- temas[[tema_grafico]]

  # ---- 1. Obtener tabla, cortes y datos originales ----
  datos_originales <- NULL
  if (is.list(datos) && !is.null(datos$tabla) && !is.null(datos$puntos_corte)) {
    # Resultado de tabla_cuantitativa()
    tabla_datos <- datos$tabla
    puntos_corte <- datos$puntos_corte
  } else if (!is.null(datos)) {
    if (!is.numeric(datos)) {
      stop("'datos' debe ser numerico o el resultado de tabla_cuantitativa()", call. = FALSE)
    }
    datos_originales <- datos[!is.na(datos)]
    if (length(datos_originales) == 0) stop("No hay datos (todos son NA)", call. = FALSE)
    puntos_corte <- .calcular_cortes(datos_originales, k = k, metodo = metodo, breaks = breaks)
    tabla_datos <- .tabla_intervalos(datos_originales, puntos_corte)
  } else if (is.null(tabla_datos) || is.null(puntos_corte)) {
    stop("Debe dar 'datos' o bien 'tabla_datos' y 'puntos_corte'", call. = FALSE)
  }
  if (is.null(tabla_datos$li)) {
    tabla_datos$li <- puntos_corte[-length(puntos_corte)]
    tabla_datos$ls <- puntos_corte[-1]
  }
  if (is.null(tabla_datos$Fi)) tabla_datos$Fi <- cumsum(tabla_datos$fi)

  aproximado <- FALSE
  if (is.null(datos_originales) && grafico %in% c("boxplot", "todos")) {
    # Sin datos originales, el boxplot se aproxima con las marcas de clase
    datos_originales <- rep(tabla_datos$xi, tabla_datos$fi)
    aproximado <- TRUE
    message("Nota: el boxplot se aproxima usando las marcas de clase (no se tienen los datos originales).")
  }

  titulo <- function(por_defecto, sufijo) {
    if (is.null(titulo_grafico)) por_defecto else paste0(titulo_grafico, " - ", sufijo)
  }
  eje_x <- function(por_defecto) if (is.null(eje_x_nombre)) por_defecto else eje_x_nombre
  eje_y <- function(por_defecto) if (is.null(eje_y_nombre)) por_defecto else eje_y_nombre
  textos <- function(t, x, y) {
    ggplot2::labs(title = t, subtitle = subtitulo_grafico, caption = caption_grafico, x = x, y = y)
  }
  cortes_eje <- ggplot2::scale_x_continuous(breaks = round(puntos_corte, 2))

  amplitud <- diff(puntos_corte)
  poligono_df <- data.frame(
    x = c(tabla_datos$xi[1] - amplitud[1], tabla_datos$xi,
          tabla_datos$xi[nrow(tabla_datos)] + amplitud[length(amplitud)]),
    y = c(0, tabla_datos$fi, 0)
  )
  graficos <- list()

  if (grafico %in% c("histograma", "todos")) {
    graficos$histograma <- ggplot2::ggplot() +
      ggplot2::geom_rect(data = tabla_datos,
                         ggplot2::aes(xmin = .data$li, xmax = .data$ls, ymin = 0, ymax = .data$fi),
                         fill = color_grafico, color = "white", alpha = 0.85) +
      cortes_eje +
      textos(titulo("Histograma de frecuencias", "Histograma"), eje_x("Valor"), eje_y("Frecuencia (fi)")) +
      tema + .tema_titulos()
  }

  if (grafico %in% c("poligono", "todos")) {
    graficos$poligono <- ggplot2::ggplot(poligono_df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(color = color_grafico, linewidth = 1) +
      ggplot2::geom_point(color = color_grafico, size = 3) +
      textos(titulo("Pol\u00edgono de frecuencias", "Pol\u00edgono"),
             eje_x("Marca de clase (xi)"), eje_y("Frecuencia (fi)")) +
      tema + .tema_titulos()
  }

  if (grafico %in% c("poligono_barras", "todos")) {
    graficos$poligono_barras <- ggplot2::ggplot() +
      ggplot2::geom_rect(data = tabla_datos,
                         ggplot2::aes(xmin = .data$li, xmax = .data$ls, ymin = 0, ymax = .data$fi),
                         fill = color_grafico, color = "white", alpha = 0.5) +
      ggplot2::geom_line(data = poligono_df, ggplot2::aes(x = .data$x, y = .data$y),
                         color = color_secundario, linewidth = 1.2) +
      ggplot2::geom_point(data = poligono_df, ggplot2::aes(x = .data$x, y = .data$y),
                          color = color_secundario, size = 3) +
      textos(titulo("Histograma y pol\u00edgono de frecuencias", "Pol\u00edgono con barras"),
             eje_x("Valor"), eje_y("Frecuencia (fi)")) +
      tema + .tema_titulos()
  }

  if (grafico %in% c("ojiva", "todos")) {
    ojiva_df <- data.frame(x = c(tabla_datos$li[1], tabla_datos$ls),
                           y = c(0, tabla_datos$Fi))
    graficos$ojiva <- ggplot2::ggplot(ojiva_df, ggplot2::aes(x = .data$x, y = .data$y)) +
      ggplot2::geom_line(color = color_grafico, linewidth = 1) +
      ggplot2::geom_point(color = color_grafico, size = 3) +
      cortes_eje +
      textos(titulo("Ojiva (frecuencias acumuladas)", "Ojiva"),
             eje_x("L\u00edmite superior del intervalo"), eje_y("Frecuencia acumulada (Fi)")) +
      tema + .tema_titulos()
  }

  if (grafico %in% c("boxplot", "todos")) {
    p_box <- ggplot2::ggplot(data.frame(valor = datos_originales),
                             ggplot2::aes(x = .data$valor, y = 0)) +
      ggplot2::geom_boxplot(fill = color_grafico, alpha = 0.7, width = 0.5,
                            outlier.shape = if (mostrar_datos_boxplot) NA else 19) +
      ggplot2::scale_y_continuous(limits = c(-0.5, 0.5), breaks = NULL) +
      textos(titulo("Diagrama de cajas", "Diagrama de cajas"), eje_x("Valor"), NULL) +
      tema + .tema_titulos()
    if (aproximado) {
      p_box <- p_box + ggplot2::labs(subtitle = "Aproximado con las marcas de clase")
    }
    if (mostrar_datos_boxplot) {
      p_box <- p_box + ggplot2::geom_jitter(width = 0, height = 0.15, alpha = 0.5,
                                            color = color_secundario, size = 1.5)
    }
    if (mostrar_media_boxplot) {
      media <- mean(datos_originales)
      p_box <- p_box +
        ggplot2::geom_vline(xintercept = media, color = color_secundario,
                            linetype = "dashed", linewidth = 1) +
        ggplot2::annotate("label", x = media, y = 0.42,
                          label = paste("Media =", round(media, 2)),
                          color = color_secundario, size = 3.5)
    }
    graficos$boxplot <- p_box
  }

  # ---- 3. Salida ----
  if (formato_salida == "datos") {
    return(list(tabla_datos = tabla_datos, puntos_corte = puntos_corte,
                datos_originales = datos_originales))
  }
  if (grafico == "todos") {
    salida <- structure(graficos, class = c("graficos_rodas", "list"),
                        titulo = if (is.null(titulo_grafico)) "An\u00e1lisis gr\u00e1fico de los datos" else titulo_grafico)
  } else {
    salida <- graficos[[grafico]]
  }
  if (formato_salida == "ambos") {
    return(list(graficos = graficos, tabla_datos = tabla_datos,
                puntos_corte = puntos_corte, datos_originales = datos_originales))
  }
  if (mostrar_grafico) salida else invisible(salida)
}

#' Mostrar varios gráficos de RodasEstadistica juntos
#'
#' Método de impresión para el resultado de
#' `graficos_cuantitativos(grafico = "todos")`. Si está instalado `gridExtra`
#' los muestra en una cuadrícula; si no, uno detrás de otro.
#'
#' @param x Lista de gráficos de clase `graficos_rodas`.
#' @param ... Ignorado.
#' @return `x`, de forma invisible.
#' @examples
#' g <- graficos_cuantitativos(rnorm(50), grafico = "todos", mostrar_grafico = FALSE)
#' print(g)          # todos juntos
#' g$histograma      # solo uno de ellos
#' @export
print.graficos_rodas <- function(x, ...) {
  graficos <- unclass(x)
  attr(graficos, "titulo") <- NULL
  if (requireNamespace("gridExtra", quietly = TRUE) && length(graficos) > 1) {
    gridExtra::grid.arrange(grobs = graficos, ncol = 2, top = attr(x, "titulo"))
  } else {
    for (g in graficos) print(g)
  }
  invisible(x)
}
