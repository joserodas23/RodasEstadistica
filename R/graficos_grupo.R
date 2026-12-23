#' Gráficos para comparar una variable numérica entre grupos
#'
#' Compara la distribución de una variable numérica (estatura, ingreso, nota…)
#' entre varias poblaciones (sexo, ciudad, tratamiento…). Trabaja con los
#' **datos originales**, una fila por caso.
#'
#' Tipos de gráfico (`tipo`):
#'
#' * `"boxplot"`: diagrama de cajas por grupo, con la media (rombo blanco).
#' * `"violin"`: forma de la distribución con un boxplot pequeño dentro.
#' * `"puntos"`: cada dato como un punto y una línea en la media.
#' * `"media"`: barras con la media de cada grupo y su barra de error
#'   (intervalo de confianza, desviación estándar o error estándar).
#' * `"histograma"`: un histograma por grupo, uno debajo de otro, con la misma escala.
#' * `"densidad"`: curvas de densidad superpuestas, con la media de cada grupo.
#'
#' Con `faceta` se separa además en paneles por una segunda variable (por
#' ejemplo, comparar por sexo dentro de cada ciudad).
#'
#' @param datos Data frame con los datos originales.
#' @param variable Nombre de la columna numérica a comparar.
#' @param grupo Nombre de la columna que define los grupos (por ejemplo
#'   `"sexo"`). `NULL` = un solo grupo (toda la muestra).
#' @param tipo `"boxplot"`, `"violin"`, `"puntos"`, `"media"`, `"histograma"`
#'   o `"densidad"`.
#' @param faceta Nombre de una segunda columna para separar en paneles
#'   (opcional).
#' @param colores `NULL` (colores suaves por defecto), un color, una paleta de
#'   RColorBrewer (`"Set2"`) o un vector de colores (con nombre por grupo, si
#'   se quiere).
#' @param mostrar_media Lógico. Marca la media de cada grupo.
#' @param mostrar_puntos Lógico. En `"boxplot"` y `"violin"`, dibuja también los datos.
#' @param mostrar_n Lógico. Añade el tamaño de cada grupo, "(n = 40)", a su
#'   nombre (si no hay `faceta`).
#' @param barra_error Para `tipo = "media"`: `"ic95"` (intervalo de confianza
#'   del 95 %), `"de"` (± desviación estándar), `"ee"` (± error estándar) o
#'   `"ninguna"`.
#' @param bins Número de barras del histograma. Por defecto, regla de Sturges.
#' @param horizontal Lógico. Gira el gráfico (grupos en el eje vertical).
#' @param titulo,subtitulo,caption Textos del gráfico. El título por defecto es
#'   "variable según grupo".
#' @param eje_x,eje_y Nombres de los ejes (por defecto se ponen solos).
#' @param tema `"minimal"`, `"classic"`, `"bw"` o `"light"`.
#'
#' @return Un objeto `ggplot` (se puede seguir modificando con `+`).
#'
#' @seealso [descriptivos_grupo()] para la tabla de estadísticos por grupo.
#'
#' @examples
#' # 'encuesta' son datos simulados que vienen con el paquete
#'
#' # 1) Diagrama de cajas: estatura de hombres y mujeres
#' graficos_grupo(encuesta, variable = "estatura", grupo = "sexo")
#'
#' # 2) Lo mismo con los datos encima y otros colores
#' graficos_grupo(encuesta, "estatura", "sexo", mostrar_puntos = TRUE,
#'                colores = c(Hombre = "#4E79A7", Mujer = "#E15759"))
#'
#' # 3) Violín: forma de la distribución del ingreso en cada ciudad
#' graficos_grupo(encuesta, "ingreso", "ciudad", tipo = "violin")
#'
#' # 4) Medias con intervalo de confianza del 95 %
#' graficos_grupo(encuesta, "peso", "ciudad", tipo = "media")
#'
#' # 5) Medias ± desviación estándar
#' graficos_grupo(encuesta, "peso", "ciudad", tipo = "media", barra_error = "de")
#'
#' # 6) Histogramas por sexo con la misma escala
#' graficos_grupo(encuesta, "estatura", "sexo", tipo = "histograma")
#'
#' # 7) Densidades superpuestas
#' graficos_grupo(encuesta, "estatura", "sexo", tipo = "densidad")
#'
#' # 8) Sexo dentro de cada ciudad (paneles por ciudad)
#' graficos_grupo(encuesta, "peso", grupo = "sexo", faceta = "ciudad")
#'
#' # 9) Horizontal y con títulos propios
#' graficos_grupo(encuesta, "ingreso", "ciudad", horizontal = TRUE,
#'                titulo = "Ingreso mensual por ciudad",
#'                eje_y = "Ingreso", caption = "Fuente: encuesta simulada")
#'
#' # 10) Guardar el gráfico y modificarlo con ggplot2
#' g <- graficos_grupo(encuesta, "edad", "sexo")
#' g + ggplot2::theme(legend.position = "none")
#'
#' @export
graficos_grupo <- function(datos,
                           variable,
                           grupo = NULL,
                           tipo = "boxplot",
                           faceta = NULL,
                           colores = NULL,
                           mostrar_media = TRUE,
                           mostrar_puntos = FALSE,
                           mostrar_n = TRUE,
                           barra_error = "ic95",
                           bins = NULL,
                           horizontal = FALSE,
                           titulo = NULL,
                           subtitulo = NULL,
                           caption = NULL,
                           eje_x = NULL,
                           eje_y = NULL,
                           tema = "minimal") {

  # ---- Validaciones -------------------------------------------------------
  if (!is.data.frame(datos)) stop("'datos' debe ser un data frame", call. = FALSE)
  tipos <- c("boxplot", "violin", "puntos", "media", "histograma", "densidad")
  if (!tipo %in% tipos) {
    stop("'tipo' debe ser: '", paste(tipos, collapse = "', '"), "'", call. = FALSE)
  }
  for (col in c(variable, grupo, faceta)) {
    if (!col %in% names(datos)) stop("La columna '", col, "' no existe en 'datos'", call. = FALSE)
  }
  if (!is.numeric(datos[[variable]])) {
    stop("'", variable, "' no es numerica. Para variables categoricas use grafico_barras().",
         call. = FALSE)
  }
  if (!barra_error %in% c("ic95", "de", "ee", "ninguna")) {
    stop("'barra_error' debe ser 'ic95', 'de', 'ee' o 'ninguna'", call. = FALSE)
  }
  temas <- list(minimal = ggplot2::theme_minimal(), classic = ggplot2::theme_classic(),
                bw = ggplot2::theme_bw(), light = ggplot2::theme_light())
  if (!tema %in% names(temas)) {
    stop("'tema' debe ser: '", paste(names(temas), collapse = "', '"), "'", call. = FALSE)
  }

  # ---- Datos en formato comun: y, g (grupo), f (faceta) -------------------
  como_factor <- function(x) droplevels(if (is.factor(x)) x else factor(x))
  df <- data.frame(y = datos[[variable]])
  df$g <- if (is.null(grupo)) factor("Todos") else datos[[grupo]]
  if (!is.null(faceta)) df$f <- datos[[faceta]]
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (nrow(df) == 0) stop("No quedan datos despues de quitar los NA", call. = FALSE)
  df$g <- como_factor(df$g)
  if (!is.null(faceta)) df$f <- como_factor(df$f)

  # Colores por grupo, en el orden de los niveles
  niveles <- levels(df$g)
  paleta <- .colores_categorias(colores, niveles)
  if (all(niveles %in% names(paleta))) {
    paleta <- paleta[niveles]
  } else {
    paleta <- stats::setNames(rep(unname(paleta), length.out = length(niveles)), niveles)
  }
  if (is.null(grupo) && is.null(colores)) paleta[] <- "#7FA7D6"

  # Nombre del grupo con su tamano: "Mujer (n = 75)"
  if (mostrar_n && is.null(faceta)) {
    tamanos <- as.numeric(table(df$g)[niveles])
    separador <- if (tipo %in% c("histograma", "densidad")) " " else "\n"
    nuevos <- paste0(niveles, separador, "(n = ", tamanos, ")")
    levels(df$g) <- nuevos
    names(paleta) <- nuevos
  }

  # Medias por grupo (y por faceta), para las lineas verticales
  medias_grupo <- function() {
    claves <- if (is.null(faceta)) list(g = df$g) else list(g = df$g, f = df$f)
    stats::aggregate(list(y = df$y), by = claves, FUN = mean)
  }

  # Textos por defecto
  if (is.null(titulo)) {
    por <- c(grupo, faceta)
    titulo <- if (length(por) == 0) variable else
      paste(variable, "seg\u00fan", paste(por, collapse = " y "))
  }
  nombre_grupo <- if (is.null(grupo)) "" else grupo

  media_punto <- function() {
    ggplot2::stat_summary(fun = mean, geom = "point", shape = 23, size = 3,
                          fill = "white", color = "black")
  }

  # ---- Graficos -----------------------------------------------------------
  if (tipo == "boxplot") {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$y, fill = .data$g)) +
      ggplot2::geom_boxplot(alpha = 0.75, width = 0.6,
                            outlier.shape = if (mostrar_puntos) NA else 19)
    if (mostrar_puntos) p <- p + ggplot2::geom_jitter(width = 0.15, alpha = 0.45, size = 1.5)
    if (mostrar_media) p <- p + media_punto()
    if (is.null(caption) && mostrar_media) caption <- "Rombo blanco = media"

  } else if (tipo == "violin") {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$y, fill = .data$g)) +
      ggplot2::geom_violin(alpha = 0.6, color = "grey40") +
      ggplot2::geom_boxplot(width = 0.12, fill = "white", outlier.shape = NA)
    if (mostrar_puntos) p <- p + ggplot2::geom_jitter(width = 0.08, alpha = 0.35, size = 1.2)
    if (mostrar_media) p <- p + media_punto()
    if (is.null(caption) && mostrar_media) caption <- "Rombo blanco = media"

  } else if (tipo == "puntos") {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$y, color = .data$g)) +
      ggplot2::geom_jitter(width = 0.15, alpha = 0.7, size = 2)
    if (mostrar_media) {
      p <- p + ggplot2::stat_summary(fun = mean, fun.min = mean, fun.max = mean,
                                     geom = "crossbar", width = 0.5, color = "black")
      if (is.null(caption)) caption <- "L\u00ednea negra = media"
    }

  } else if (tipo == "media") {
    claves <- if (is.null(faceta)) list(g = df$g) else list(g = df$g, f = df$f)
    resumen <- stats::aggregate(df$y, by = claves, FUN = function(x) {
      n <- length(x)
      de <- if (n > 1) stats::sd(x) else NA_real_
      margen <- switch(barra_error,
                       ic95 = if (n > 1) stats::qt(0.975, n - 1) * de / sqrt(n) else NA_real_,
                       de = de,
                       ee = de / sqrt(n),
                       ninguna = 0)
      c(media = mean(x), margen = margen)
    })
    resumen <- data.frame(resumen[names(claves)], resumen$x)
    p <- ggplot2::ggplot(resumen, ggplot2::aes(x = .data$g, y = .data$media, fill = .data$g)) +
      ggplot2::geom_col(width = 0.6, alpha = 0.85)
    if (barra_error != "ninguna") {
      p <- p + ggplot2::geom_errorbar(
        ggplot2::aes(ymin = .data$media - .data$margen, ymax = .data$media + .data$margen),
        width = 0.15, linewidth = 0.6)
    }
    p <- p + ggplot2::geom_text(ggplot2::aes(y = .data$media / 2,
                                             label = format(round(.data$media, 2), nsmall = 2)),
                                fontface = "bold", size = 3.8)
    if (is.null(caption)) {
      caption <- switch(barra_error,
                        ic95 = "Barras de error: intervalo de confianza del 95% de la media",
                        de = "Barras de error: \u00b1 1 desviaci\u00f3n est\u00e1ndar",
                        ee = "Barras de error: \u00b1 1 error est\u00e1ndar",
                        ninguna = NULL)
    }
    if (is.null(eje_y)) eje_y <- paste("Media de", variable)

  } else if (tipo == "histograma") {
    if (is.null(bins)) bins <- max(1, grDevices::nclass.Sturges(df$y))
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$y, fill = .data$g)) +
      ggplot2::geom_histogram(bins = bins, color = "white", alpha = 0.85)
    if (mostrar_media) {
      medias <- medias_grupo()
      p <- p + ggplot2::geom_vline(data = medias, ggplot2::aes(xintercept = .data$y),
                                   linetype = "dashed", linewidth = 0.7)
      if (is.null(caption)) caption <- "L\u00ednea discontinua = media"
    }
    if (is.null(eje_x)) eje_x <- variable
    if (is.null(eje_y)) eje_y <- "Frecuencia"

  } else if (tipo == "densidad") {
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$y, fill = .data$g, color = .data$g)) +
      ggplot2::geom_density(alpha = 0.35, linewidth = 0.8)
    if (mostrar_media) {
      medias <- medias_grupo()
      p <- p + ggplot2::geom_vline(data = medias,
                                   ggplot2::aes(xintercept = .data$y, color = .data$g),
                                   linetype = "dashed", linewidth = 0.7, show.legend = FALSE)
      if (is.null(caption)) caption <- "L\u00edneas discontinuas = media de cada grupo"
    }
    p <- p + ggplot2::scale_color_manual(values = paleta, name = nombre_grupo)
    if (is.null(eje_x)) eje_x <- variable
    if (is.null(eje_y)) eje_y <- "Densidad"
  }

  # ---- Paneles ------------------------------------------------------------
  if (tipo == "histograma") {
    if (!is.null(faceta)) {
      p <- p + ggplot2::facet_grid(g ~ f)
    } else if (!is.null(grupo)) {
      p <- p + ggplot2::facet_wrap(~g, ncol = 1)
    }
  } else if (!is.null(faceta)) {
    p <- p + ggplot2::facet_wrap(~f)
  }

  # ---- Colores, textos y tema --------------------------------------------
  escala <- if (tipo == "puntos") ggplot2::scale_color_manual else ggplot2::scale_fill_manual
  p <- p + escala(values = paleta, name = nombre_grupo)

  if (tipo %in% c("boxplot", "violin", "puntos", "media")) {
    if (is.null(eje_x)) eje_x <- nombre_grupo
    if (is.null(eje_y)) eje_y <- variable
    if (tipo == "media") {
      p <- p + ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0, 0.08)))
    }
    if (horizontal) p <- p + ggplot2::coord_flip()
  }

  p <- p +
    ggplot2::labs(title = titulo, subtitle = subtitulo, caption = caption,
                  x = eje_x, y = eje_y) +
    temas[[tema]] + .tema_titulos()

  # Leyenda solo donde hace falta (densidad); en el resto el grupo ya esta en el eje
  posicion <- if (tipo == "densidad" && !is.null(grupo)) "top" else "none"
  p + ggplot2::theme(legend.position = posicion)
}
