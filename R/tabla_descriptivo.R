#' Tabla formateada a partir de un resumen de estadísticas descriptivas
#'
#' Recibe un data frame con estadísticas ya calculadas (por ejemplo con
#' `aggregate()` o con `dplyr::group_by() |> dplyr::summarise()`) y lo
#' presenta como una tabla con estilo:
#'
#' * Redondea las columnas numéricas.
#' * Permite renombrar columnas.
#' * Si hay una columna de grupo con valores repetidos (por ejemplo, varios
#'   cultivos dentro de cada temperatura), agrupa las filas en bloques con un
#'   color por grupo.
#' * Si no hay grupos, pone un encabezado general con `nombre_sin_grupo`.
#'
#' Las columnas de texto o factor se consideran variables de agrupación.
#'
#' @param resumen Data frame con las estadísticas descriptivas.
#' @param columnas_renombrar Vector con nombre: `c(nuevo = "original")`.
#' @param variable_grupo Columna con la que formar los bloques. Por defecto, la
#'   primera columna de texto/factor si tiene valores repetidos.
#' @param nombre_sin_grupo Encabezado cuando no hay grupos.
#' @param colores_grupos Colores de fondo de los bloques (se reciclan).
#' @param caption Título de la tabla.
#' @param formato `"html"` o `"latex"`.
#' @param decimales Decimales para las columnas numéricas. Cada columna se
#'   muestra con los mismos decimales; las columnas de números enteros (como
#'   `n`) se muestran sin decimales.
#' @param color_encabezado Color de fondo de la fila de títulos.
#' @param color_total Color de fondo de las filas cuyo grupo es `"Total"`
#'   (`NULL` para no destacarlas).
#'
#' @return Un objeto `kableExtra` (se muestra al imprimirlo).
#'
#' @examples
#' # Rendimiento (t/ha) de tres cultivos con dos temperaturas
#' datos <- data.frame(
#'   Temperatura = rep(c("Baja", "Alta"), each = 9),
#'   Cultivo = rep(rep(c("Maíz", "Trigo", "Arroz"), each = 3), times = 2),
#'   Rendimiento = c(5.1, 5.3, 4.9, 3.2, 3.5, 3.1, 6.0, 6.2, 5.8,
#'                   4.2, 4.0, 4.4, 2.8, 2.6, 3.0, 6.8, 7.1, 6.9)
#' )
#'
#' # 1) Resumen por Temperatura y Cultivo con aggregate() (R base)
#' resumen <- aggregate(Rendimiento ~ Temperatura + Cultivo, data = datos,
#'                      FUN = function(x) c(n = length(x), media = mean(x), de = sd(x)))
#' resumen <- do.call(data.frame, resumen)
#' names(resumen) <- c("Temperatura", "Cultivo", "n", "media", "de")
#'
#' # Tabla agrupada en bloques por Temperatura
#' tabla_descriptivo(resumen)
#'
#' # 2) Renombrar columnas (nuevo = "original")
#' tabla_descriptivo(resumen,
#'                   columnas_renombrar = c(Media = "media", `Desv. est.` = "de"),
#'                   caption = "Rendimiento por temperatura y cultivo")
#'
#' # 3) Bloques por Cultivo en vez de Temperatura
#' tabla_descriptivo(resumen, variable_grupo = "Cultivo")
#'
#' # 4) Resumen global, sin grupos
#' global <- data.frame(n = nrow(datos),
#'                      media = mean(datos$Rendimiento),
#'                      mediana = median(datos$Rendimiento),
#'                      de = sd(datos$Rendimiento))
#' tabla_descriptivo(global, nombre_sin_grupo = "Todos los cultivos")
#'
#' @export
tabla_descriptivo <- function(resumen,
                              columnas_renombrar = NULL,
                              variable_grupo = NULL,
                              nombre_sin_grupo = "Datos globales",
                              colores_grupos = c("#e6f7ff", "#fff2e6", "#ffe6e6", "#e6ffe6", "#f7e6ff"),
                              caption = "Estad\u00edsticas descriptivas",
                              formato = "html",
                              decimales = 2,
                              color_encabezado = "steelblue",
                              color_total = "#eeeeee") {

  if (!is.data.frame(resumen)) stop("'resumen' debe ser un data frame", call. = FALSE)
  if (!formato %in% c("html", "latex")) stop("'formato' debe ser 'html' o 'latex'", call. = FALSE)
  tabla <- as.data.frame(resumen, stringsAsFactors = FALSE)

  # 1. Renombrar (se hace antes de buscar grupos para que todo use los nombres nuevos)
  if (!is.null(columnas_renombrar)) {
    originales <- as.character(columnas_renombrar)
    faltan <- setdiff(originales, names(tabla))
    if (length(faltan) > 0) {
      stop("Estas columnas no existen: ", paste(faltan, collapse = ", "), call. = FALSE)
    }
    names(tabla)[match(originales, names(tabla))] <- names(columnas_renombrar)
    if (!is.null(variable_grupo) && variable_grupo %in% originales) {
      variable_grupo <- names(columnas_renombrar)[match(variable_grupo, originales)]
    }
  }

  # 2. Detectar la variable de grupo
  columnas_grupo <- names(tabla)[!vapply(tabla, is.numeric, logical(1))]
  if (!is.null(variable_grupo)) {
    if (!variable_grupo %in% names(tabla)) {
      stop("La variable de agrupacion '", variable_grupo, "' no existe en el data frame", call. = FALSE)
    }
  } else if (length(columnas_grupo) > 0 && anyDuplicated(tabla[[columnas_grupo[1]]]) > 0) {
    variable_grupo <- columnas_grupo[1]
  }

  if (!is.null(variable_grupo)) {
    # Ordenar por grupo (manteniendo el orden de aparicion) para que los bloques sean contiguos
    grupos <- unique(as.character(tabla[[variable_grupo]]))
    tabla <- tabla[order(match(as.character(tabla[[variable_grupo]]), grupos)), , drop = FALSE]
    valores_grupo <- as.character(tabla[[variable_grupo]])
    tabla_mostrar <- tabla[, names(tabla) != variable_grupo, drop = FALSE]
  } else {
    tabla_mostrar <- tabla
  }

  # 3. Numeros con los mismos decimales en cada columna
  #    (las columnas de enteros, como n, se muestran sin decimales)
  numericas <- vapply(tabla_mostrar, is.numeric, logical(1))
  alineacion <- ifelse(numericas, "c", "l")
  filas_total <- which(Reduce(`|`, lapply(tabla_mostrar[!numericas], function(x) {
    as.character(x) %in% "Total"
  }), init = rep(FALSE, nrow(tabla_mostrar))))
  tabla_mostrar[numericas] <- lapply(tabla_mostrar[numericas], .formatear_numeros,
                                     decimales = decimales)

  tabla_kable <- kableExtra::kbl(tabla_mostrar, format = formato, caption = caption,
                                 align = alineacion, row.names = FALSE)
  tabla_kable <- kableExtra::kable_styling(
    tabla_kable,
    bootstrap_options = c("striped", "hover", "condensed", "responsive"),
    full_width = FALSE, position = "center"
  )
  tabla_kable <- kableExtra::row_spec(tabla_kable, 0, background = color_encabezado,
                                      color = "white", bold = TRUE)

  # Columnas de texto restantes en negrita
  negritas <- which(names(tabla_mostrar) %in% columnas_grupo)
  if (length(negritas) > 0) {
    tabla_kable <- kableExtra::column_spec(tabla_kable, negritas, bold = TRUE)
  }

  # Filas "Total" destacadas
  if (length(filas_total) > 0 && !is.null(color_total)) {
    tabla_kable <- kableExtra::row_spec(tabla_kable, filas_total, bold = TRUE,
                                        background = color_total)
  }

  if (!is.null(variable_grupo)) {
    for (i in seq_along(grupos)) {
      filas <- which(valores_grupo == grupos[i])
      tabla_kable <- kableExtra::pack_rows(
        tabla_kable,
        group_label = paste0(variable_grupo, ": ", grupos[i]),
        start_row = min(filas), end_row = max(filas),
        background = colores_grupos[(i - 1) %% length(colores_grupos) + 1]
      )
    }
  } else {
    encabezado <- stats::setNames(ncol(tabla_mostrar), nombre_sin_grupo)
    tabla_kable <- kableExtra::add_header_above(tabla_kable, encabezado,
                                                background = colores_grupos[1],
                                                bold = TRUE)
  }

  tabla_kable
}

# Da formato de texto a una columna numerica: todos con los mismos decimales.
# Si todos los valores son enteros (por ejemplo n), se muestran sin decimales.
.formatear_numeros <- function(x, decimales = 2) {
  validos <- x[is.finite(x)]
  enteros <- length(validos) > 0 && all(abs(validos - round(validos)) < 1e-9)
  texto <- formatC(x, format = "f", digits = if (enteros) 0 else decimales)
  texto[is.na(x)] <- ""
  texto
}
