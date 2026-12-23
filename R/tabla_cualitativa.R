#' Tabla de frecuencias para una variable cualitativa (categórica)
#'
#' Cuenta cuántas veces aparece cada categoría y calcula:
#'
#' * **fi**: frecuencia absoluta
#' * **hi%**: frecuencia relativa en porcentaje
#' * Si la variable es **ordinal**, también **Fi** (absoluta acumulada) y
#'   **Hi%** (relativa acumulada).
#'
#' Añade una fila Total al final.
#'
#' **Variables ordinales:** las frecuencias acumuladas solo tienen sentido si
#' las categorías están en su orden natural (por ejemplo Bajo < Medio < Alto).
#' Ese orden se indica con `niveles` o pasando un `factor` con sus niveles.
#' Si no se indica, R las ordena alfabéticamente y se muestra un aviso.
#'
#' @param datos Vector de caracteres o factor. Los `NA` se eliminan.
#' @param ordinal Lógico. Si `TRUE` añade las columnas acumuladas Fi y Hi%.
#' @param niveles Vector con el orden de las categorías (recomendado para
#'   variables ordinales). Todas las categorías de `datos` deben estar en él.
#' @param ordenar `"ninguno"` (orden de `niveles`, del factor, o alfabético),
#'   `"alfabetico"` (por nombre) o `"frecuencia"`. En variables ordinales se
#'   recomienda `"ninguno"`.
#' @param decrecer Lógico. Con `ordenar = "frecuencia"`, de mayor a menor.
#' @param mostrar_tabla Lógico. Si `FALSE` solo devuelve los números.
#' @param color_encabezado Color de fondo del encabezado.
#' @param color_total Color de fondo de la fila Total.
#' @param decimales Decimales de los porcentajes.
#' @param tabla_rayada,tabla_hover,ancho_completo,mostrar_bordes Opciones de
#'   estilo (solo html).
#' @param mostrar_porcentaje Lógico. Si `TRUE` añade el símbolo `%`.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param nombres_columnas Nombres de las columnas (3, o 5 si es ordinal).
#' @param titulo_tabla Título (caption) de la tabla.
#' @param pie_tabla Nota al pie (html y latex).
#'
#' @return Un objeto `tabla_rodas` (una lista) con:
#'   * `$tabla`: data frame con `Categoria, fi, hi` (y `Fi, Hi` si es ordinal),
#'     sin la fila Total.
#'   * `$n`: total de datos.
#'   * `$kable`: la tabla formateada (o `NULL`).
#'
#' @seealso [grafico_barras()] y [grafico_circular()] para graficar la misma variable.
#'
#' @examples
#' # Medio de transporte de 12 trabajadores
#' transporte <- c("Bus", "Auto", "Bus", "Bicicleta", "Bus", "Auto",
#'                 "A pie", "Bus", "Auto", "Bus", "Bicicleta", "Bus")
#'
#' # 1) Tabla básica (categorías en orden alfabético)
#' tabla_cualitativa(transporte, formato_tabla = "simple")
#'
#' # 2) Ordenada de la más frecuente a la menos frecuente
#' tabla_cualitativa(transporte, ordenar = "frecuencia", formato_tabla = "simple")
#'
#' # 3) Variable ordinal: se indica el orden natural con 'niveles'
#' satisfaccion <- c("Alta", "Media", "Baja", "Media", "Alta", "Alta",
#'                   "Muy alta", "Media", "Baja", "Alta")
#' tabla_cualitativa(satisfaccion, ordinal = TRUE,
#'                   niveles = c("Baja", "Media", "Alta", "Muy alta"),
#'                   formato_tabla = "simple")
#'
#' # 4) Lo mismo usando un factor
#' sat_factor <- factor(satisfaccion, levels = c("Baja", "Media", "Alta", "Muy alta"))
#' tabla_cualitativa(sat_factor, ordinal = TRUE, formato_tabla = "simple")
#'
#' # 5) Nombres de columnas y título propios (en RStudio se ve como tabla HTML)
#' tabla_cualitativa(transporte,
#'                   nombres_columnas = c("Transporte", "Personas", "Porcentaje"),
#'                   titulo_tabla = "Tabla 2. Medio de transporte",
#'                   color_encabezado = "darkblue")
#'
#' # 6) Usar los números en otros cálculos
#' res <- tabla_cualitativa(transporte, mostrar_tabla = FALSE)
#' res$tabla
#' res$tabla$Categoria[which.max(res$tabla$fi)]   # la moda
#'
#' @export
tabla_cualitativa <- function(datos,
                              ordinal = FALSE,
                              niveles = NULL,
                              ordenar = "ninguno",
                              decrecer = TRUE,
                              mostrar_tabla = TRUE,
                              color_encabezado = "steelblue",
                              color_total = "#F5F5F5",
                              decimales = 2,
                              tabla_rayada = TRUE,
                              tabla_hover = TRUE,
                              ancho_completo = FALSE,
                              mostrar_porcentaje = TRUE,
                              mostrar_bordes = TRUE,
                              formato_tabla = "html",
                              nombres_columnas = NULL,
                              titulo_tabla = NULL,
                              pie_tabla = NULL) {

  if (ordinal && is.null(niveles) && !is.factor(datos)) {
    warning("Variable ordinal sin orden definido: se usa el orden alfabetico. ",
            "Indique el orden con 'niveles' o use un factor.", call. = FALSE)
  }
  if (ordinal && ordenar != "ninguno") {
    warning("En variables ordinales, ordenar por '", ordenar,
            "' altera el sentido de las frecuencias acumuladas.", call. = FALSE)
  }

  tabla_frec <- .frecuencias_categoricas(datos, niveles)
  tabla_frec <- .ordenar_tabla(tabla_frec, ordenar, decrecer)

  fi <- as.numeric(tabla_frec)
  n <- sum(fi)
  tabla <- data.frame(Categoria = names(tabla_frec),
                      fi = fi,
                      hi = round(fi / n * 100, decimales),
                      stringsAsFactors = FALSE)
  if (ordinal) {
    tabla$Fi <- cumsum(fi)
    tabla$Hi <- round(cumsum(fi) / n * 100, decimales)   # el ultimo siempre es 100
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, n = n, kable = NULL)
  if (!mostrar_tabla) return(invisible(resultado))

  # Data frame que se muestra, con fila Total
  fmt <- function(v) {
    s <- format(round(v, decimales), nsmall = decimales, trim = TRUE)
    if (mostrar_porcentaje) paste0(s, "%") else s
  }
  mostrar <- data.frame(Categoria = c(tabla$Categoria, "Total"),
                        fi = c(tabla$fi, n),
                        hi = c(fmt(tabla$hi), fmt(100)),
                        stringsAsFactors = FALSE)
  if (ordinal) {
    mostrar$Fi <- c(tabla$Fi, "")
    mostrar$Hi <- c(fmt(tabla$Hi), "")
  }
  if (is.null(nombres_columnas)) {
    nombres_columnas <- if (ordinal) c("Categor\u00eda", "fi", "hi%", "Fi", "Hi%")
                        else c("Categor\u00eda", "fi", "hi%")
  }

  resultado$kable <- .formatear_kable(
    mostrar,
    nombres_columnas = nombres_columnas,
    alineacion = c("l", rep("c", ncol(mostrar) - 1)),
    formato_tabla = formato_tabla,
    titulo_tabla = titulo_tabla,
    pie_tabla = pie_tabla,
    color_encabezado = color_encabezado,
    color_total = color_total,
    tabla_rayada = tabla_rayada,
    tabla_hover = tabla_hover,
    ancho_completo = ancho_completo,
    mostrar_bordes = mostrar_bordes
  )
  resultado
}
