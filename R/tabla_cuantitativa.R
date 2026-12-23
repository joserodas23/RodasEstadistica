#' Tabla de frecuencias por intervalos para una variable cuantitativa
#'
#' Agrupa una variable numérica (continua o discreta con muchos valores) en
#' intervalos de clase y calcula, para cada intervalo:
#'
#' * **xi**: marca de clase (punto medio del intervalo)
#' * **fi**: frecuencia absoluta (cuántos datos caen en el intervalo)
#' * **Fi**: frecuencia absoluta acumulada
#' * **hi%**: frecuencia relativa en porcentaje
#' * **Hi%**: frecuencia relativa acumulada en porcentaje
#'
#' El primer intervalo es cerrado en ambos extremos `[a - b]` y los demás son
#' abiertos por la izquierda `(a - b]`, como en `cut(..., include.lowest = TRUE)`.
#'
#' @param datos Vector numérico. Los `NA` se eliminan.
#' @param k Número de intervalos. Si es `NULL` (por defecto) lo decide `metodo`.
#'   Si se indica un número, se usan exactamente `k` intervalos de igual amplitud.
#' @param digitos Decimales a mostrar en límites, marcas y porcentajes.
#' @param metodo Regla para calcular el número de intervalos cuando `k = NULL`:
#'   `"sturges"` (1 + 3.322·log10(n)), `"fd"` (Freedman-Diaconis), `"scott"`,
#'   o `"manual"` para usar los cortes de `breaks`.
#' @param breaks Vector de puntos de corte (solo con `metodo = "manual"`).
#'   Debe cubrir desde el dato mínimo hasta el máximo.
#' @param mostrar_tabla Lógico. Si `TRUE` se crea y muestra la tabla formateada.
#'   Si `FALSE` solo se devuelven los números, sin mostrar nada.
#' @param color_encabezado Color de fondo del encabezado.
#' @param color_total Color de fondo de la fila Total.
#' @param mostrar_total Lógico. Si `TRUE` añade una fila Total al final.
#' @param intervalo_cerrado Lógico. Si `TRUE` escribe los intervalos como `[a b]`.
#' @param labels Etiquetas propias para los intervalos (una por intervalo).
#' @param tabla_rayada,tabla_hover Lógicos. Filas rayadas / resaltado al pasar el
#'   ratón (solo html).
#' @param ancho_completo Lógico. Si `TRUE` la tabla ocupa todo el ancho.
#' @param mostrar_porcentaje Lógico. Si `TRUE` añade el símbolo `%` a hi y Hi.
#' @param mostrar_bordes Lógico. Bordes verticales entre columnas (solo html).
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`
#'   (`"simple"` es la más cómoda para ver en la consola).
#' @param nombres_columnas Vector con 6 nombres para las columnas.
#' @param titulo_tabla Título (caption) de la tabla.
#' @param pie_tabla Nota al pie de la tabla (html y latex).
#'
#' @return Un objeto `tabla_rodas` (una lista) con:
#'   * `$tabla`: data frame con `Intervalo, li, ls, xi, fi, Fi, hi, Hi`
#'     (li y ls son los límites inferior y superior).
#'   * `$puntos_corte`: los cortes usados.
#'   * `$k`, `$metodo`, `$digitos`, `$n`: parámetros usados.
#'   * `$kable`: la tabla formateada (o `NULL`).
#'
#'   Al imprimirlo se ve la tabla formateada; el mismo objeto sirve en la
#'   consola y en R Markdown / Quarto. Se puede pasar directamente a
#'   [graficos_cuantitativos()].
#'
#' @seealso [tabla_frecuencia()] para tabla + gráficos en un solo paso,
#'   [graficos_cuantitativos()].
#'
#' @examples
#' # Pesos (kg) de 40 estudiantes
#' set.seed(123)
#' pesos <- round(rnorm(40, mean = 65, sd = 8), 1)
#'
#' # 1) Tabla básica: el número de intervalos lo decide la regla de Sturges
#' tabla_cuantitativa(pesos, formato_tabla = "simple")
#'
#' # 2) Exactamente 5 intervalos y 1 decimal
#' tabla_cuantitativa(pesos, k = 5, digitos = 1, formato_tabla = "simple")
#'
#' # 3) Número de intervalos según Freedman-Diaconis
#' tabla_cuantitativa(pesos, metodo = "fd", formato_tabla = "simple")
#'
#' # 4) Cortes elegidos a mano (deben cubrir del mínimo al máximo)
#' tabla_cuantitativa(pesos, metodo = "manual",
#'                    breaks = c(40, 50, 60, 70, 80, 90),
#'                    formato_tabla = "simple")
#'
#' # 5) Guardar el resultado y usar los números
#' res <- tabla_cuantitativa(pesos, k = 6, mostrar_tabla = FALSE)
#' res$tabla           # data frame con xi, fi, Fi, hi, Hi
#' res$puntos_corte    # cortes usados
#' res$tabla$fi        # solo las frecuencias absolutas
#'
#' # 6) Tabla con estilo (en RStudio / R Markdown se ve como tabla HTML)
#' tabla_cuantitativa(pesos, k = 6,
#'                    titulo_tabla = "Tabla 1. Peso de los estudiantes (kg)",
#'                    pie_tabla = "Fuente: datos simulados",
#'                    color_encabezado = "darkgreen")
#'
#' # 7) Pasar la tabla directamente a los gráficos
#' graficos_cuantitativos(res, grafico = "histograma")
#'
#' @export
tabla_cuantitativa <- function(datos,
                               k = NULL,
                               digitos = 2,
                               metodo = "sturges",
                               breaks = NULL,
                               mostrar_tabla = TRUE,
                               color_encabezado = "steelblue",
                               color_total = "#F5F5F5",
                               mostrar_total = TRUE,
                               intervalo_cerrado = FALSE,
                               labels = NULL,
                               tabla_rayada = TRUE,
                               tabla_hover = TRUE,
                               ancho_completo = FALSE,
                               mostrar_porcentaje = TRUE,
                               mostrar_bordes = TRUE,
                               formato_tabla = "html",
                               nombres_columnas = NULL,
                               titulo_tabla = NULL,
                               pie_tabla = NULL) {

  if (!is.numeric(datos)) stop("'datos' debe ser un vector numerico", call. = FALSE)
  datos <- datos[!is.na(datos)]
  if (length(datos) == 0) stop("No hay datos (todos son NA o el vector esta vacio)", call. = FALSE)

  cortes <- .calcular_cortes(datos, k = k, metodo = metodo, breaks = breaks)
  tabla <- .tabla_intervalos(datos, cortes, digitos = digitos,
                             cerrado = intervalo_cerrado, labels = labels)

  resultado <- .nueva_tabla_rodas(
    tabla = tabla,
    puntos_corte = cortes,
    k = length(cortes) - 1,
    metodo = metodo,
    digitos = digitos,
    n = length(datos),
    kable = NULL
  )

  if (!mostrar_tabla) return(invisible(resultado))

  # Data frame que se muestra (sin li / ls, con fila Total opcional)
  mostrar <- tabla[, c("Intervalo", "xi", "fi", "Fi", "hi", "Hi")]
  fmt <- function(v) format(round(v, digitos), nsmall = digitos, trim = TRUE)
  mostrar$xi <- fmt(mostrar$xi)
  mostrar$hi <- fmt(mostrar$hi)
  mostrar$Hi <- fmt(mostrar$Hi)
  if (mostrar_total) {
    mostrar <- rbind(mostrar, data.frame(Intervalo = "Total", xi = "", fi = sum(tabla$fi),
                                         Fi = NA, hi = fmt(100), Hi = ""))
    mostrar$Fi <- ifelse(is.na(mostrar$Fi), "", mostrar$Fi)
  }
  if (mostrar_porcentaje) {
    mostrar$hi <- ifelse(mostrar$hi == "", "", paste0(mostrar$hi, "%"))
    mostrar$Hi <- ifelse(mostrar$Hi == "", "", paste0(mostrar$Hi, "%"))
  }
  if (is.null(nombres_columnas)) {
    nombres_columnas <- c("Intervalo", "Marca de clase (xi)", "fi", "Fi", "hi%", "Hi%")
  }

  resultado$kable <- .formatear_kable(
    mostrar,
    nombres_columnas = nombres_columnas,
    alineacion = c("l", rep("c", 5)),
    formato_tabla = formato_tabla,
    titulo_tabla = titulo_tabla,
    pie_tabla = pie_tabla,
    color_encabezado = color_encabezado,
    color_total = if (mostrar_total) color_total else NULL,
    tabla_rayada = tabla_rayada,
    tabla_hover = tabla_hover,
    ancho_completo = ancho_completo,
    mostrar_bordes = mostrar_bordes
  )
  resultado
}
