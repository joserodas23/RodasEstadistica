#' Encuesta simulada de 150 personas
#'
#' Datos **inventados** (generados al azar) para practicar con las funciones del
#' paquete: hay variables para agrupar (sexo, ciudad), variables cuantitativas
#' (edad, estatura, peso, ingreso) y una variable ordinal (satisfacción).
#' La variable `ingreso` tiene 3 valores perdidos (`NA`) a propósito.
#'
#' @format Un data frame con 150 filas y 7 columnas:
#' \describe{
#'   \item{sexo}{Factor: `"Hombre"`, `"Mujer"`.}
#'   \item{ciudad}{Factor: `"Ciudad A"`, `"Ciudad B"`, `"Ciudad C"`.}
#'   \item{edad}{Edad en años (18 a 65).}
#'   \item{estatura}{Estatura en centímetros.}
#'   \item{peso}{Peso en kilogramos.}
#'   \item{ingreso}{Ingreso mensual (con 3 `NA`).}
#'   \item{satisfaccion}{Factor ordenado: `"Baja"` < `"Media"` < `"Alta"` < `"Muy alta"`.}
#' }
#' @source Simulado con `data-raw/encuesta.R`.
#'
#' @examples
#' head(encuesta)
#'
#' # Descriptivos de la estatura por sexo
#' descriptivos_grupo(encuesta, variables = "estatura", grupos = "sexo")
#'
#' # Comparar el ingreso entre ciudades con un diagrama de cajas
#' graficos_grupo(encuesta, variable = "ingreso", grupo = "ciudad")
"encuesta"
