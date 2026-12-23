# Clase "tabla_rodas": el resultado de las funciones de tablas del paquete.
#
# Es una lista que siempre contiene:
#   $tabla  -> data frame con los numeros (para seguir calculando)
#   $kable  -> la tabla formateada (o NULL si mostrar_tabla = FALSE)
# y puede tener otros elementos (puntos_corte, graficos, ...).
#
# Asi el resultado es el mismo en la consola y en R Markdown / Quarto:
#   res <- tabla_cuantitativa(x)
#   res$tabla         # data frame
#   res$puntos_corte  # cortes usados
#   res               # muestra la tabla formateada

.nueva_tabla_rodas <- function(...) {
  structure(list(...), class = "tabla_rodas")
}

#' Mostrar una tabla de RodasEstadistica
#'
#' Método de impresión para los resultados de [tabla_cuantitativa()],
#' [tabla_frecuencia()] y [tabla_cualitativa()]. Muestra la tabla formateada y,
#' si existen, los gráficos asociados.
#'
#' @param x Objeto de clase `tabla_rodas`.
#' @param ... Ignorado.
#' @return `x`, de forma invisible.
#' @examples
#' res <- tabla_cualitativa(c("Si", "No", "Si", "Si"), formato_tabla = "simple")
#' print(res)        # muestra la tabla
#' res$tabla         # el data frame con los numeros
#' @export
print.tabla_rodas <- function(x, ...) {
  kables <- .lista_kables(x$kable)
  if (length(kables) == 0) {
    print(x$tabla, row.names = FALSE)
  } else {
    for (k in kables) print(k)
  }
  if (!is.null(x$nota)) cat("\n", x$nota, "\n", sep = "")
  if (length(x$graficos) > 0) {
    for (g in x$graficos) print(g)
  }
  invisible(x)
}

#' @exportS3Method knitr::knit_print
knit_print.tabla_rodas <- function(x, ...) {
  if (length(x$graficos) > 0) {
    for (g in x$graficos) print(g)
  }
  kables <- .lista_kables(x$kable)
  if (length(kables) == 0) kables <- list(knitr::kable(x$tabla))
  salidas <- lapply(kables, knitr::knit_print, ...)
  textos <- vapply(salidas, function(s) paste(as.character(s), collapse = "\n"), character(1))
  if (!is.null(x$nota)) textos <- c(textos, paste0("\n", x$nota, "\n"))
  meta <- do.call(c, lapply(salidas, function(s) attr(s, "knit_meta")))
  knitr::asis_output(paste(textos, collapse = "\n\n"), meta = meta)
}

# $kable puede ser una tabla o una lista de tablas
.lista_kables <- function(k) {
  if (is.null(k)) return(list())
  if (inherits(k, "knitr_kable") || is.character(k)) return(list(k))
  Filter(Negate(is.null), k)
}

# Da formato a un data frame con kableExtra (estilo comun de todas las tablas).
.formatear_kable <- function(df,
                             nombres_columnas,
                             alineacion,
                             formato_tabla = "html",
                             titulo_tabla = NULL,
                             pie_tabla = NULL,
                             color_encabezado = "steelblue",
                             color_total = NULL,
                             tabla_rayada = TRUE,
                             tabla_hover = TRUE,
                             ancho_completo = FALSE,
                             mostrar_bordes = TRUE) {
  if (!formato_tabla %in% c("html", "latex", "markdown", "simple")) {
    stop("'formato_tabla' debe ser 'html', 'latex', 'markdown' o 'simple'", call. = FALSE)
  }
  if (length(nombres_columnas) != ncol(df)) {
    stop(sprintf("'nombres_columnas' debe tener %d nombres (tiene %d)",
                 ncol(df), length(nombres_columnas)), call. = FALSE)
  }
  formato_kable <- if (formato_tabla == "markdown") "pipe" else formato_tabla

  tabla <- kableExtra::kbl(df,
                           col.names = nombres_columnas,
                           align = alineacion,
                           format = formato_kable,
                           caption = titulo_tabla,
                           row.names = FALSE)

  # Los estilos solo existen para html y latex
  if (formato_tabla %in% c("html", "latex")) {
    opciones <- c(if (tabla_rayada) "striped", if (tabla_hover) "hover")
    tabla <- kableExtra::kable_styling(tabla,
                                       bootstrap_options = opciones,
                                       full_width = ancho_completo,
                                       position = "center")
    tabla <- kableExtra::row_spec(tabla, 0, background = color_encabezado,
                                  color = "white", bold = TRUE)
    if (!is.null(color_total)) {
      tabla <- kableExtra::row_spec(tabla, nrow(df), bold = TRUE, background = color_total)
    }
    if (mostrar_bordes && formato_tabla == "html" && ncol(df) > 1) {
      tabla <- kableExtra::column_spec(tabla, seq_len(ncol(df) - 1), border_right = TRUE)
    }
    if (!is.null(pie_tabla)) {
      tabla <- kableExtra::footnote(tabla, general = pie_tabla,
                                    general_title = "", footnote_as_chunk = TRUE)
    }
  }
  tabla
}
