#' Estadísticos descriptivos por grupos (varias poblaciones)
#'
#' Calcula los estadísticos descriptivos de una o varias variables numéricas a
#' partir de los **datos originales**, separando por uno o más grupos (por
#' ejemplo, por sexo, por ciudad, o por sexo dentro de cada ciudad). Devuelve
#' los números en un data frame y una tabla con estilo lista para un informe.
#'
#' Los valores perdidos (`NA`) de cada variable se excluyen del cálculo (se
#' pueden contar con el estadístico `"na"`). Las filas con el grupo vacío
#' (`NA`) se descartan con un aviso.
#'
#' **Estadísticos disponibles** (argumento `estadisticos`):
#'
#' | Código | Significado |
#' |---|---|
#' | `n` | Número de datos válidos |
#' | `na` | Número de datos perdidos |
#' | `media` | Media aritmética |
#' | `de` | Desviación estándar (muestral) |
#' | `var` | Varianza (muestral) |
#' | `ee` | Error estándar de la media |
#' | `cv` | Coeficiente de variación (%) |
#' | `min`, `max` | Mínimo y máximo |
#' | `q1`, `mediana`, `q3` | Cuartiles |
#' | `rango` | Máximo - mínimo |
#' | `ric` | Rango intercuartílico (Q3 - Q1) |
#' | `asimetria` | Coeficiente de asimetría (como en SPSS/Excel) |
#' | `curtosis` | Curtosis (exceso, como en SPSS/Excel) |
#' | `ic_inf`, `ic_sup` | Intervalo de confianza de la media (ver `nivel_confianza`) |
#'
#' @param datos Data frame con los datos originales (una fila por persona/caso).
#' @param variables Nombre(s) de las columnas numéricas a describir. Por defecto,
#'   todas las columnas numéricas que no son grupos.
#' @param grupos Nombre(s) de las columnas que separan las poblaciones, por
#'   ejemplo `"sexo"` o `c("ciudad", "sexo")`. `NULL` (por defecto) = sin grupos.
#'   Si la columna es un factor se respeta el orden de sus niveles.
#' @param estadisticos Códigos de los estadísticos a calcular (ver la tabla).
#' @param total Lógico. Si `TRUE`, añade una fila "Total" con todos los datos.
#' @param nombres_variables Vector con nombre para mostrar las variables con otro
#'   nombre: `c(estatura = "Estatura (cm)")`.
#' @param nivel_confianza Nivel para `ic_inf` / `ic_sup` (por defecto 0.95).
#' @param decimales Decimales que se muestran en la tabla.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param titulo_tabla Título de la tabla.
#' @param colores_grupos Colores de fondo de los bloques de la tabla.
#' @param color_encabezado Color de fondo de la fila de títulos.
#' @param color_total Color de fondo de las filas "Total".
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los números.
#'
#' @return Un objeto `tabla_rodas` (se muestra como tabla al imprimirlo) con:
#' * `$tabla`: data frame con una fila por variable y grupo, y una columna por
#'   estadístico (sin redondear, para seguir calculando).
#' * `$kable`: la tabla formateada.
#' * `$variables`, `$grupos`: lo que se usó.
#'
#' @seealso [graficos_grupo()] para comparar los grupos con gráficos;
#'   [tabla_descriptivo()] para dar formato a un resumen ya calculado.
#'
#' @examples
#' # 'encuesta' son datos simulados que vienen con el paquete
#' head(encuesta)
#'
#' # 1) Una variable, sin grupos: descriptivos de toda la muestra
#' descriptivos_grupo(encuesta, variables = "estatura")
#'
#' # 2) Separado por sexo (dos poblaciones)
#' descriptivos_grupo(encuesta, variables = "estatura", grupos = "sexo")
#'
#' # 3) Varias variables por ciudad, con una fila Total para comparar
#' descriptivos_grupo(encuesta, variables = c("edad", "peso", "ingreso"),
#'                    grupos = "ciudad", total = TRUE)
#'
#' # 4) Dos variables de grupo: sexo dentro de cada ciudad
#' descriptivos_grupo(encuesta, variables = "peso", grupos = c("ciudad", "sexo"))
#'
#' # 5) Elegir los estadísticos (aquí con intervalo de confianza al 95%)
#' descriptivos_grupo(encuesta, variables = "ingreso", grupos = "sexo",
#'                    estadisticos = c("n", "na", "media", "de", "ic_inf", "ic_sup"))
#'
#' # 6) Forma de la distribución: asimetría y curtosis
#' descriptivos_grupo(encuesta, variables = "ingreso", grupos = "ciudad",
#'                    estadisticos = c("n", "media", "mediana", "asimetria", "curtosis"))
#'
#' # 7) Nombres más claros para las variables
#' descriptivos_grupo(encuesta, variables = c("estatura", "peso"), grupos = "sexo",
#'                    nombres_variables = c(estatura = "Estatura (cm)", peso = "Peso (kg)"))
#'
#' # 8) Guardar los números para seguir trabajando
#' res <- descriptivos_grupo(encuesta, variables = "peso", grupos = "sexo",
#'                           mostrar_tabla = FALSE)
#' res$tabla                       # data frame sin redondear
#' res$tabla$media[2] - res$tabla$media[1]   # diferencia de medias Mujer - Hombre
#'
#' @export
descriptivos_grupo <- function(datos,
                               variables = NULL,
                               grupos = NULL,
                               estadisticos = c("n", "media", "de", "cv", "min",
                                                "q1", "mediana", "q3", "max"),
                               total = FALSE,
                               nombres_variables = NULL,
                               nivel_confianza = 0.95,
                               decimales = 2,
                               formato_tabla = "html",
                               titulo_tabla = "Estad\u00edsticos descriptivos",
                               colores_grupos = c("#e6f7ff", "#fff2e6", "#ffe6e6",
                                                  "#e6ffe6", "#f7e6ff"),
                               color_encabezado = "steelblue",
                               color_total = "#eeeeee",
                               mostrar_tabla = TRUE) {

  # ---- Validaciones -------------------------------------------------------
  if (!is.data.frame(datos)) stop("'datos' debe ser un data frame", call. = FALSE)
  datos <- as.data.frame(datos)

  if (!is.null(grupos)) {
    faltan <- setdiff(grupos, names(datos))
    if (length(faltan) > 0) {
      stop("Estas columnas de 'grupos' no existen: ", paste(faltan, collapse = ", "),
           call. = FALSE)
    }
  }

  if (is.null(variables)) {
    numericas <- names(datos)[vapply(datos, is.numeric, logical(1))]
    variables <- setdiff(numericas, grupos)
    if (length(variables) == 0) stop("'datos' no tiene columnas numericas", call. = FALSE)
  } else {
    faltan <- setdiff(variables, names(datos))
    if (length(faltan) > 0) {
      stop("Estas columnas de 'variables' no existen: ", paste(faltan, collapse = ", "),
           call. = FALSE)
    }
    no_num <- variables[!vapply(datos[variables], is.numeric, logical(1))]
    if (length(no_num) > 0) {
      stop("Estas variables no son numericas: ", paste(no_num, collapse = ", "),
           ". Para variables categoricas use tabla_cualitativa().", call. = FALSE)
    }
  }

  disponibles <- names(.etiquetas_estadisticos)
  desconocidos <- setdiff(estadisticos, disponibles)
  if (length(desconocidos) > 0) {
    stop("Estadisticos desconocidos: ", paste(desconocidos, collapse = ", "),
         ". Use: ", paste(disponibles, collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(nivel_confianza) || nivel_confianza <= 0 || nivel_confianza >= 1) {
    stop("'nivel_confianza' debe estar entre 0 y 1 (por ejemplo 0.95)", call. = FALSE)
  }

  # ---- Grupos -------------------------------------------------------------
  if (!is.null(grupos)) {
    sin_grupo <- !stats::complete.cases(datos[grupos])
    if (any(sin_grupo)) {
      warning(sum(sin_grupo), " fila(s) con el grupo vacio (NA) no se incluyen",
              call. = FALSE)
      datos <- datos[!sin_grupo, , drop = FALSE]
    }
    # Cada columna de grupo como factor (respeta los niveles si ya era factor)
    for (g in grupos) {
      if (!is.factor(datos[[g]])) datos[[g]] <- factor(datos[[g]])
      datos[[g]] <- droplevels(datos[[g]])
    }
    combinaciones <- unique(datos[grupos])
    combinaciones <- combinaciones[do.call(order, unname(as.list(combinaciones))), , drop = FALSE]
    rownames(combinaciones) <- NULL
  }

  # ---- Calculo ------------------------------------------------------------
  filas <- list()
  for (v in variables) {
    etiqueta_v <- if (!is.null(nombres_variables) && v %in% names(nombres_variables)) {
      nombres_variables[[v]]
    } else {
      v
    }
    if (!is.null(grupos)) {
      for (i in seq_len(nrow(combinaciones))) {
        dentro <- rep(TRUE, nrow(datos))
        for (g in grupos) dentro <- dentro & datos[[g]] == combinaciones[[g]][i]
        valores_grupo <- lapply(combinaciones[i, , drop = FALSE], as.character)
        filas[[length(filas) + 1]] <- .fila_descriptivos(
          etiqueta_v, valores_grupo,
          .calcular_estadisticos(datos[[v]][dentro], estadisticos, nivel_confianza)
        )
      }
    }
    if (is.null(grupos) || total) {
      valores_total <- if (is.null(grupos)) list() else
        stats::setNames(as.list(rep("Total", length(grupos))), grupos)
      filas[[length(filas) + 1]] <- .fila_descriptivos(
        etiqueta_v, valores_total,
        .calcular_estadisticos(datos[[v]], estadisticos, nivel_confianza)
      )
    }
  }
  tabla <- do.call(rbind, filas)
  rownames(tabla) <- NULL

  # ---- Tabla formateada ---------------------------------------------------
  kable <- NULL
  if (mostrar_tabla) {
    mostrar <- tabla
    etiquetas <- .etiquetas_estadisticos[estadisticos]
    if (any(c("ic_inf", "ic_sup") %in% estadisticos)) {
      pct <- paste0(format(nivel_confianza * 100), "%")
      etiquetas <- sub("IC95%", paste0("IC", pct), etiquetas, fixed = TRUE)
    }
    una_variable <- length(variables) == 1
    if (una_variable) mostrar$Variable <- NULL

    if (formato_tabla %in% c("html", "latex")) {
      kable <- tabla_descriptivo(
        mostrar,
        columnas_renombrar = c(stats::setNames(estadisticos, etiquetas),
                               if (!is.null(grupos)) stats::setNames(grupos, .mayuscula_inicial(grupos))),
        variable_grupo = if (!una_variable && nrow(mostrar) > length(variables)) "Variable" else NULL,
        nombre_sin_grupo = if (una_variable) unique(tabla$Variable) else "Estad\u00edsticos",
        colores_grupos = colores_grupos,
        caption = titulo_tabla,
        formato = formato_tabla,
        decimales = decimales,
        color_encabezado = color_encabezado,
        color_total = color_total
      )
    } else {
      numericas <- vapply(mostrar, is.numeric, logical(1))
      mostrar[numericas] <- lapply(mostrar[numericas], .formatear_numeros, decimales = decimales)
      nombres <- names(mostrar)
      nombres[match(estadisticos, nombres)] <- etiquetas
      nombres[match(grupos, nombres)] <- .mayuscula_inicial(grupos)
      kable <- .formatear_kable(mostrar, nombres_columnas = nombres,
                                alineacion = ifelse(numericas, "c", "l"),
                                formato_tabla = formato_tabla,
                                titulo_tabla = titulo_tabla)
    }
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, kable = kable,
                                  variables = variables, grupos = grupos)
  if (mostrar_tabla) resultado else invisible(resultado)
}

# Une en una fila de data frame: nombre de la variable, valores de los grupos y estadisticos
.fila_descriptivos <- function(variable, valores_grupo, valores_estadisticos) {
  as.data.frame(c(list(Variable = variable), valores_grupo, valores_estadisticos),
                stringsAsFactors = FALSE, check.names = FALSE)
}

# Nombres que se muestran en la tabla para cada estadistico
.etiquetas_estadisticos <- c(
  n = "n", na = "NA", media = "Media", de = "Desv. est.", var = "Varianza",
  ee = "Error est.", cv = "CV (%)", min = "M\u00edn.", q1 = "Q1",
  mediana = "Mediana", q3 = "Q3", max = "M\u00e1x.", rango = "Rango",
  ric = "RIC", asimetria = "Asimetr\u00eda", curtosis = "Curtosis",
  ic_inf = "IC95% inf.", ic_sup = "IC95% sup."
)

# Calcula los estadisticos pedidos para un vector (devuelve una lista con nombre)
.calcular_estadisticos <- function(x_completo, estadisticos, nivel_confianza = 0.95) {
  x <- x_completo[!is.na(x_completo)]
  n <- length(x)
  media <- if (n > 0) mean(x) else NA_real_
  de <- if (n > 1) stats::sd(x) else NA_real_
  cuartil <- function(p) if (n > 0) unname(stats::quantile(x, p)) else NA_real_
  t_crit <- if (n > 1) stats::qt(1 - (1 - nivel_confianza) / 2, df = n - 1) else NA_real_

  momentos <- function() {
    d <- x - media
    m2 <- mean(d^2)
    list(m2 = m2, m3 = mean(d^3), m4 = mean(d^4))
  }

  valores <- lapply(stats::setNames(estadisticos, estadisticos), function(e) {
    switch(e,
      n = n,
      na = sum(is.na(x_completo)),
      media = media,
      de = de,
      var = de^2,
      ee = de / sqrt(n),
      cv = if (isTRUE(media != 0)) de / abs(media) * 100 else NA_real_,
      min = if (n > 0) min(x) else NA_real_,
      max = if (n > 0) max(x) else NA_real_,
      q1 = cuartil(0.25),
      mediana = cuartil(0.5),
      q3 = cuartil(0.75),
      rango = if (n > 0) diff(range(x)) else NA_real_,
      ric = cuartil(0.75) - cuartil(0.25),
      asimetria = {
        if (n < 3) NA_real_ else {
          m <- momentos()
          if (m$m2 == 0) NA_real_ else
            m$m3 / m$m2^1.5 * sqrt(n * (n - 1)) / (n - 2)
        }
      },
      curtosis = {
        if (n < 4) NA_real_ else {
          m <- momentos()
          if (m$m2 == 0) NA_real_ else {
            g2 <- m$m4 / m$m2^2 - 3
            ((n + 1) * g2 + 6) * (n - 1) / ((n - 2) * (n - 3))
          }
        }
      },
      ic_inf = media - t_crit * de / sqrt(n),
      ic_sup = media + t_crit * de / sqrt(n)
    )
  })
  valores
}

# "ciudad" -> "Ciudad" (solo para mostrar en la tabla)
.mayuscula_inicial <- function(x) {
  if (length(x) == 0) return(character(0))
  paste0(toupper(substring(x, 1, 1)), substring(x, 2))
}
