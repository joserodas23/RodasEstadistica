# Funciones internas compartidas por varias funciones del paquete.
# No se exportan: el usuario no las llama directamente.

# Ordena una tabla de frecuencias (objeto table).
#   "ninguno"    -> respeta el orden original (niveles del factor o alfabetico de table())
#   "alfabetico" -> ordena por el NOMBRE de la categoria
#   "frecuencia" -> ordena por la frecuencia (decreciente si decrecer = TRUE)
.ordenar_tabla <- function(tabla_frec, ordenar = "ninguno", decrecer = TRUE) {
  opciones <- c("ninguno", "alfabetico", "frecuencia")
  if (!ordenar %in% opciones) {
    stop("'ordenar' debe ser 'ninguno', 'alfabetico' o 'frecuencia'", call. = FALSE)
  }
  if (ordenar == "alfabetico") {
    tabla_frec <- tabla_frec[order(names(tabla_frec))]
  } else if (ordenar == "frecuencia") {
    tabla_frec <- tabla_frec[order(as.numeric(tabla_frec), decreasing = decrecer)]
  }
  tabla_frec
}

# Calcula la tabla de frecuencias de una variable categorica.
# Si 'niveles' se indica, fija el orden de las categorias (util para ordinales).
.frecuencias_categoricas <- function(datos, niveles = NULL) {
  datos <- datos[!is.na(datos)]
  if (length(datos) == 0) {
    stop("No hay datos (todos son NA o el vector esta vacio)", call. = FALSE)
  }
  if (!is.null(niveles)) {
    faltan <- setdiff(unique(as.character(datos)), niveles)
    if (length(faltan) > 0) {
      stop("Estas categorias no estan en 'niveles': ",
           paste(faltan, collapse = ", "), call. = FALSE)
    }
    datos <- factor(datos, levels = niveles)
  }
  table(datos)
}

# Devuelve un vector de n colores.
#   NULL          -> paleta suave por defecto
#   un nombre     -> paleta de RColorBrewer (si esta instalado) o tonos de scales
#   varios colores -> se reciclan; si tienen nombre se respetan por categoria
.colores_categorias <- function(colores, categorias) {
  n <- length(categorias)
  if (is.null(colores)) {
    base <- c("#ff9999", "#99cc99", "#9999ff", "#ffcc99", "#cc99ff",
              "#ff99cc", "#99ccff", "#ccff99", "#ffff99", "#99ffcc")
    return(stats::setNames(rep(base, length.out = n), categorias))
  }
  if (length(colores) == 1 && is.null(names(colores))) {
    if (requireNamespace("RColorBrewer", quietly = TRUE) &&
        colores %in% rownames(RColorBrewer::brewer.pal.info)) {
      maximo <- RColorBrewer::brewer.pal.info[colores, "maxcolors"]
      paleta <- RColorBrewer::brewer.pal(max(3, min(n, maximo)), colores)
      if (n > length(paleta)) paleta <- grDevices::colorRampPalette(paleta)(n)
      return(stats::setNames(paleta[seq_len(n)], categorias))
    }
    es_color <- tryCatch({ grDevices::col2rgb(colores); TRUE }, error = function(e) FALSE)
    if (es_color) return(stats::setNames(rep(colores, n), categorias))   # un solo color para todo
    warning("'", colores, "' no es un color ni una paleta de RColorBrewer; se usan colores automaticos",
            call. = FALSE)
    return(stats::setNames(scales::hue_pal()(n), categorias))
  }
  if (!is.null(names(colores))) return(colores)
  stats::setNames(rep(colores, length.out = n), categorias)
}

# Calcula los puntos de corte para una tabla por intervalos.
#   k = NULL  -> el numero de intervalos lo decide el metodo
#                (sturges: 1 + 3.322 log10(n); fd: Freedman-Diaconis; scott: Scott)
#   k = numero -> se usan exactamente k intervalos de igual amplitud
#   metodo = "manual" -> se usan los 'breaks' indicados
.calcular_cortes <- function(datos, k = NULL, metodo = "sturges", breaks = NULL) {
  if (!metodo %in% c("sturges", "fd", "scott", "manual")) {
    stop("'metodo' debe ser 'sturges', 'fd', 'scott' o 'manual'", call. = FALSE)
  }
  if (metodo == "manual") {
    if (is.null(breaks)) {
      stop("Con metodo = 'manual' debe indicar los puntos de corte en 'breaks'", call. = FALSE)
    }
    breaks <- sort(unique(breaks))
    if (min(datos) < breaks[1] || max(datos) > breaks[length(breaks)]) {
      stop(sprintf(paste0("Los 'breaks' (de %s a %s) no cubren todos los datos ",
                          "(de %s a %s). Amplie el primer o el ultimo corte."),
                   breaks[1], breaks[length(breaks)], min(datos), max(datos)),
           call. = FALSE)
    }
    return(breaks)
  }
  rango <- range(datos)
  if (rango[1] == rango[2]) {
    # Todos los datos son iguales: se crea un unico intervalo alrededor del valor
    return(c(rango[1] - 0.5, rango[2] + 0.5))
  }
  if (is.null(k)) {
    k <- switch(metodo,
                sturges = grDevices::nclass.Sturges(datos),
                fd      = grDevices::nclass.FD(datos),
                scott   = grDevices::nclass.scott(datos))
    k <- max(1, ceiling(k))
  }
  if (!is.numeric(k) || length(k) != 1 || k < 1) {
    stop("'k' debe ser un numero entero mayor o igual a 1", call. = FALSE)
  }
  seq(from = rango[1], to = rango[2], length.out = round(k) + 1)
}

# Crea las etiquetas de los intervalos.
# El primer intervalo es cerrado por la izquierda: [a - b], los demas (a - b]
.etiquetas_intervalos <- function(cortes, digitos = 2, cerrado = FALSE) {
  li <- format(round(utils::head(cortes, -1), digitos), nsmall = digitos, trim = TRUE)
  ls <- format(round(utils::tail(cortes, -1), digitos), nsmall = digitos, trim = TRUE)
  if (cerrado) return(paste0("[", li, " ", ls, "]"))
  apertura <- c("[", rep("(", length(li) - 1))
  paste0(apertura, li, " - ", ls, "]")
}

# Construye la tabla de frecuencias por intervalos (data frame).
.tabla_intervalos <- function(datos, cortes, digitos = 2, cerrado = FALSE, labels = NULL) {
  n_int <- length(cortes) - 1
  if (!is.null(labels) && length(labels) != n_int) {
    stop(sprintf("Hay %d intervalos pero se dieron %d etiquetas en 'labels'",
                 n_int, length(labels)), call. = FALSE)
  }
  etiquetas <- if (is.null(labels)) .etiquetas_intervalos(cortes, digitos, cerrado) else labels
  intervalos <- cut(datos, breaks = cortes, labels = etiquetas,
                    include.lowest = TRUE, right = TRUE)
  fi <- as.numeric(table(intervalos))
  n <- sum(fi)
  data.frame(
    Intervalo = etiquetas,
    li = cortes[-length(cortes)],
    ls = cortes[-1],
    xi = round((cortes[-length(cortes)] + cortes[-1]) / 2, digitos),
    fi = fi,
    Fi = cumsum(fi),
    hi = round(fi / n * 100, digitos),
    Hi = round(cumsum(fi) / n * 100, digitos),
    stringsAsFactors = FALSE
  )
}

# TRUE si el codigo se esta ejecutando dentro de un documento R Markdown / Quarto
.en_documento <- function() {
  isTRUE(getOption("knitr.in.progress"))
}

# Tema comun para los graficos del paquete
.tema_titulos <- function() {
  ggplot2::theme(
    plot.title = ggplot2::element_text(hjust = 0.5, face = "bold"),
    plot.subtitle = ggplot2::element_text(hjust = 0.5),
    plot.caption = ggplot2::element_text(hjust = 0, face = "italic")
  )
}

# Tema de ggplot elegido por el usuario + titulos centrados
.tema_grafico <- function(tema = "minimal") {
  temas <- list(minimal = ggplot2::theme_minimal(), classic = ggplot2::theme_classic(),
                bw = ggplot2::theme_bw(), light = ggplot2::theme_light())
  if (!tema %in% names(temas)) {
    stop("'tema' debe ser: '", paste(names(temas), collapse = "', '"), "'", call. = FALSE)
  }
  temas[[tema]] + .tema_titulos()
}

# Valor p como texto: "< 0.001" o con 3 decimales
.formatear_p <- function(p) {
  ifelse(is.na(p), "", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
}

# Valor p para frases: "p < 0.001" o "p = 0.023"
.texto_p <- function(p) {
  if (p < 0.001) "p < 0.001" else paste("p =", formatC(p, format = "f", digits = 3))
}

# Numero con decimales fijos para textos
.num <- function(x, decimales = 2) formatC(x, format = "f", digits = decimales)

# Tabla con estilo para un data frame cualquiera (numeros con decimales parejos)
.kable_simple <- function(df, titulo = NULL, formato_tabla = "html", decimales = 2,
                          pie = NULL, fila_total = FALSE, nombres = names(df)) {
  numericas <- vapply(df, is.numeric, logical(1))
  df[numericas] <- lapply(df[numericas], .formatear_numeros, decimales = decimales)
  .formatear_kable(df, nombres_columnas = nombres,
                   alineacion = ifelse(numericas, "c", "l"),
                   formato_tabla = formato_tabla, titulo_tabla = titulo,
                   pie_tabla = pie,
                   color_total = if (fila_total) "#eeeeee" else NULL)
}

# Nombre "limpio" de un argumento: encuesta$sexo -> "sexo"
.nombre_argumento <- function(expr) {
  texto <- paste(deparse(expr), collapse = "")
  sub("^.*\\$", "", texto)
}

# Comprueba que un vector de grupos tenga el mismo largo que los datos
.validar_grupo <- function(grupo, n) {
  if (!is.null(grupo) && length(grupo) != n) {
    stop("'grupo' debe tener la misma longitud que los datos (", n, ")", call. = FALSE)
  }
}

# Interpretacion verbal de un valor segun cortes: .interpretar(0.35, c(0.1, 0.3, 0.5), c("a","b","c","d"))
.interpretar <- function(valor, cortes, etiquetas) {
  etiquetas[findInterval(abs(valor), cortes) + 1]
}

# Numero corto para textos: 160 -> "160", 2.17881 -> "2.179"
.num_corto <- function(x, decimales = 3) as.character(round(x, decimales))
