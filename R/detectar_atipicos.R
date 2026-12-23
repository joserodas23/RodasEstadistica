#' Detectar valores atípicos
#'
#' Encuentra los datos que se alejan mucho del resto con cuatro métodos que se
#' pueden comparar entre sí, y los marca en un gráfico.
#'
#' | Método | Regla | Cuándo usarlo |
#' |---|---|---|
#' | `"iqr"` (Tukey) | Fuera de \eqn{Q_1 - c \cdot RIC} y \eqn{Q_3 + c \cdot RIC}, con \eqn{c = 1.5}; más allá de 3·RIC es **extremo** | El más usado; no supone normalidad. Es el del diagrama de cajas. |
#' | `"z"` | \eqn{|z| > 3}, con \eqn{z = (x - \bar{x}) / s} | Datos aproximadamente normales. Los propios atípicos inflan la media y la desviación, así que puede no detectarlos. |
#' | `"z_modificado"` | \eqn{|M| > 3.5}, con \eqn{M = 0.6745 (x - mediana) / MAD} (Iglewicz y Hoaglin) | Versión robusta del z: usa mediana y MAD. |
#' | `"grubbs"` | Prueba de Grubbs con valor p, repetida mientras el dato más extremo sea significativo | Prueba formal para datos normales. |
#'
#' @param x Vector numérico.
#' @param metodo `"iqr"`, `"z"`, `"z_modificado"` o `"grubbs"`.
#' @param grupo Vector opcional del mismo largo que `x`: los atípicos se buscan
#'   dentro de cada grupo.
#' @param coef Coeficiente del método IQR (1.5 por defecto).
#' @param umbral Límite para `"z"` (3 por defecto) o `"z_modificado"` (3.5).
#' @param alfa Nivel de significación de la prueba de Grubbs.
#' @param etiquetas Vector opcional con el nombre de cada dato para el gráfico
#'   (por defecto, el número de fila).
#' @param nombre_variable Nombre de la variable para el gráfico.
#' @param grafico Lógico. Si `TRUE` incluye el gráfico.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los resultados.
#'
#' @return Un objeto `tabla_rodas` con:
#' * `$atipicos`: los datos atípicos (fila, valor, grupo, criterio y tipo).
#' * `$limites`: por grupo, los límites usados y cuántos atípicos hay.
#' * `$es_atipico`: vector lógico del mismo largo que `x`; sirve para quitar
#'   los atípicos: `x[!res$es_atipico]`.
#' * `$graficos`, `$kable` y `$nota`.
#'
#' @examples
#' # 1) Método IQR (Tukey) en el ingreso
#' detectar_atipicos(encuesta$ingreso)
#'
#' # 2) Un ejemplo pequeño con un dato raro
#' tiempos <- c(12, 14, 13, 15, 14, 13, 12, 16, 14, 45)
#' detectar_atipicos(tiempos)
#'
#' # 3) Comparar métodos con los mismos datos
#' detectar_atipicos(tiempos, metodo = "z")             # puede no detectarlo
#' detectar_atipicos(tiempos, metodo = "z_modificado")  # robusto
#' detectar_atipicos(tiempos, metodo = "grubbs")        # prueba con valor p
#'
#' # 4) Atípicos dentro de cada grupo
#' detectar_atipicos(encuesta$peso, grupo = encuesta$sexo, nombre_variable = "Peso (kg)")
#'
#' # 5) Solo atípicos extremos (3 RIC)
#' detectar_atipicos(encuesta$ingreso, coef = 3)
#'
#' # 6) Quitar los atípicos de los datos
#' res <- detectar_atipicos(tiempos, mostrar_tabla = FALSE, grafico = FALSE)
#' res$atipicos
#' tiempos[!res$es_atipico]
#'
#' @export
detectar_atipicos <- function(x,
                              metodo = "iqr",
                              grupo = NULL,
                              coef = 1.5,
                              umbral = NULL,
                              alfa = 0.05,
                              etiquetas = NULL,
                              nombre_variable = NULL,
                              grafico = TRUE,
                              decimales = 2,
                              formato_tabla = "html",
                              mostrar_tabla = TRUE) {

  if (is.null(nombre_variable)) nombre_variable <- .nombre_argumento(substitute(x))
  if (!is.numeric(x)) stop("'x' debe ser numerico", call. = FALSE)
  metodos <- c("iqr", "z", "z_modificado", "grubbs")
  if (!metodo %in% metodos) {
    stop("'metodo' debe ser: '", paste(metodos, collapse = "', '"), "'", call. = FALSE)
  }
  .validar_grupo(grupo, length(x))
  if (!is.null(etiquetas) && length(etiquetas) != length(x)) {
    stop("'etiquetas' debe tener la misma longitud que 'x'", call. = FALSE)
  }
  if (is.null(umbral)) umbral <- switch(metodo, z = 3, z_modificado = 3.5, NA)
  if (is.null(etiquetas)) etiquetas <- seq_along(x)

  df <- data.frame(fila = seq_along(x), valor = x, etiqueta = as.character(etiquetas),
                   g = if (is.null(grupo)) "Todos" else as.character(grupo),
                   stringsAsFactors = FALSE)
  df <- df[!is.na(df$valor) & !is.na(df$g), , drop = FALSE]
  if (nrow(df) < 3) stop("Se necesitan al menos 3 datos", call. = FALSE)
  orden_grupos <- if (is.factor(grupo)) levels(droplevels(grupo[!is.na(x)])) else sort(unique(df$g))
  df$g <- factor(df$g, levels = orden_grupos)

  df$atipico <- FALSE
  df$criterio <- NA_real_
  df$tipo <- ""
  limites <- list()

  for (nivel in levels(df$g)) {
    i <- which(df$g == nivel)
    v <- df$valor[i]
    n <- length(v)
    li <- ls <- NA_real_
    if (metodo == "iqr") {
      q <- stats::quantile(v, c(0.25, 0.75), names = FALSE)
      ric <- q[2] - q[1]
      li <- q[1] - coef * ric
      ls <- q[2] + coef * ric
      fuera <- v < li | v > ls
      extremo <- v < q[1] - 3 * ric | v > q[2] + 3 * ric
      df$criterio[i] <- ifelse(v > q[2], (v - q[2]) / ric, ifelse(v < q[1], (q[1] - v) / ric, 0))
      df$tipo[i] <- ifelse(extremo & fuera, "Extremo", ifelse(fuera, "Leve", ""))
    } else if (metodo == "z") {
      z <- (v - mean(v)) / stats::sd(v)
      li <- mean(v) - umbral * stats::sd(v)
      ls <- mean(v) + umbral * stats::sd(v)
      fuera <- abs(z) > umbral
      df$criterio[i] <- z
    } else if (metodo == "z_modificado") {
      med <- stats::median(v)
      mad <- stats::median(abs(v - med))
      escala <- if (mad > 0) mad / 0.6745 else mean(abs(v - med)) * 1.253314
      if (escala == 0) {
        fuera <- rep(FALSE, n)
        M <- rep(0, n)
      } else {
        M <- (v - med) / escala
        fuera <- abs(M) > umbral
        li <- med - umbral * escala
        ls <- med + umbral * escala
      }
      df$criterio[i] <- M
    } else {
      fuera <- rep(FALSE, n)
      G <- rep(NA_real_, n)
      restantes <- seq_len(n)
      while (length(restantes) >= 3) {
        vr <- v[restantes]
        s <- stats::sd(vr)
        if (s == 0) break
        j <- which.max(abs(vr - mean(vr)))
        g_obs <- abs(vr[j] - mean(vr)) / s
        p <- .p_grubbs(g_obs, length(vr))
        if (p >= alfa) break
        fuera[restantes[j]] <- TRUE
        G[restantes[j]] <- p
        restantes <- restantes[-j]
      }
      df$criterio[i] <- G
    }
    df$atipico[i] <- fuera
    if (metodo != "iqr") df$tipo[i] <- ifelse(fuera, "At\u00edpico", "")
    limites[[nivel]] <- data.frame(Grupo = nivel, n = n, li = li, ls = ls,
                                   atipicos = sum(fuera), porcentaje = 100 * sum(fuera) / n,
                                   stringsAsFactors = FALSE)
  }
  limites <- do.call(rbind, limites)
  rownames(limites) <- NULL

  atipicos <- df[df$atipico, c("fila", "etiqueta", "g", "valor", "criterio", "tipo")]
  names(atipicos) <- c("Fila", "Etiqueta", "Grupo", "Valor", "Criterio", "Tipo")
  rownames(atipicos) <- NULL

  es_atipico <- rep(NA, length(x))
  es_atipico[df$fila] <- df$atipico

  nombre_metodo <- switch(metodo,
                          iqr = sprintf("IQR (Tukey, %s\u00b7RIC)", format(coef)),
                          z = sprintf("z (|z| > %s)", format(umbral)),
                          z_modificado = sprintf("z modificado (|M| > %s)", format(umbral)),
                          grubbs = sprintf("Grubbs (\u03b1 = %s)", format(alfa)))
  total <- nrow(atipicos)
  nota <- if (total == 0) {
    sprintf("No se encontraron valores at\u00edpicos con el m\u00e9todo %s.", nombre_metodo)
  } else {
    sprintf("Se encontraron %d valor(es) at\u00edpico(s) (%s%% de %d datos) con el m\u00e9todo %s: %s.",
            total, .num(100 * total / nrow(df), 1), nrow(df), nombre_metodo,
            paste(format(atipicos$Valor), collapse = ", "))
  }

  # Grafico
  graficos <- list()
  if (grafico) {
    hay_grupo <- !is.null(grupo)
    p <- ggplot2::ggplot(df, ggplot2::aes(x = .data$g, y = .data$valor)) + ggplot2::geom_blank()
    if (metodo == "iqr") {
      p <- p + ggplot2::geom_boxplot(fill = "#dbe9f6", width = 0.5, outlier.shape = NA, coef = coef)
    } else if (any(!is.na(limites$li))) {
      lim <- limites
      lim$x <- seq_len(nrow(lim))
      p <- p +
        ggplot2::geom_segment(data = lim, ggplot2::aes(x = .data$x - 0.3, xend = .data$x + 0.3,
                                                       y = .data$li, yend = .data$li),
                              inherit.aes = FALSE, linetype = "dashed", color = "grey30") +
        ggplot2::geom_segment(data = lim, ggplot2::aes(x = .data$x - 0.3, xend = .data$x + 0.3,
                                                       y = .data$ls, yend = .data$ls),
                              inherit.aes = FALSE, linetype = "dashed", color = "grey30")
    }
    p <- p +
      ggplot2::geom_point(data = df[!df$atipico, ], color = "grey45", alpha = 0.6,
                          position = ggplot2::position_jitter(width = 0.12, height = 0, seed = 1)) +
      ggplot2::geom_point(data = df[df$atipico, ], color = "#d62728", size = 3)
    if (total > 0) {
      # Una etiqueta por valor (los repetidos se juntan: "43, 136") y alternando
      # derecha/izquierda para que no se monten las etiquetas de valores cercanos
      at <- df[df$atipico, ]
      etiquetas_at <- stats::aggregate(etiqueta ~ g + valor, data = at,
                                       FUN = function(e) paste(e, collapse = ", "))
      etiquetas_at <- etiquetas_at[order(etiquetas_at$g, etiquetas_at$valor), ]
      lado <- stats::ave(seq_len(nrow(etiquetas_at)), etiquetas_at$g, FUN = seq_along) %% 2 == 1
      etiquetas_at$x <- as.numeric(etiquetas_at$g) + ifelse(lado, 0.1, -0.1)
      etiquetas_at$hjust <- ifelse(lado, 0, 1)
      p <- p + ggplot2::geom_text(data = etiquetas_at,
                                  ggplot2::aes(x = .data$x, y = .data$valor, label = .data$etiqueta,
                                               hjust = .data$hjust),
                                  size = 3.3, color = "#d62728")
    }
    p <- p +
      ggplot2::labs(title = paste("Valores at\u00edpicos de", nombre_variable),
                    subtitle = paste("M\u00e9todo:", nombre_metodo),
                    caption = if (metodo == "grubbs") "Puntos rojos = at\u00edpicos" else
                      "Puntos rojos = at\u00edpicos; l\u00edneas = l\u00edmites",
                    x = NULL, y = nombre_variable) +
      .tema_grafico()
    if (!hay_grupo) {
      p <- p + ggplot2::theme(axis.text.x = ggplot2::element_blank())
    }
    graficos$atipicos <- p
  }

  kable <- NULL
  if (mostrar_tabla) {
    nombre_criterio <- switch(metodo, iqr = "Distancia (en RIC)", z = "z",
                              z_modificado = "M", grubbs = "p (Grubbs)")
    tabla_lim <- limites
    if (is.null(grupo)) tabla_lim$Grupo <- NULL
    k_lim <- .kable_simple(tabla_lim, titulo = paste("L\u00edmites -", nombre_metodo),
                           formato_tabla = formato_tabla, decimales = decimales,
                           nombres = c(if (!is.null(grupo)) "Grupo", "n", "L\u00edmite inf.",
                                       "L\u00edmite sup.", "At\u00edpicos", "%"))
    k_at <- NULL
    if (total > 0) {
      tabla_at <- atipicos
      if (is.null(grupo)) tabla_at$Grupo <- NULL
      if (all(tabla_at$Etiqueta == as.character(tabla_at$Fila))) tabla_at$Etiqueta <- NULL
      nombres_at <- names(tabla_at)
      nombres_at[nombres_at == "Criterio"] <- nombre_criterio
      if (metodo == "grubbs") tabla_at$Criterio <- .formatear_p(tabla_at$Criterio)
      k_at <- .kable_simple(tabla_at, titulo = "Valores at\u00edpicos",
                            formato_tabla = formato_tabla, decimales = decimales,
                            nombres = nombres_at)
    }
    kable <- list(k_lim, k_at)
  }

  resultado <- .nueva_tabla_rodas(tabla = atipicos, atipicos = atipicos, limites = limites,
                                  es_atipico = es_atipico, kable = kable,
                                  graficos = graficos, nota = nota, metodo = metodo)
  if (mostrar_tabla) resultado else invisible(resultado)
}

# Valor p (bilateral) de la prueba de Grubbs para el dato mas extremo
.p_grubbs <- function(G, n) {
  t2 <- n * (n - 2) * G^2 / ((n - 1)^2 - n * G^2)
  if (!is.finite(t2) || t2 < 0) return(0)
  min(1, 2 * n * stats::pt(sqrt(t2), df = n - 2, lower.tail = FALSE))
}
