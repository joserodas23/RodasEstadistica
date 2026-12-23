#' Teorema de Bayes con tabla y diagrama de árbol
#'
#' Calcula las probabilidades **posteriores** \eqn{P(A_i | B)} a partir de las
#' probabilidades **previas** \eqn{P(A_i)} y las **verosimilitudes**
#' \eqn{P(B | A_i)}:
#'
#' \deqn{P(A_i | B) = \frac{P(A_i) P(B | A_i)}{\sum_j P(A_j) P(B | A_j)}}
#'
#' El denominador es la probabilidad total de B. El resultado se muestra en una
#' tabla y en un diagrama de árbol, como se enseña en clase.
#'
#' @param previas Vector con las probabilidades previas \eqn{P(A_i)}; deben
#'   sumar 1. Si tiene nombres, se usan como nombres de las hipótesis.
#' @param verosimilitudes Vector con \eqn{P(B | A_i)}, en el mismo orden que
#'   `previas` (o con los mismos nombres).
#' @param evento Nombre del evento observado B (por ejemplo `"Positivo"`).
#' @param grafico `"arbol"` (por defecto), `"barras"` (previa frente a
#'   posterior), `"ambos"` o `"ninguno"`.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los números.
#'
#' @return Un objeto `tabla_rodas` con `$tabla` (previa, verosimilitud,
#'   conjunta y posterior de cada hipótesis), `$prob_evento` (P(B)),
#'   `$posteriores`, `$graficos`, `$kable` y `$nota`.
#'
#' @seealso [prueba_diagnostica()] para el caso de una prueba médica.
#'
#' @examples
#' # 1) Tres máquinas fabrican el 50%, 30% y 20% de las piezas, con un 2%, 3% y
#' #    5% de defectuosas. Si una pieza es defectuosa, ¿de qué máquina vino?
#' teorema_bayes(previas = c(M1 = 0.5, M2 = 0.3, M3 = 0.2),
#'               verosimilitudes = c(0.02, 0.03, 0.05),
#'               evento = "Defectuosa")
#'
#' # 2) Con el gráfico de previas frente a posteriores
#' teorema_bayes(c(M1 = 0.5, M2 = 0.3, M3 = 0.2), c(0.02, 0.03, 0.05),
#'               evento = "Defectuosa", grafico = "barras")
#'
#' # 3) Dos urnas elegidas al azar: la urna A tiene 3 bolas rojas de 10 y la B
#' #    tiene 7 de 10. Sale roja: ¿de qué urna?
#' teorema_bayes(c(`Urna A` = 0.5, `Urna B` = 0.5), c(0.3, 0.7), evento = "Roja")
#'
#' # 4) Leer las posteriores
#' res <- teorema_bayes(c(Lluvia = 0.2, Seco = 0.8), c(0.9, 0.3),
#'                      evento = "Nublado", mostrar_tabla = FALSE, grafico = "ninguno")
#' res$prob_evento    # P(Nublado)
#' res$posteriores    # P(Lluvia | Nublado), P(Seco | Nublado)
#'
#' @export
teorema_bayes <- function(previas,
                          verosimilitudes,
                          evento = "B",
                          grafico = "arbol",
                          decimales = 4,
                          formato_tabla = "html",
                          mostrar_tabla = TRUE) {

  if (!is.numeric(previas) || !is.numeric(verosimilitudes)) {
    stop("'previas' y 'verosimilitudes' deben ser numericos", call. = FALSE)
  }
  if (length(previas) != length(verosimilitudes)) {
    stop("'previas' y 'verosimilitudes' deben tener la misma longitud", call. = FALSE)
  }
  if (any(previas < 0 | previas > 1) || any(verosimilitudes < 0 | verosimilitudes > 1)) {
    stop("Todas las probabilidades deben estar entre 0 y 1", call. = FALSE)
  }
  if (abs(sum(previas) - 1) > 1e-6) {
    stop("Las probabilidades previas deben sumar 1 (suman ", format(sum(previas)), ")", call. = FALSE)
  }
  if (!grafico %in% c("arbol", "barras", "ambos", "ninguno")) {
    stop("'grafico' debe ser 'arbol', 'barras', 'ambos' o 'ninguno'", call. = FALSE)
  }
  if (is.null(names(previas))) names(previas) <- paste0("A", seq_along(previas))
  if (!is.null(names(verosimilitudes)) && all(names(previas) %in% names(verosimilitudes))) {
    verosimilitudes <- verosimilitudes[names(previas)]
  }
  hipotesis <- names(previas)

  conjunta <- previas * verosimilitudes
  prob_b <- sum(conjunta)
  if (prob_b == 0) stop("P(", evento, ") = 0: el evento no puede ocurrir", call. = FALSE)
  posterior <- conjunta / prob_b

  tabla <- data.frame(Hipotesis = hipotesis,
                      previa = unname(previas),
                      verosimilitud = unname(verosimilitudes),
                      conjunta = unname(conjunta),
                      posterior = unname(posterior),
                      stringsAsFactors = FALSE)

  mas_probable <- hipotesis[which.max(posterior)]
  nota <- sprintf(paste0("P(%s) = \u03a3 P(Ai)\u00b7P(%s|Ai) = %s. Al observar '%s', la hip\u00f3tesis m\u00e1s ",
                         "probable es '%s': pasa de %s (previa) a %s (posterior)."),
                  evento, evento, .num(prob_b, decimales), evento, mas_probable,
                  .num(previas[[mas_probable]], decimales), .num(posterior[[mas_probable]], decimales))

  graficos <- list()
  if (grafico %in% c("arbol", "ambos")) {
    graficos$arbol <- .arbol_bayes(hipotesis, previas, verosimilitudes, evento, decimales)
  }
  if (grafico %in% c("barras", "ambos")) {
    largo <- data.frame(Hipotesis = factor(rep(hipotesis, 2), levels = hipotesis),
                        momento = factor(rep(c("Previa", "Posterior"), each = length(hipotesis)),
                                         levels = c("Previa", "Posterior")),
                        prob = c(previas, posterior))
    graficos$barras <- ggplot2::ggplot(largo, ggplot2::aes(x = .data$Hipotesis, y = .data$prob,
                                                           fill = .data$momento)) +
      ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.7), width = 0.65) +
      ggplot2::geom_text(ggplot2::aes(label = .num(.data$prob, 3)),
                         position = ggplot2::position_dodge(width = 0.7), vjust = -0.4, size = 3.3) +
      ggplot2::scale_fill_manual(values = c(Previa = "#BAB0AC", Posterior = "#4E79A7"), name = NULL) +
      ggplot2::scale_y_continuous(limits = c(0, 1.08), expand = c(0, 0)) +
      ggplot2::labs(title = "Probabilidades previas y posteriores",
                    subtitle = paste0("Posterior = P(hip\u00f3tesis | ", evento, ")"),
                    x = NULL, y = "Probabilidad") +
      .tema_grafico() + ggplot2::theme(legend.position = "top")
  }

  kable <- NULL
  if (mostrar_tabla) {
    t_total <- rbind(tabla, data.frame(Hipotesis = "Total", previa = sum(previas),
                                       verosimilitud = NA, conjunta = prob_b, posterior = 1))
    kable <- .kable_simple(
      t_total, titulo = "Teorema de Bayes", formato_tabla = formato_tabla,
      decimales = decimales, fila_total = TRUE,
      nombres = c("Hip\u00f3tesis (Ai)", "Previa P(Ai)", paste0("P(", evento, "|Ai)"),
                  paste0("P(Ai \u2229 ", evento, ")"), paste0("Posterior P(Ai|", evento, ")")),
      pie = paste0("La suma de la columna P(Ai \u2229 ", evento, ") es la probabilidad total P(",
                   evento, ").")
    )
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, prob_evento = prob_b,
                                  posteriores = stats::setNames(posterior, hipotesis),
                                  kable = kable, graficos = graficos, nota = nota)
  if (mostrar_tabla) resultado else invisible(resultado)
}

#' Prueba diagnóstica: valores predictivos con el teorema de Bayes
#'
#' Caso clásico del teorema de Bayes: una enfermedad con cierta
#' **prevalencia** y una prueba con cierta **sensibilidad** (probabilidad de
#' dar positivo si hay enfermedad) y **especificidad** (probabilidad de dar
#' negativo si no la hay). Calcula:
#'
#' * **VPP** (valor predictivo positivo): P(enfermo | positivo).
#' * **VPN** (valor predictivo negativo): P(sano | negativo).
#'
#' Sirve para ver por qué, con una enfermedad rara, la mayoría de los positivos
#' pueden ser falsos aunque la prueba sea buena.
#'
#' @param prevalencia Proporción de enfermos en la población.
#' @param sensibilidad P(positivo | enfermo).
#' @param especificidad P(negativo | sano).
#' @param poblacion Tamaño de una población imaginaria para la tabla de
#'   frecuencias (por defecto 10 000 personas).
#' @param grafico Lógico. Dibuja el árbol de probabilidades.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#'
#' @return Un objeto `tabla_rodas` con `$vpp`, `$vpn`, `$tabla` (frecuencias
#'   esperadas en la población), `$graficos`, `$kable` y `$nota`.
#'
#' @seealso [teorema_bayes()]
#'
#' @examples
#' # 1) Enfermedad rara (1%) con una prueba buena (95% / 90%)
#' prueba_diagnostica(prevalencia = 0.01, sensibilidad = 0.95, especificidad = 0.90)
#'
#' # 2) La misma prueba en un grupo de riesgo (prevalencia 30%)
#' prueba_diagnostica(prevalencia = 0.30, sensibilidad = 0.95, especificidad = 0.90)
#'
#' # 3) Solo los valores predictivos
#' res <- prueba_diagnostica(0.05, 0.99, 0.98, grafico = FALSE)
#' res$vpp
#' res$vpn
#'
#' @export
prueba_diagnostica <- function(prevalencia,
                               sensibilidad,
                               especificidad,
                               poblacion = 10000,
                               grafico = TRUE,
                               decimales = 4,
                               formato_tabla = "html") {
  for (nombre in c("prevalencia", "sensibilidad", "especificidad")) {
    v <- get(nombre)
    if (!is.numeric(v) || length(v) != 1 || v < 0 || v > 1) {
      stop("'", nombre, "' debe ser un numero entre 0 y 1", call. = FALSE)
    }
  }
  previas <- c(Enfermo = prevalencia, Sano = 1 - prevalencia)
  positivo <- teorema_bayes(previas, c(sensibilidad, 1 - especificidad), evento = "Positivo",
                            grafico = if (grafico) "arbol" else "ninguno",
                            mostrar_tabla = FALSE, decimales = decimales)
  vpp <- unname(positivo$posteriores["Enfermo"])
  p_negativo <- prevalencia * (1 - sensibilidad) + (1 - prevalencia) * especificidad
  vpn <- (1 - prevalencia) * especificidad / p_negativo

  vp <- poblacion * prevalencia * sensibilidad
  fn <- poblacion * prevalencia * (1 - sensibilidad)
  fp <- poblacion * (1 - prevalencia) * (1 - especificidad)
  vn <- poblacion * (1 - prevalencia) * especificidad
  tabla <- data.frame(Resultado = c("Positivo", "Negativo", "Total"),
                      Enfermo = c(vp, fn, vp + fn),
                      Sano = c(fp, vn, fp + vn),
                      Total = c(vp + fp, fn + vn, poblacion),
                      stringsAsFactors = FALSE)
  indicadores <- data.frame(
    Indicador = c("Sensibilidad P(+|E)", "Especificidad P(-|S)", "Prevalencia P(E)",
                  "VPP P(E|+)", "VPN P(S|-)"),
    Valor = c(sensibilidad, especificidad, prevalencia, vpp, vpn),
    stringsAsFactors = FALSE
  )
  nota <- sprintf(paste0("De %s personas que dan positivo, solo %s est\u00e1n enfermas: VPP = %s. ",
                         "Si la prueba da negativo, la probabilidad de estar sano es VPN = %s."),
                  format(round(vp + fp), big.mark = " "), format(round(vp), big.mark = " "),
                  .num(vpp, decimales), .num(vpn, decimales))

  kable <- list(
    .kable_simple(tabla, titulo = sprintf("Frecuencias esperadas en %s personas",
                                          format(poblacion, big.mark = " ")),
                  formato_tabla = formato_tabla, decimales = 1, fila_total = TRUE),
    .kable_simple(indicadores, titulo = "Indicadores de la prueba",
                  formato_tabla = formato_tabla, decimales = decimales)
  )
  .nueva_tabla_rodas(tabla = tabla, indicadores = indicadores, vpp = vpp, vpn = vpn,
                     kable = kable, graficos = positivo$graficos, nota = nota)
}

# Diagrama de arbol para el teorema de Bayes
.arbol_bayes <- function(hipotesis, previas, verosimilitudes, evento, decimales = 4) {
  k <- length(hipotesis)
  hojas_y <- rev(seq_len(2 * k))
  nodos <- data.frame(h = hipotesis, x = 1, y = vapply(seq_len(k), function(i) {
    mean(hojas_y[c(2 * i - 1, 2 * i)])
  }, numeric(1)))
  raiz_y <- mean(nodos$y)

  ramas1 <- data.frame(x = 0, y = raiz_y, xend = 1, yend = nodos$y,
                       etiqueta = .num(previas, 3), tipo = "previa")
  hojas <- data.frame(
    h = rep(hipotesis, each = 2),
    resultado = rep(c(evento, paste("No", evento)), k),
    x = 2, y = hojas_y,
    prob = as.vector(rbind(verosimilitudes, 1 - verosimilitudes)),
    conjunta = as.vector(rbind(previas * verosimilitudes, previas * (1 - verosimilitudes))),
    stringsAsFactors = FALSE
  )
  hojas$y_nodo <- rep(nodos$y, each = 2)
  hojas$es_evento <- hojas$resultado == evento
  ramas2 <- data.frame(x = 1, y = hojas$y_nodo, xend = 2, yend = hojas$y,
                       etiqueta = .num(hojas$prob, 3), es_evento = hojas$es_evento)

  ggplot2::ggplot() +
    ggplot2::geom_segment(data = ramas1, ggplot2::aes(x = .data$x, y = .data$y,
                                                      xend = .data$xend, yend = .data$yend),
                          color = "grey40", linewidth = 0.8) +
    ggplot2::geom_segment(data = ramas2, ggplot2::aes(x = .data$x, y = .data$y,
                                                      xend = .data$xend, yend = .data$yend,
                                                      color = .data$es_evento),
                          linewidth = 0.8) +
    ggplot2::geom_label(data = ramas1, ggplot2::aes(x = (.data$x + .data$xend) / 2,
                                                    y = (.data$y + .data$yend) / 2,
                                                    label = .data$etiqueta),
                        size = 3.2, fill = "white") +
    ggplot2::geom_label(data = ramas2, ggplot2::aes(x = (.data$x + .data$xend) / 2,
                                                    y = (.data$y + .data$yend) / 2,
                                                    label = .data$etiqueta, color = .data$es_evento),
                        size = 3.2, fill = "white") +
    ggplot2::geom_point(ggplot2::aes(x = 0, y = raiz_y), size = 3) +
    ggplot2::geom_label(data = nodos, ggplot2::aes(x = .data$x, y = .data$y, label = .data$h),
                        fontface = "bold", size = 3.6) +
    ggplot2::geom_text(data = hojas, ggplot2::aes(x = 2.05, y = .data$y,
                                                  label = paste0(.data$resultado, ":  P = ",
                                                                 .num(.data$conjunta, decimales)),
                                                  color = .data$es_evento),
                       hjust = 0, size = 3.4) +
    ggplot2::scale_color_manual(values = c(`TRUE` = "#d62728", `FALSE` = "grey45"), guide = "none") +
    ggplot2::scale_x_continuous(limits = c(-0.05, 3)) +
    ggplot2::labs(title = "Diagrama de \u00e1rbol",
                  subtitle = paste0("Ramas rojas: el evento '", evento,
                                    "'. Al final de cada rama: probabilidad conjunta"),
                  caption = paste0("Posterior = (P conjunta de la rama roja) / P(", evento, ")")) +
    ggplot2::theme_void() + .tema_titulos() +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 10, 10, 10))
}
