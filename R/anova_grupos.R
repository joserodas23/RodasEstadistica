#' ANOVA de un factor completo: supuestos, tabla, Tukey y gráficos
#'
#' Compara las medias de una variable numérica entre tres o más grupos (también
#' funciona con dos) y hace todo el proceso que se enseña en clase:
#'
#' 1. **Descriptivos** por grupo (n, media, desviación).
#' 2. **Supuestos**: normalidad de los residuos (Shapiro-Wilk) e igualdad de
#'    varianzas (Levene, versión de Brown-Forsythe con la mediana, y Bartlett).
#' 3. **Tabla ANOVA**: SC, gl, CM, F, valor p y tamaño del efecto
#'    \eqn{\eta^2 = SC_{entre} / SC_{total}}.
#' 4. **Alternativas** si fallan los supuestos: ANOVA de Welch (varianzas
#'    distintas) y Kruskal-Wallis (no paramétrica).
#' 5. **Comparaciones múltiples de Tukey** con letras: grupos que comparten
#'    letra no difieren significativamente.
#' 6. **Gráficos**: cajas con letras, curva F con la región de rechazo,
#'    intervalos de Tukey y Q-Q de los residuos.
#'
#' Interpretación de \eqn{\eta^2} (Cohen): < 0.01 trivial, 0.01 pequeño, 0.06
#' mediano, 0.14 grande.
#'
#' @param datos Data frame con los datos originales.
#' @param variable Nombre de la columna numérica (variable respuesta).
#' @param grupo Nombre de la columna con los grupos (factor).
#' @param alfa Nivel de significación (0.05 por defecto).
#' @param graficos Gráficos a incluir: cualquier combinación de `"cajas"`,
#'   `"f"`, `"tukey"` y `"qq"`; o `"todos"` / `"ninguno"`.
#' @param decimales Decimales que se muestran.
#' @param formato_tabla `"html"`, `"latex"`, `"markdown"` o `"simple"`.
#' @param mostrar_tabla Lógico. Si `FALSE` solo se calculan los resultados.
#'
#' @return Un objeto `tabla_rodas` con:
#' * `$tabla`: la tabla ANOVA.
#' * `$descriptivos`, `$supuestos`, `$alternativas`, `$tukey`, `$letras`.
#' * `$eta2`, `$F`, `$p`, `$modelo` (el objeto `aov`).
#' * `$graficos`, `$kable` y `$nota` (conclusión y recomendación).
#'
#' @seealso [graficos_grupo()], [descriptivos_grupo()], [graficar_distribucion()]
#'
#' @examples
#' # 1) ¿El peso medio es distinto entre ciudades?
#' anova_grupos(encuesta, variable = "peso", grupo = "ciudad")
#'
#' # 2) Ingreso por ciudad (la normalidad no se cumple: mire la recomendación)
#' anova_grupos(encuesta, "ingreso", "ciudad")
#'
#' # 3) Rendimiento de tres fertilizantes, solo cajas y Tukey
#' cultivo <- data.frame(
#'   fertilizante = rep(c("A", "B", "C"), each = 6),
#'   rendimiento = c(20, 22, 19, 21, 23, 20,
#'                   25, 27, 26, 24, 28, 26,
#'                   21, 23, 22, 20, 24, 22)
#' )
#' anova_grupos(cultivo, "rendimiento", "fertilizante", graficos = c("cajas", "tukey"))
#'
#' # 4) Con alfa = 0.01
#' anova_grupos(cultivo, "rendimiento", "fertilizante", alfa = 0.01, graficos = "f")
#'
#' # 5) Usar los resultados
#' res <- anova_grupos(cultivo, "rendimiento", "fertilizante",
#'                     graficos = "ninguno", mostrar_tabla = FALSE)
#' res$p          # valor p del ANOVA
#' res$eta2       # tamaño del efecto
#' res$letras     # letras de Tukey por grupo
#'
#' @export
anova_grupos <- function(datos,
                         variable,
                         grupo,
                         alfa = 0.05,
                         graficos = "todos",
                         decimales = 3,
                         formato_tabla = "html",
                         mostrar_tabla = TRUE) {

  # ---- Datos y validaciones --------------------------------------------------
  if (!is.data.frame(datos)) stop("'datos' debe ser un data frame", call. = FALSE)
  for (col in c(variable, grupo)) {
    if (!col %in% names(datos)) stop("La columna '", col, "' no existe en 'datos'", call. = FALSE)
  }
  if (!is.numeric(datos[[variable]])) stop("'", variable, "' debe ser numerica", call. = FALSE)
  opciones <- c("cajas", "f", "tukey", "qq")
  if (identical(graficos, "todos")) graficos <- opciones
  if (identical(graficos, "ninguno")) graficos <- character(0)
  if (!all(graficos %in% opciones)) {
    stop("'graficos' debe ser 'todos', 'ninguno' o una combinacion de: ",
         paste(opciones, collapse = ", "), call. = FALSE)
  }

  df <- data.frame(y = datos[[variable]], g = datos[[grupo]])
  df <- df[stats::complete.cases(df), , drop = FALSE]
  df$g <- if (is.factor(df$g)) droplevels(df$g) else factor(df$g)
  k <- nlevels(df$g)
  N <- nrow(df)
  if (k < 2) stop("Se necesitan al menos 2 grupos", call. = FALSE)
  n_por_grupo <- table(df$g)
  if (any(n_por_grupo < 2)) stop("Cada grupo necesita al menos 2 datos", call. = FALSE)

  # ---- Descriptivos -------------------------------------------------------------
  descriptivos <- do.call(rbind, lapply(levels(df$g), function(nivel) {
    v <- df$y[df$g == nivel]
    data.frame(Grupo = nivel, n = length(v), media = mean(v), de = stats::sd(v),
               min = min(v), max = max(v), stringsAsFactors = FALSE)
  }))

  # ---- ANOVA --------------------------------------------------------------------
  modelo <- stats::aov(y ~ g, data = df)
  media_total <- mean(df$y)
  medias_g <- tapply(df$y, df$g, mean)
  sc_entre <- sum(n_por_grupo * (medias_g - media_total)^2)
  sc_dentro <- sum((df$y - medias_g[as.character(df$g)])^2)
  sc_total <- sc_entre + sc_dentro
  gl1 <- k - 1
  gl2 <- N - k
  cm_entre <- sc_entre / gl1
  cm_dentro <- sc_dentro / gl2
  F_cal <- cm_entre / cm_dentro
  p_valor <- stats::pf(F_cal, gl1, gl2, lower.tail = FALSE)
  eta2 <- sc_entre / sc_total
  f_critico <- stats::qf(1 - alfa, gl1, gl2)

  tabla <- data.frame(
    Fuente = c("Entre grupos", "Dentro de grupos (error)", "Total"),
    SC = c(sc_entre, sc_dentro, sc_total),
    gl = c(gl1, gl2, N - 1),
    CM = c(cm_entre, cm_dentro, NA),
    F = c(F_cal, NA, NA),
    p = c(p_valor, NA, NA),
    stringsAsFactors = FALSE
  )

  # ---- Supuestos ----------------------------------------------------------------
  residuos <- df$y - medias_g[as.character(df$g)]
  sw <- if (N >= 3 && N <= 5000) stats::shapiro.test(residuos) else NULL
  desvios <- abs(df$y - tapply(df$y, df$g, stats::median)[as.character(df$g)])
  levene <- summary(stats::aov(desvios ~ df$g))[[1]]
  bartlett <- stats::bartlett.test(y ~ g, data = df)
  cumple <- function(p) ifelse(p >= alfa, "S\u00ed se cumple", "No se cumple")
  supuestos <- data.frame(
    Supuesto = c("Normalidad de los residuos", "Igualdad de varianzas", "Igualdad de varianzas"),
    Prueba = c("Shapiro-Wilk", "Levene (Brown-Forsythe)", "Bartlett"),
    Estadistico = c(if (is.null(sw)) NA else unname(sw$statistic), levene$`F value`[1],
                    unname(bartlett$statistic)),
    p = c(if (is.null(sw)) NA else sw$p.value, levene$`Pr(>F)`[1], bartlett$p.value),
    stringsAsFactors = FALSE
  )
  supuestos$Conclusion <- cumple(supuestos$p)
  normal_ok <- is.na(supuestos$p[1]) || supuestos$p[1] >= alfa
  varianzas_ok <- supuestos$p[2] >= alfa

  # ---- Alternativas -------------------------------------------------------------
  welch <- stats::oneway.test(y ~ g, data = df, var.equal = FALSE)
  kruskal <- stats::kruskal.test(y ~ g, data = df)
  alternativas <- data.frame(
    Prueba = c("ANOVA cl\u00e1sico", "ANOVA de Welch", "Kruskal-Wallis"),
    Estadistico = c(F_cal, unname(welch$statistic), unname(kruskal$statistic)),
    gl = c(sprintf("%d, %d", gl1, gl2),
           sprintf("%d, %s", gl1, .num(welch$parameter[2], 1)),
           as.character(kruskal$parameter)),
    p = c(p_valor, welch$p.value, kruskal$p.value),
    Usar_si = c("Normalidad y varianzas iguales", "Normalidad, varianzas distintas",
                "No hay normalidad (compara medianas/rangos)"),
    stringsAsFactors = FALSE
  )
  recomendada <- if (normal_ok && varianzas_ok) 1 else if (normal_ok) 2 else 3

  # ---- Tukey --------------------------------------------------------------------
  tk <- stats::TukeyHSD(modelo, conf.level = 1 - alfa)$g
  tukey <- data.frame(Comparacion = rownames(tk), diferencia = tk[, "diff"],
                      inf = tk[, "lwr"], sup = tk[, "upr"], p = tk[, "p adj"],
                      stringsAsFactors = FALSE)
  tukey$Significativa <- ifelse(tukey$p < alfa, "S\u00ed", "No")
  rownames(tukey) <- NULL
  letras <- .letras_tukey(medias_g, tk, alfa)

  # ---- Conclusion ---------------------------------------------------------------
  efecto <- .interpretar(eta2, c(0.01, 0.06, 0.14), c("trivial", "peque\u00f1o", "mediano", "grande"))
  decision <- if (p_valor < alfa) {
    sprintf("se rechaza H0: al menos una media de '%s' es distinta entre los grupos de '%s'",
            variable, grupo)
  } else {
    sprintf("no se rechaza H0: no hay evidencia de que las medias de '%s' difieran entre los grupos de '%s'",
            variable, grupo)
  }
  nota <- sprintf("F(%d, %d) = %s, %s (\u03b1 = %s): %s. \u03b7\u00b2 = %s (efecto %s).",
                  gl1, gl2, .num(F_cal, 2), .texto_p(p_valor), format(alfa), decision,
                  .num(eta2, 3), efecto)
  nota <- paste0(nota, " Supuestos: normalidad ", if (normal_ok) "s\u00ed" else "no",
                 ", varianzas iguales ", if (varianzas_ok) "s\u00ed" else "no",
                 ". Prueba recomendada: ", alternativas$Prueba[recomendada],
                 " (", .texto_p(alternativas$p[recomendada]), ").")

  # ---- Graficos -----------------------------------------------------------------
  lista_graficos <- list()
  if ("cajas" %in% graficos) {
    caja <- graficos_grupo(datos[stats::complete.cases(datos[c(variable, grupo)]), ],
                           variable, grupo, mostrar_puntos = TRUE,
                           titulo = paste(variable, "seg\u00fan", grupo),
                           subtitulo = "Grupos con la misma letra no difieren (Tukey)")
    alto <- max(df$y) + 0.08 * diff(range(df$y))
    caja <- caja + ggplot2::annotate("text", x = seq_len(k), y = alto,
                                     label = letras[levels(df$g)], fontface = "bold", size = 5)
    lista_graficos$cajas <- caja
  }
  if ("f" %in% graficos) {
    lista_graficos$f <- graficar_distribucion("f", gl = c(gl1, gl2), valor_cal = F_cal,
                                              nivel_confianza = 1 - alfa)
  }
  if ("tukey" %in% graficos) {
    tukey_g <- tukey
    tukey_g$Comparacion <- factor(tukey_g$Comparacion, levels = rev(tukey_g$Comparacion))
    lista_graficos$tukey <- ggplot2::ggplot(tukey_g, ggplot2::aes(y = .data$Comparacion,
                                                                  x = .data$diferencia,
                                                                  color = .data$Significativa)) +
      ggplot2::geom_vline(xintercept = 0, linetype = "dashed") +
      ggplot2::geom_errorbar(ggplot2::aes(xmin = .data$inf, xmax = .data$sup), width = 0.2,
                             orientation = "y",
                              linewidth = 0.8) +
      ggplot2::geom_point(size = 3) +
      ggplot2::scale_color_manual(values = stats::setNames(c("#d62728", "grey50"), c("S\u00ed", "No")),
                                  name = "\u00bfDiferencia significativa?") +
      ggplot2::labs(title = "Comparaciones m\u00faltiples de Tukey",
                    subtitle = sprintf("Intervalos del %s%%: si cruzan el 0, la diferencia no es significativa",
                                       format((1 - alfa) * 100)),
                    x = paste("Diferencia de medias de", variable), y = NULL) +
      .tema_grafico() + ggplot2::theme(legend.position = "top")
  }
  if ("qq" %in% graficos) {
    lista_graficos$qq <- grafico_qq(residuos, titulo = "Gr\u00e1fico Q-Q de los residuos",
                                    nombre_variable = "residuos")
  }

  # ---- Tablas -------------------------------------------------------------------
  kable <- NULL
  if (mostrar_tabla) {
    t_anova <- tabla
    t_anova$p <- .formatear_p(t_anova$p)
    t_sup <- supuestos
    t_sup$p <- .formatear_p(t_sup$p)
    t_alt <- alternativas
    t_alt$p <- .formatear_p(t_alt$p)
    t_alt$Prueba[recomendada] <- paste(t_alt$Prueba[recomendada], "(recomendada)")
    t_tk <- tukey
    t_tk$p <- .formatear_p(t_tk$p)
    desc <- descriptivos
    desc$Letra <- unname(letras[desc$Grupo])
    kable <- list(
      .kable_simple(desc, titulo = paste("Descriptivos de", variable, "por", grupo),
                    formato_tabla = formato_tabla, decimales = decimales,
                    nombres = c("Grupo", "n", "Media", "Desv. est.", "M\u00edn.", "M\u00e1x.", "Tukey")),
      .kable_simple(t_anova, titulo = "Tabla ANOVA", formato_tabla = formato_tabla,
                    decimales = decimales, fila_total = TRUE,
                    pie = sprintf("\u03b7\u00b2 = %s (efecto %s). F cr\u00edtico (\u03b1 = %s) = %s.",
                                  .num(eta2, 3), efecto, format(alfa), .num(f_critico, 3))),
      .kable_simple(t_sup, titulo = "Supuestos", formato_tabla = formato_tabla,
                    decimales = decimales,
                    nombres = c("Supuesto", "Prueba", "Estad\u00edstico", "p", "Conclusi\u00f3n")),
      .kable_simple(t_alt, titulo = "Pruebas alternativas", formato_tabla = formato_tabla,
                    decimales = decimales,
                    nombres = c("Prueba", "Estad\u00edstico", "gl", "p", "Usar si...")),
      .kable_simple(t_tk, titulo = "Comparaciones m\u00faltiples de Tukey",
                    formato_tabla = formato_tabla, decimales = decimales,
                    nombres = c("Comparaci\u00f3n", "Diferencia", "IC inf.", "IC sup.", "p ajustado",
                                "Significativa"))
    )
  }

  resultado <- .nueva_tabla_rodas(tabla = tabla, descriptivos = descriptivos,
                                  supuestos = supuestos, alternativas = alternativas,
                                  tukey = tukey, letras = letras, eta2 = eta2,
                                  F = F_cal, p = p_valor, modelo = modelo,
                                  kable = kable, graficos = lista_graficos, nota = nota)
  if (mostrar_tabla) resultado else invisible(resultado)
}

# Letras de Tukey (grupos que comparten letra no difieren).
# Se ordenan las medias de mayor a menor y se buscan los conjuntos maximos de
# grupos consecutivos sin diferencias significativas entre si.
.letras_tukey <- function(medias, tk, alfa = 0.05) {
  orden <- names(sort(medias, decreasing = TRUE))
  k <- length(orden)
  iguales <- matrix(TRUE, k, k, dimnames = list(orden, orden))
  for (fila in rownames(tk)) {
    par <- strsplit(fila, "-", fixed = TRUE)[[1]]
    if (length(par) != 2) {
      # nombres de grupo con guiones: buscar la separacion correcta
      for (i in seq_len(length(par) - 1)) {
        a <- paste(par[1:i], collapse = "-")
        b <- paste(par[(i + 1):length(par)], collapse = "-")
        if (a %in% orden && b %in% orden) { par <- c(a, b); break }
      }
    }
    if (tk[fila, "p adj"] < alfa) {
      iguales[par[1], par[2]] <- FALSE
      iguales[par[2], par[1]] <- FALSE
    }
  }
  conjuntos <- list()
  for (i in seq_len(k)) {
    j <- i
    while (j < k && all(iguales[i:(j + 1), i:(j + 1)])) j <- j + 1
    nuevo <- i:j
    ya_esta <- any(vapply(conjuntos, function(s) all(nuevo %in% s), logical(1)))
    if (!ya_esta) conjuntos[[length(conjuntos) + 1]] <- nuevo
  }
  letras <- stats::setNames(rep("", k), orden)
  for (s in seq_along(conjuntos)) {
    letras[conjuntos[[s]]] <- paste0(letras[conjuntos[[s]]], letters[s])
  }
  letras[names(medias)]
}
