test_that("entropia_shannon coincide con la formula", {
  r <- entropia_shannon(c("A", "A", "B", "C"), grafico = FALSE, mostrar_tabla = FALSE)
  p <- c(0.5, 0.25, 0.25)
  expect_equal(r$indices$H, -sum(p * log2(p)))
  expect_equal(r$indices$H_max, log2(3))
  expect_equal(r$indices$equidad, 1.5 / log2(3))
  expect_equal(r$indices$simpson, 1 - sum(p^2))
  expect_equal(r$indices$efectivas, 2^1.5)
  expect_equal(sum(r$tabla$aporte), r$indices$H)
  # Casos extremos
  expect_equal(entropia_shannon(rep("A", 5), mostrar_tabla = FALSE, grafico = FALSE)$indices$H, 0)
  expect_equal(entropia_shannon(rep(c("A", "B", "C", "D"), 3), mostrar_tabla = FALSE,
                                grafico = FALSE)$indices$equidad, 1)
  # Nats y correccion de Miller-Madow
  n <- entropia_shannon(c("A", "A", "B", "C"), base = exp(1), correccion = TRUE,
                        mostrar_tabla = FALSE, grafico = FALSE)
  expect_equal(n$indices$H, -sum(p * log(p)) + 2 / 8)
  # Niveles que no aparecen cuentan para H maxima
  nv <- entropia_shannon(c("Si", "No"), niveles = c("Si", "No", "NS"), mostrar_tabla = FALSE,
                         grafico = FALSE)
  expect_equal(nv$indices$k, 3)
  expect_equal(nv$indices$H_max, log2(3))
})

test_that("entropia_shannon por grupo, tablas y errores", {
  r <- entropia_shannon(encuesta$satisfaccion, grupo = encuesta$ciudad)
  expect_equal(r$indices$Grupo, c("Ciudad A", "Ciudad B", "Ciudad C", "Total"))
  expect_length(r$kable, 1)
  expect_match(r$nota, "diversidad")
  expect_silent(ggplot2::ggplot_build(r$graficos$grupos))
  r1 <- entropia_shannon(encuesta$satisfaccion)
  expect_length(r1$kable, 2)
  expect_error(entropia_shannon(c("A", "B"), base = 1), "base")
  expect_error(entropia_shannon(c("A", "B"), grupo = 1), "misma longitud")
})

test_that("detectar_atipicos: IQR, z, z modificado y Grubbs", {
  tiempos <- c(12, 14, 13, 15, 14, 13, 12, 16, 14, 45)
  r <- detectar_atipicos(tiempos, mostrar_tabla = FALSE, grafico = FALSE)
  expect_equal(r$atipicos$Valor, 45)
  expect_equal(r$atipicos$Fila, 10)
  expect_equal(r$atipicos$Tipo, "Extremo")
  q <- quantile(tiempos, c(0.25, 0.75), names = FALSE)
  expect_equal(r$limites$ls, q[2] + 1.5 * diff(q))
  expect_equal(tiempos[!r$es_atipico], tiempos[-10])
  rz <- detectar_atipicos(tiempos, metodo = "z", mostrar_tabla = FALSE, grafico = FALSE)
  expect_equal(nrow(rz$atipicos), 0)   # el atipico infla la desviacion: z no lo detecta
  rm <- detectar_atipicos(tiempos, metodo = "z_modificado", mostrar_tabla = FALSE, grafico = FALSE)
  expect_equal(rm$atipicos$Valor, 45)
  rg <- detectar_atipicos(tiempos, metodo = "grubbs", mostrar_tabla = FALSE, grafico = FALSE)
  expect_equal(rg$atipicos$Valor, 45)
  expect_lt(rg$atipicos$Criterio, 0.05)
  # NA en los datos: se ignoran y es_atipico queda NA
  rn <- detectar_atipicos(c(tiempos, NA), mostrar_tabla = FALSE, grafico = FALSE)
  expect_true(is.na(rn$es_atipico[11]))
})

test_that("detectar_atipicos por grupo, grafico y errores", {
  r <- detectar_atipicos(encuesta$peso, grupo = encuesta$sexo)
  expect_equal(r$limites$Grupo, c("Hombre", "Mujer"))
  expect_silent(ggplot2::ggplot_build(r$graficos$atipicos))
  for (m in c("z", "z_modificado", "grubbs")) {
    expect_silent(ggplot2::ggplot_build(detectar_atipicos(encuesta$ingreso, metodo = m)$graficos[[1]]))
  }
  expect_error(detectar_atipicos(letters), "numerico")
  expect_error(detectar_atipicos(1:10, metodo = "x"), "metodo")
  expect_error(detectar_atipicos(c(1, 2)), "al menos 3")
})

test_that("grafico_qq dibuja y hace Shapiro-Wilk", {
  g <- grafico_qq(encuesta$estatura)
  expect_s3_class(g, "ggplot")
  expect_equal(attr(g, "shapiro")$p, shapiro.test(encuesta$estatura)$p.value)
  expect_match(g$labels$title, "estatura")
  g2 <- grafico_qq(encuesta$peso, grupo = encuesta$sexo)
  expect_equal(nrow(attr(g2, "shapiro")), 2)
  expect_silent(ggplot2::ggplot_build(g2))
})

cultivo <- data.frame(
  fertilizante = rep(c("A", "B", "C"), each = 6),
  rendimiento = c(20, 22, 19, 21, 23, 20, 25, 27, 26, 24, 28, 26, 21, 23, 22, 20, 24, 22)
)

test_that("anova_grupos coincide con aov, TukeyHSD y las pruebas de R", {
  r <- anova_grupos(cultivo, "rendimiento", "fertilizante", graficos = "ninguno",
                    mostrar_tabla = FALSE)
  s <- summary(aov(rendimiento ~ fertilizante, data = cultivo))[[1]]
  expect_equal(r$F, s$`F value`[1])
  expect_equal(r$p, s$`Pr(>F)`[1])
  expect_equal(r$tabla$SC[1:2], s$`Sum Sq`)
  expect_equal(r$eta2, s$`Sum Sq`[1] / sum(s$`Sum Sq`))
  tk <- TukeyHSD(aov(rendimiento ~ fertilizante, data = cultivo))$fertilizante
  expect_equal(r$tukey$p, unname(tk[, "p adj"]))
  expect_equal(unname(r$letras), c("b", "a", "b"))
  expect_equal(r$alternativas$p[3],
               kruskal.test(rendimiento ~ fertilizante, data = cultivo)$p.value)
  expect_match(r$nota, "se rechaza H0")
})

test_that("anova_grupos: tablas, graficos y errores", {
  r <- anova_grupos(encuesta, "peso", "ciudad")
  expect_length(r$kable, 5)
  expect_named(r$graficos, c("cajas", "f", "tukey", "qq"))
  for (g in r$graficos) expect_silent(ggplot2::ggplot_build(g))
  expect_error(anova_grupos(cultivo, "rendimiento", "zz"), "no existe")
  expect_error(anova_grupos(cultivo, "fertilizante", "rendimiento"), "numerica")
  expect_error(anova_grupos(cultivo, "rendimiento", "fertilizante", graficos = "pastel"), "graficos")
})

test_that("letras de Tukey: todos iguales y todos distintos", {
  iguales <- data.frame(g = rep(c("A", "B", "C"), each = 5), y = c(1:5, 1:5 + 0.1, 1:5 - 0.1))
  r <- anova_grupos(iguales, "y", "g", graficos = "ninguno", mostrar_tabla = FALSE)
  expect_true(all(r$letras == "a"))
  distintos <- data.frame(g = rep(c("A", "B", "C"), each = 5),
                          y = c(1:5 / 10, 10 + 1:5 / 10, 20 + 1:5 / 10))
  r2 <- anova_grupos(distintos, "y", "g", graficos = "ninguno", mostrar_tabla = FALSE)
  expect_equal(unname(r2$letras), c("c", "b", "a"))
})

test_that("tabla_contingencia: frecuencias, porcentajes y chi-cuadrado", {
  r <- tabla_contingencia(encuesta$sexo, encuesta$satisfaccion, mostrar_tabla = FALSE,
                          grafico = "ninguno")
  ch <- suppressWarnings(chisq.test(table(encuesta$sexo, encuesta$satisfaccion), correct = FALSE))
  expect_equal(r$prueba$chi2, unname(ch$statistic))
  expect_equal(r$prueba$p, ch$p.value)
  expect_equal(r$prueba$v_cramer, sqrt(unname(ch$statistic) / (150 * 1)))
  expect_equal(unname(r$porcentajes[, "Total"]), rep(100, 3))
  rc <- tabla_contingencia(encuesta$sexo, encuesta$satisfaccion, porcentaje = "columna",
                           mostrar_tabla = FALSE, grafico = "ninguno")
  expect_equal(unname(rc$porcentajes["Total", ]), rep(100, 5))
  # 2 x 2 con esperadas pequenas: Fisher
  fuma <- c(rep("Fuma", 8), rep("No fuma", 12))
  tos <- c(rep("Si", 5), rep("No", 3), "Si", rep("No", 8), "Si", "No", "No")
  r2 <- tabla_contingencia(fuma, tos, mostrar_tabla = FALSE, grafico = "ninguno")
  expect_equal(r2$prueba$p_fisher, fisher.test(table(fuma, tos))$p.value)
  expect_match(r2$nota, "Fisher")
})

test_that("tabla_contingencia: nombres, graficos y errores", {
  r <- tabla_contingencia(encuesta$sexo, encuesta$ciudad)
  expect_match(r$kable, "sexo")
  expect_match(r$kable, "ciudad")
  for (tipo in c("agrupadas", "apiladas", "apiladas_100")) {
    g <- tabla_contingencia(encuesta$sexo, encuesta$ciudad, grafico = tipo)$graficos$barras
    expect_silent(ggplot2::ggplot_build(g))
  }
  expect_error(tabla_contingencia(1:3, 1:2), "misma longitud")
  expect_error(tabla_contingencia(rep("a", 3), c("x", "y", "x")), "al menos 2")
  expect_error(tabla_contingencia(encuesta$sexo, encuesta$ciudad, porcentaje = "x"), "porcentaje")
})

test_that("correlacion coincide con cor.test y lm", {
  r <- correlacion(encuesta, "estatura", "peso", mostrar_tabla = FALSE)
  ct <- cor.test(encuesta$estatura, encuesta$peso)
  expect_equal(r$tabla$r, unname(ct$estimate))
  expect_equal(r$tabla$p, ct$p.value)
  expect_equal(c(r$tabla$ic_inf, r$tabla$ic_sup), as.numeric(ct$conf.int))
  expect_equal(r$tabla$pendiente, unname(coef(lm(peso ~ estatura, data = encuesta))[2]))
  expect_match(r$nota, "positiva")
  rs <- correlacion(encuesta, "edad", "ingreso", metodo = "spearman", mostrar_tabla = FALSE)
  d <- na.omit(encuesta[c("edad", "ingreso")])
  expect_equal(rs$tabla$r, cor(d$edad, d$ingreso, method = "spearman"))
  rg <- correlacion(encuesta, "estatura", "peso", grupo = "sexo")
  expect_equal(rg$tabla$Grupo, c("Hombre", "Mujer", "Total"))
  expect_silent(ggplot2::ggplot_build(rg$graficos$dispersion))
  expect_error(correlacion(encuesta, "sexo", "peso"), "numericas")
  expect_error(correlacion(encuesta, "edad", "peso", metodo = "x"), "metodo")
})

test_that("matriz_correlacion es simetrica y coincide con cor", {
  r <- matriz_correlacion(encuesta, c("edad", "estatura", "peso"))
  expect_equal(r$tabla, cor(encuesta[c("edad", "estatura", "peso")]), ignore_attr = TRUE)
  expect_true(isSymmetric(r$p))
  expect_silent(ggplot2::ggplot_build(r$graficos$mapa))
  expect_error(matriz_correlacion(encuesta, "edad"), "al menos 2")
})

test_that("curva_lorenz: Gini correcto y casos extremos", {
  x <- c(1, 2, 3, 4, 10)
  r <- curva_lorenz(x, mostrar_tabla = FALSE)
  diferencias <- abs(outer(x, x, "-"))
  expect_equal(unname(r$gini), sum(diferencias) / (2 * length(x)^2 * mean(x)))
  expect_equal(unname(curva_lorenz(rep(5, 10), mostrar_tabla = FALSE)$gini), 0)
  rg <- curva_lorenz(encuesta$ingreso, grupo = encuesta$ciudad)
  expect_equal(rg$tabla$Grupo, c("Ciudad A", "Ciudad B", "Ciudad C", "Total"))
  expect_silent(ggplot2::ggplot_build(rg$graficos$lorenz))
  expect_error(curva_lorenz(c(-1, 2, 3)), "no negativos")
})

test_that("diagrama_pareto ordena y marca las categorias vitales", {
  defectos <- c(rep("Rayado", 42), rep("Golpe", 25), rep("Mancha", 12),
                rep("Grieta", 8), rep("Color", 5), rep("Otro", 3))
  g <- diagrama_pareto(defectos)
  t <- attr(g, "tabla")
  expect_equal(t$Categoria[1:3], c("Rayado", "Golpe", "Mancha"))
  expect_equal(t$acumulado[6], 100)
  expect_equal(sum(t$vital), 3)
  expect_silent(ggplot2::ggplot_build(g))
  g2 <- diagrama_pareto(c(B = 10, A = 30, C = 5))
  expect_equal(attr(g2, "tabla")$Categoria, c("A", "B", "C"))
  expect_error(diagrama_pareto("A"), "al menos 2")
  expect_error(diagrama_pareto(defectos, limite = 120), "limite")
})
