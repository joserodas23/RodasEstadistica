test_that("graficar_discreta calcula las probabilidades exactas", {
  g <- graficar_discreta("binomial", n = 10, p = 0.3, valor = 3)
  expect_s3_class(g, "ggplot")
  expect_equal(attr(g, "probabilidad"), dbinom(3, 10, 0.3))
  expect_equal(attr(graficar_discreta("binomial", n = 15, p = 0.1, tipo = "menor_igual", valor = 2),
                    "probabilidad"), pbinom(2, 15, 0.1))
  expect_equal(attr(graficar_discreta("binomial", n = 15, p = 0.1, tipo = "menor", valor = 2),
                    "probabilidad"), pbinom(1, 15, 0.1))
  expect_equal(attr(graficar_discreta("poisson", lambda = 3, tipo = "mayor_igual", valor = 5),
                    "probabilidad"), 1 - ppois(4, 3))
  expect_equal(attr(graficar_discreta("poisson", lambda = 3, tipo = "mayor", valor = 5),
                    "probabilidad"), 1 - ppois(5, 3))
  expect_equal(attr(graficar_discreta("hipergeometrica", N = 20, K = 6, n = 5, a = 1, b = 2),
                    "probabilidad"), sum(dhyper(1:2, 6, 14, 5)))
  # Geometrica: ensayos hasta el primer exito
  expect_equal(attr(graficar_discreta("geometrica", p = 0.25, tipo = "menor_igual", valor = 4),
                    "probabilidad"), 1 - 0.75^4)
  expect_equal(attr(graficar_discreta("geometrica", p = 0.25), "media"), 4)
  # Binomial negativa: ensayos hasta r exitos
  expect_equal(attr(graficar_discreta("binomial_negativa", r = 3, p = 0.4, valor = 7),
                    "probabilidad"), choose(6, 2) * 0.4^3 * 0.6^4)
  tabla <- attr(graficar_discreta("binomial", n = 4, p = 0.5), "tabla")
  expect_equal(sum(tabla$P_igual), 1)
  expect_true(is.na(attr(graficar_discreta("binomial", n = 4, p = 0.5), "probabilidad")))
})

test_that("graficar_discreta valida y aproxima con la normal", {
  expect_error(graficar_discreta("binomial", n = 10), "necesita: p")
  expect_error(graficar_discreta("binomial", n = 10, p = 2), "entre 0 y 1")
  expect_error(graficar_discreta("binomial", n = 10, p = 0.5, tipo = "igual"), "valor")
  expect_error(graficar_discreta("binomial", n = 10, p = 0.5, a = 5, b = 2), "menor o igual")
  expect_error(graficar_discreta("normal"), "distribucion")
  g <- graficar_discreta("binomial", n = 40, p = 0.5, a = 18, b = 24, aprox_normal = TRUE)
  expect_match(g$labels$subtitle, "Aproximaci")
  expect_silent(ggplot2::ggplot_build(g))
  expect_warning(graficar_discreta("geometrica", p = 0.3, aprox_normal = TRUE), "solo se aplica")
})

test_that("graficar_probabilidad calcula areas y percentiles", {
  expect_equal(attr(graficar_probabilidad("normal", a = 1.96), "probabilidad"), pnorm(1.96))
  g <- graficar_probabilidad("normal", media = 165, de = 8, tipo = "entre", a = 160, b = 175)
  expect_equal(attr(g, "probabilidad"), pnorm(175, 165, 8) - pnorm(160, 165, 8))
  expect_match(g$labels$caption, "z = ")
  g2 <- graficar_probabilidad("normal", media = 165, de = 8, probabilidad = 0.9)
  expect_equal(attr(g2, "valores"), qnorm(0.9, 165, 8))
  g3 <- graficar_probabilidad("t", gl = 12, tipo = "entre", probabilidad = 0.95)
  expect_equal(attr(g3, "valores"), qt(c(0.025, 0.975), 12))
  expect_equal(attr(graficar_probabilidad("chi", gl = 5, tipo = "mayor", a = 11.07), "probabilidad"),
               1 - pchisq(11.07, 5))
  expect_equal(attr(graficar_probabilidad("f", gl = c(3, 20), tipo = "mayor", a = 3), "probabilidad"),
               1 - pf(3, 3, 20))
  expect_equal(attr(graficar_probabilidad("exponencial", tasa = 1 / 1000, a = 500), "probabilidad"),
               pexp(500, 1 / 1000))
  g4 <- graficar_probabilidad("uniforme", minimo = 0, maximo = 10, tipo = "fuera", a = 2, b = 7)
  expect_equal(attr(g4, "probabilidad"), 0.5)
  expect_silent(ggplot2::ggplot_build(g4))
  expect_error(graficar_probabilidad("t"), "gl")
  expect_error(graficar_probabilidad("normal", tipo = "entre", a = 1), "'b'")
  expect_error(graficar_probabilidad("normal", probabilidad = 1.5), "entre 0 y 1")
})

test_that("teorema_bayes calcula previas, conjuntas y posteriores", {
  r <- teorema_bayes(c(M1 = 0.5, M2 = 0.3, M3 = 0.2), c(0.02, 0.03, 0.05), evento = "D",
                     mostrar_tabla = FALSE, grafico = "ninguno")
  expect_equal(r$prob_evento, 0.5 * 0.02 + 0.3 * 0.03 + 0.2 * 0.05)
  expect_equal(unname(r$posteriores), c(0.01, 0.009, 0.01) / 0.029)
  expect_equal(sum(r$posteriores), 1)
  r2 <- teorema_bayes(c(A = 0.4, B = 0.6), c(B = 0.5, A = 0.1), mostrar_tabla = FALSE,
                      grafico = "ninguno")
  expect_equal(unname(r2$posteriores["A"]), 0.04 / (0.04 + 0.3))
  r3 <- teorema_bayes(c(0.5, 0.5), c(0.3, 0.7), grafico = "ambos")
  expect_named(r3$graficos, c("arbol", "barras"))
  expect_equal(r3$tabla$Hipotesis, c("A1", "A2"))
  expect_silent(ggplot2::ggplot_build(r3$graficos$arbol))
  expect_error(teorema_bayes(c(0.5, 0.6), c(0.1, 0.2)), "sumar 1")
  expect_error(teorema_bayes(c(0.5, 0.5), c(0.1)), "misma longitud")
  expect_error(teorema_bayes(c(0.5, 0.5), c(0.1, 1.2)), "entre 0 y 1")
})

test_that("prueba_diagnostica da VPP y VPN correctos", {
  r <- prueba_diagnostica(0.01, 0.95, 0.90, grafico = FALSE)
  expect_equal(r$vpp, 0.01 * 0.95 / (0.01 * 0.95 + 0.99 * 0.10))
  expect_equal(r$vpn, 0.99 * 0.90 / (0.99 * 0.90 + 0.01 * 0.05))
  expect_equal(r$tabla$Total[3], 10000)
  expect_error(prueba_diagnostica(1.2, 0.9, 0.9), "prevalencia")
})

test_that("simulaciones devuelven graficos reproducibles", {
  g1 <- simular_tcl("exponencial", tamanos = c(1, 30), repeticiones = 200, semilla = 3)
  g2 <- simular_tcl("exponencial", tamanos = c(1, 30), repeticiones = 200, semilla = 3)
  expect_equal(attr(g1, "medias"), attr(g2, "medias"))
  expect_equal(nrow(attr(g1, "medias")), 400)
  expect_silent(ggplot2::ggplot_build(g1))
  m30 <- attr(g1, "medias")$media[attr(g1, "medias")$n == 30]
  expect_lt(abs(mean(m30) - 1), 0.1)
  l <- simular_lgn(p = 0.3, lanzamientos = 500, series = 2, semilla = 1)
  expect_equal(nrow(attr(l, "datos")), 1000)
  expect_error(simular_tcl("gamma"), "poblacion")
  expect_error(simular_lgn(p = 2), "entre 0 y 1")
})
