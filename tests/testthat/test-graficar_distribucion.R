test_that("crea graficos para las cuatro distribuciones", {
  expect_s3_class(graficar_distribucion("z"), "ggplot")
  expect_s3_class(graficar_distribucion("t", gl = 15, tipo_prueba = "una_cola_derecha"), "ggplot")
  expect_s3_class(graficar_distribucion("chi", gl = 5), "ggplot")
  expect_s3_class(graficar_distribucion("f", gl = c(5, 20), valor_cal = 2.5), "ggplot")
  expect_s3_class(graficar_distribucion("chi", gl = 10, tipo_prueba = "intervalo_confianza"), "ggplot")
})

test_that("valores criticos correctos", {
  vc <- attr(graficar_distribucion("z", nivel_confianza = 0.95), "valores_criticos")
  expect_equal(vc, c(-1.96, 1.96), tolerance = 1e-3)
  vc <- attr(graficar_distribucion("t", gl = 10, tipo_prueba = "una_cola_derecha"), "valores_criticos")
  expect_equal(vc, qt(0.95, 10), tolerance = 1e-3)
})

test_that("Chi-cuadrado y F aceptan cola izquierda y dos colas", {
  vc <- attr(graficar_distribucion("chi", gl = 8, tipo_prueba = "dos_colas"), "valores_criticos")
  expect_equal(vc, qchisq(c(0.025, 0.975), 8), tolerance = 1e-3)
  vc <- attr(graficar_distribucion("chi", gl = 8, tipo_prueba = "una_cola_izquierda"), "valores_criticos")
  expect_equal(vc, qchisq(0.05, 8), tolerance = 1e-3)
  vc <- attr(graficar_distribucion("f", gl = c(4, 20), tipo_prueba = "dos_colas"), "valores_criticos")
  expect_length(vc, 2)
})

test_that("decision sobre H0", {
  expect_true(attr(graficar_distribucion("z", valor_cal = 2.5), "rechaza_h0"))
  expect_false(attr(graficar_distribucion("z", valor_cal = 1), "rechaza_h0"))
  expect_true(attr(graficar_distribucion("z", tipo_prueba = "una_cola_izquierda",
                                         valor_cal = -5), "rechaza_h0"))
  expect_false(attr(graficar_distribucion("chi", gl = 8, tipo_prueba = "una_cola_derecha",
                                          valor_cal = 3), "rechaza_h0"))
  expect_null(attr(graficar_distribucion("z"), "rechaza_h0"))
})

test_that("casos extremos no fallan", {
  expect_s3_class(graficar_distribucion("chi", gl = 1), "ggplot")
  expect_s3_class(graficar_distribucion("f", gl = c(1, 1)), "ggplot")
  expect_s3_class(graficar_distribucion("f", gl = c(50, 60), valor_cal = 10), "ggplot")
  expect_s3_class(graficar_distribucion("z", xlim_personalizado = c(-3, 3)), "ggplot")
})

test_that("valida los argumentos", {
  expect_error(graficar_distribucion("t"), "gl")
  expect_error(graficar_distribucion("chi"), "gl")
  expect_error(graficar_distribucion("f", gl = 5), "gl1")
  expect_error(graficar_distribucion("t", gl = c(1, 2)), "gl")
  expect_error(graficar_distribucion("z", nivel_confianza = 95), "entre 0 y 1")
  expect_error(graficar_distribucion("w"), "distribucion")
  expect_error(graficar_distribucion("z", tipo_prueba = "otra"), "tipo_prueba")
})
