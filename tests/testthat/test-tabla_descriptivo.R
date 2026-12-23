resumen <- data.frame(
  Temperatura = c("Alta", "Baja", "Alta", "Baja"),
  Cultivo = c("Maiz", "Maiz", "Trigo", "Trigo"),
  media = c(1.234, 2.5, 3.333, 4),
  stringsAsFactors = FALSE
)

test_that("agrupa por la primera columna de texto con repetidos", {
  k <- tabla_descriptivo(resumen)
  expect_s3_class(k, "kableExtra")
  expect_match(k, "Temperatura: Alta")
  expect_match(k, "Temperatura: Baja")
  expect_match(k, "1.23")
})

test_that("renombrar la columna de grupo mantiene los grupos", {
  k <- tabla_descriptivo(resumen, columnas_renombrar = c(Temp = "Temperatura", Media = "media"))
  expect_match(k, "Temp: Alta")
  expect_match(k, "Media")
  k2 <- tabla_descriptivo(resumen, variable_grupo = "Temperatura",
                          columnas_renombrar = c(Temp = "Temperatura"))
  expect_match(k2, "Temp: Baja")
})

test_that("sin grupos usa nombre_sin_grupo", {
  global <- data.frame(n = 10, media = 5.5)
  k <- tabla_descriptivo(global, nombre_sin_grupo = "Todos")
  expect_match(k, "Todos")
  expect_false(grepl("nombre_sin_grupo", k))
})

test_that("una fila por grupo no forma bloques", {
  k <- tabla_descriptivo(data.frame(Cultivo = c("A", "B"), media = 1:2))
  expect_false(grepl("Cultivo: A", k))
})

test_that("errores claros", {
  expect_error(tabla_descriptivo(resumen, variable_grupo = "X"), "no existe")
  expect_error(tabla_descriptivo(resumen, columnas_renombrar = c(a = "zzz")), "no existen")
  expect_error(tabla_descriptivo(1:3), "data frame")
})

test_that("decimales parejos por columna, enteros sin decimales y Total destacado", {
  df <- data.frame(g = c("A", "B", "Total"), n = c(3, 4, 7), media = c(1.5, 2, 1.75))
  k <- tabla_descriptivo(df, nombre_sin_grupo = "X")
  expect_match(k, "> 2.00 <", fixed = TRUE)
  expect_match(k, "> 7 <", fixed = TRUE)
  expect_false(grepl("7.00", k, fixed = TRUE))
  expect_match(k, "rgba(238, 238, 238", fixed = TRUE)
  expect_match(k, "background-color: steelblue", fixed = TRUE)
})
