set.seed(1)
x <- rnorm(100, 50, 10)

test_that("tabla_cuantitativa calcula frecuencias correctas", {
  res <- tabla_cuantitativa(x, k = 5, mostrar_tabla = FALSE)
  expect_s3_class(res, "tabla_rodas")
  expect_equal(nrow(res$tabla), 5)
  expect_equal(sum(res$tabla$fi), 100)
  expect_equal(tail(res$tabla$Fi, 1), 100)
  expect_equal(tail(res$tabla$Hi, 1), 100)
  expect_equal(res$tabla$xi, round((res$tabla$li + res$tabla$ls) / 2, 2))
  expect_null(res$kable)
})

test_that("k = NULL usa la regla del metodo", {
  expect_equal(tabla_cuantitativa(x, mostrar_tabla = FALSE)$k, nclass.Sturges(x))
  expect_equal(tabla_cuantitativa(x, metodo = "fd", mostrar_tabla = FALSE)$k, nclass.FD(x))
  expect_equal(tabla_cuantitativa(x, metodo = "scott", mostrar_tabla = FALSE)$k, nclass.scott(x))
})

test_that("primer intervalo cerrado y los demas abiertos por la izquierda", {
  et <- tabla_cuantitativa(c(1, 2, 3, 4), k = 2, mostrar_tabla = FALSE)$tabla$Intervalo
  expect_match(et[1], "^\\[")
  expect_match(et[2], "^\\(")
})

test_that("casos especiales de los cortes", {
  expect_equal(nrow(tabla_cuantitativa(rep(5, 10), mostrar_tabla = FALSE)$tabla), 1)
  expect_error(tabla_cuantitativa(x, metodo = "manual", breaks = c(40, 50, 60)), "no cubren")
  expect_error(tabla_cuantitativa(x, metodo = "manual"), "breaks")
  expect_error(tabla_cuantitativa(x, metodo = "manual", breaks = seq(0, 100, 20),
                                  labels = c("a", "b")), "etiquetas")
  expect_error(tabla_cuantitativa("a"), "numerico")
})

test_that("tabla_cuantitativa no cambia las opciones globales", {
  antes <- getOption("scipen")
  tabla_cuantitativa(x, formato_tabla = "simple")
  expect_equal(getOption("scipen"), antes)
})

test_that("la tabla formateada se crea en todos los formatos", {
  for (f in c("html", "latex", "markdown", "simple")) {
    res <- tabla_cuantitativa(x, formato_tabla = f)
    expect_false(is.null(res$kable))
  }
  expect_error(tabla_cuantitativa(x, formato_tabla = "pdf"), "formato_tabla")
})

test_that("tabla_frecuencia devuelve tabla y graficos", {
  res <- tabla_frecuencia(x, k = 6, grafico = "todos", mostrar_tabla = FALSE)
  expect_equal(nrow(res$tabla), 6)
  expect_named(res$graficos, c("histograma", "poligono", "ojiva"))
  expect_length(tabla_frecuencia(x, mostrar_tabla = FALSE)$graficos, 0)
  res <- tabla_frecuencia(x, metodo = "manual", breaks = c(0, 50, 100),
                          labels = c("Bajo", "Alto"), mostrar_tabla = FALSE)
  expect_equal(res$tabla$Intervalo, c("Bajo", "Alto"))
})

test_that("tabla_cualitativa ordena correctamente", {
  v <- c("b", "c", "a", "a", "a", "c", "c", "c")
  expect_equal(tabla_cualitativa(v, ordenar = "alfabetico", mostrar_tabla = FALSE)$tabla$Categoria,
               c("a", "b", "c"))
  expect_equal(tabla_cualitativa(v, ordenar = "frecuencia", mostrar_tabla = FALSE)$tabla$Categoria,
               c("c", "a", "b"))
  expect_equal(tabla_cualitativa(v, ordenar = "frecuencia", decrecer = FALSE,
                                 mostrar_tabla = FALSE)$tabla$Categoria, c("b", "a", "c"))
  expect_error(tabla_cualitativa(v, ordenar = "otro"), "ordenar")
})

test_that("tabla_cualitativa respeta el orden de las ordinales", {
  niv <- c("Primaria", "Secundaria", "Universitario", "Postgrado")
  v <- c("Primaria", "Secundaria", "Universitario", "Primaria", "Postgrado", "Secundaria")
  res <- tabla_cualitativa(v, ordinal = TRUE, niveles = niv, mostrar_tabla = FALSE)
  expect_equal(res$tabla$Categoria, niv)
  expect_equal(res$tabla$Fi, c(2, 4, 5, 6))
  expect_equal(tail(res$tabla$Hi, 1), 100)
  res_f <- tabla_cualitativa(factor(v, levels = niv), ordinal = TRUE, mostrar_tabla = FALSE)
  expect_equal(res_f$tabla$Categoria, niv)
  expect_warning(tabla_cualitativa(v, ordinal = TRUE, mostrar_tabla = FALSE), "orden")
  expect_error(tabla_cualitativa(v, niveles = c("Primaria")), "niveles")
})

test_that("tabla_cualitativa formatea con fila Total", {
  res <- tabla_cualitativa(c("Si", "No", "Si"), formato_tabla = "simple")
  expect_true(any(grepl("Total", res$kable)))
  expect_error(tabla_cualitativa(c("a", "b"), nombres_columnas = c("x", "y")), "nombres_columnas")
})

test_that("print de tabla_rodas funciona", {
  res <- tabla_cualitativa(c("Si", "No", "Si"), formato_tabla = "simple")
  expect_output(print(res), "Total")
  expect_output(print(tabla_cualitativa(c("Si", "No"), mostrar_tabla = FALSE)), "Categoria")
})
