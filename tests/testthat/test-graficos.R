set.seed(2)
x <- rnorm(80, 30, 5)
especies <- c("Jurel", "Anchoveta", "Anchoveta", "Caballa", "Anchoveta", "Jurel")

test_that("graficos_cuantitativos crea cada tipo de grafico", {
  for (g in c("histograma", "poligono", "poligono_barras", "ojiva", "boxplot")) {
    expect_s3_class(graficos_cuantitativos(x, grafico = g, mostrar_grafico = FALSE), "ggplot")
  }
  todos <- graficos_cuantitativos(x, grafico = "todos", mostrar_grafico = FALSE)
  expect_s3_class(todos, "graficos_rodas")
  expect_length(todos, 5)
})

test_that("acepta el resultado de tabla_cuantitativa", {
  tab <- tabla_cuantitativa(x, k = 5, mostrar_tabla = FALSE)
  expect_s3_class(graficos_cuantitativos(tab, mostrar_grafico = FALSE), "ggplot")
  expect_message(graficos_cuantitativos(tab, grafico = "boxplot", mostrar_grafico = FALSE),
                 "aproxima")
  expect_s3_class(graficos_cuantitativos(tabla_datos = tab$tabla, puntos_corte = tab$puntos_corte,
                                         grafico = "ojiva", mostrar_grafico = FALSE), "ggplot")
})

test_that("poligono cerrado en cero y ojiva desde cero", {
  pol <- graficos_cuantitativos(x, k = 5, grafico = "poligono", mostrar_grafico = FALSE)
  expect_equal(nrow(pol$data), 7)
  expect_equal(pol$data$y[c(1, 7)], c(0, 0))
  oj <- graficos_cuantitativos(x, k = 5, grafico = "ojiva", mostrar_grafico = FALSE)
  expect_equal(oj$data$y[1], 0)
  expect_equal(tail(oj$data$y, 1), 80)
})

test_that("graficos_cuantitativos valida argumentos", {
  expect_error(graficos_cuantitativos(x, grafico = "pastel"), "grafico")
  expect_error(graficos_cuantitativos(x, formato_salida = "otro"), "formato_salida")
  expect_error(graficos_cuantitativos(x, tema_grafico = "raro"), "tema_grafico")
  expect_error(graficos_cuantitativos(), "datos")
  expect_error(graficos_cuantitativos("a"), "numerico")
  datos <- graficos_cuantitativos(x, formato_salida = "datos")
  expect_named(datos, c("tabla_datos", "puntos_corte", "datos_originales"))
})

test_that("grafico_barras respeta el orden pedido", {
  orden <- function(p) levels(p$data$Categoria)
  expect_equal(orden(grafico_barras(especies)), c("Anchoveta", "Jurel", "Caballa"))
  expect_equal(orden(grafico_barras(especies, ordenar = "alfabetico")),
               c("Anchoveta", "Caballa", "Jurel"))
  expect_equal(orden(grafico_barras(especies, ordenar = "ninguno",
                                    niveles = c("Jurel", "Caballa", "Anchoveta"))),
               c("Jurel", "Caballa", "Anchoveta"))
  expect_error(grafico_barras(especies, ordenar = "x"), "ordenar")
})

test_that("grafico_barras con opciones", {
  expect_s3_class(grafico_barras(especies, tipo_valor = "frecuencia", horizontal = TRUE), "ggplot")
  expect_s3_class(grafico_barras(especies, colores = "Set2"), "ggplot")
  expect_s3_class(grafico_barras(especies, colores = "steelblue"), "ggplot")
  expect_s3_class(grafico_barras(especies, colores = c(Jurel = "red", Anchoveta = "blue",
                                                       Caballa = "green")), "ggplot")
  expect_silent(ggplot2::ggplot_build(grafico_barras(especies)))
  relleno <- unique(ggplot2::ggplot_build(grafico_barras(especies, colores = "steelblue"))$data[[1]]$fill)
  expect_equal(relleno, "steelblue")
  expect_warning(grafico_barras(especies, colores = "noesuncolor"), "no es un color")
})

test_that("graficar_distribucion usa cola derecha por defecto en Chi y F", {
  expect_length(attr(graficar_distribucion("chi", gl = 5), "valores_criticos"), 1)
  expect_length(attr(graficar_distribucion("f", gl = c(3, 10)), "valores_criticos"), 1)
  expect_length(attr(graficar_distribucion("z"), "valores_criticos"), 2)
})

test_that("grafico_circular respeta el orden y dibuja sin errores", {
  p <- grafico_circular(especies, ordenar = "alfabetico")
  expect_equal(levels(p$data$Categoria), c("Anchoveta", "Caballa", "Jurel"))
  expect_s3_class(grafico_circular(especies, dona = TRUE, etiquetas_con_caja = TRUE), "ggplot")
  expect_silent(ggplot2::ggplot_build(grafico_circular(especies, minimo_porcentaje_etiquetas = 20)))
})
