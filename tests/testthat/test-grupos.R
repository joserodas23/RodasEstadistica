df <- data.frame(
  sexo = factor(c("M", "M", "M", "F", "F", "F", "F"), levels = c("M", "F")),
  ciudad = c("A", "B", "A", "A", "B", "B", NA),
  x = c(1, 2, 3, 10, 20, 30, 40),
  y = c(5, 5, 5, 5, NA, 6, 7)
)

# ---- descriptivos_grupo ---------------------------------------------------

test_that("calcula bien por grupo y respeta el orden del factor", {
  r <- descriptivos_grupo(df, variables = "x", grupos = "sexo", mostrar_tabla = FALSE)
  expect_s3_class(r, "tabla_rodas")
  expect_equal(r$tabla$sexo, c("M", "F"))
  expect_equal(r$tabla$n, c(3, 4))
  expect_equal(r$tabla$media, c(2, 25))
  expect_equal(r$tabla$de, c(1, sd(c(10, 20, 30, 40))))
  expect_equal(r$tabla$mediana, c(2, 25))
})

test_that("sin grupos describe toda la muestra y cuenta los NA", {
  r <- descriptivos_grupo(df, variables = "y", estadisticos = c("n", "na", "media"),
                          mostrar_tabla = FALSE)
  expect_equal(nrow(r$tabla), 1)
  expect_equal(r$tabla$n, 6)
  expect_equal(r$tabla$na, 1)
  expect_equal(r$tabla$media, mean(df$y, na.rm = TRUE))
})

test_that("variables por defecto: todas las numericas", {
  r <- descriptivos_grupo(df, grupos = "sexo", mostrar_tabla = FALSE)
  expect_equal(unique(r$tabla$Variable), c("x", "y"))
})

test_that("dos grupos, total y aviso por grupos vacios", {
  expect_warning(
    r <- descriptivos_grupo(df, "x", grupos = c("ciudad", "sexo"), total = TRUE,
                            mostrar_tabla = FALSE),
    "NA"
  )
  expect_equal(r$tabla$ciudad, c("A", "A", "B", "B", "Total"))
  expect_equal(r$tabla$sexo, c("M", "F", "M", "F", "Total"))
  expect_equal(r$tabla$n[5], 6)
})

test_that("asimetria, curtosis e IC coinciden con las formulas", {
  set.seed(1)
  z <- rexp(50)
  r <- descriptivos_grupo(data.frame(z = z), "z",
                          estadisticos = c("asimetria", "curtosis", "ic_inf", "ic_sup", "cv"),
                          mostrar_tabla = FALSE)$tabla
  n <- 50; d <- z - mean(z); m2 <- mean(d^2)
  g1 <- mean(d^3) / m2^1.5
  expect_equal(r$asimetria, g1 * sqrt(n * (n - 1)) / (n - 2))
  ic <- t.test(z)$conf.int
  expect_equal(c(r$ic_inf, r$ic_sup), as.numeric(ic))
  expect_equal(r$cv, sd(z) / mean(z) * 100)
})

test_that("tabla html con bloques por variable y nombres en espanol", {
  r <- descriptivos_grupo(df, c("x", "y"), grupos = "sexo",
                          nombres_variables = c(x = "Variable X"))
  expect_match(r$kable, "Variable: Variable X")
  expect_match(r$kable, "Desv. est.")
  r1 <- descriptivos_grupo(df, "x", grupos = "sexo")
  expect_false(grepl("Variable:", r1$kable))
  expect_s3_class(descriptivos_grupo(df, "x", formato_tabla = "simple")$kable, "knitr_kable")
  expect_match(descriptivos_grupo(df, "x")$kable, "Media")
  expect_match(descriptivos_grupo(df, c("x", "y"))$kable, "Desv. est.")
})

test_that("errores claros", {
  expect_error(descriptivos_grupo(1:3), "data frame")
  expect_error(descriptivos_grupo(df, "zz"), "no existen")
  expect_error(descriptivos_grupo(df, "sexo"), "no son numericas")
  expect_error(descriptivos_grupo(df, "x", grupos = "zz"), "no existen")
  expect_error(descriptivos_grupo(df, "x", estadisticos = "moda"), "desconocidos")
  expect_error(descriptivos_grupo(df, "x", nivel_confianza = 95), "entre 0 y 1")
})

# ---- graficos_grupo -------------------------------------------------------

test_that("todos los tipos devuelven un ggplot que se puede dibujar", {
  for (t in c("boxplot", "violin", "puntos", "media", "histograma", "densidad")) {
    g <- graficos_grupo(df, "x", "sexo", tipo = t)
    expect_s3_class(g, "ggplot")
    expect_silent(ggplot2::ggplot_build(g))
  }
})

test_that("faceta, sin grupo y horizontal funcionan", {
  g <- graficos_grupo(encuesta, "peso", "sexo", faceta = "ciudad", tipo = "media")
  expect_s3_class(g$facet, "FacetWrap")
  expect_silent(ggplot2::ggplot_build(g))
  g2 <- graficos_grupo(encuesta, "peso", "sexo", faceta = "ciudad", tipo = "histograma")
  expect_s3_class(g2$facet, "FacetGrid")
  expect_silent(ggplot2::ggplot_build(graficos_grupo(encuesta, "edad")))
  expect_s3_class(graficos_grupo(encuesta, "edad", "sexo", horizontal = TRUE)$coordinates,
                  "CoordFlip")
})

test_that("el nombre del grupo lleva el n y el titulo por defecto", {
  g <- graficos_grupo(df, "x", "sexo")
  expect_equal(levels(g$data$g), c("M\n(n = 3)", "F\n(n = 4)"))
  expect_equal(g$labels$title, "x seg\u00fan sexo")
})

test_that("medias e IC del grafico de medias son correctos", {
  g <- graficos_grupo(df, "x", "sexo", tipo = "media", mostrar_n = FALSE)
  expect_equal(g$data$media, c(2, 25))
  expect_equal(g$data$margen[1], qt(0.975, 2) * 1 / sqrt(3))
})

test_that("errores claros en graficos_grupo", {
  expect_error(graficos_grupo(df, "x", "sexo", tipo = "pastel"), "tipo")
  expect_error(graficos_grupo(df, "zz", "sexo"), "no existe")
  expect_error(graficos_grupo(df, "sexo"), "no es numerica")
  expect_error(graficos_grupo(df, "x", "sexo", tipo = "media", barra_error = "x"), "barra_error")
})
