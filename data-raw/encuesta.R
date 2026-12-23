# Genera el conjunto de datos de ejemplo 'encuesta' (datos simulados).
# Ejecutar desde la raiz del paquete: source("data-raw/encuesta.R")
set.seed(2025)
n <- 150
sexo <- factor(sample(c("Hombre", "Mujer"), n, replace = TRUE), levels = c("Hombre", "Mujer"))
ciudad <- factor(sample(c("Ciudad A", "Ciudad B", "Ciudad C"), n, replace = TRUE,
                        prob = c(0.4, 0.35, 0.25)),
                 levels = c("Ciudad A", "Ciudad B", "Ciudad C"))
edad <- as.integer(pmin(65, pmax(18, round(rnorm(n, 38, 11)))))
estatura <- round(ifelse(sexo == "Hombre", rnorm(n, 171, 7), rnorm(n, 159, 6)), 1)
imc <- rnorm(n, 25 + 0.04 * (edad - 38), 3)
peso <- round(imc * (estatura / 100)^2, 1)
base_ingreso <- c("Ciudad A" = 1500, "Ciudad B" = 1200, "Ciudad C" = 950)[as.character(ciudad)]
ingreso <- round(base_ingreso * exp(rnorm(n, 0.01 * (edad - 38), 0.45)), -1)
ingreso[c(17, 58, 121)] <- NA
satisfaccion <- factor(sample(c("Baja", "Media", "Alta", "Muy alta"), n, replace = TRUE,
                              prob = c(0.15, 0.35, 0.35, 0.15)),
                       levels = c("Baja", "Media", "Alta", "Muy alta"), ordered = TRUE)
encuesta <- data.frame(sexo, ciudad, edad, estatura, peso, ingreso = unname(ingreso),
                       satisfaccion, stringsAsFactors = FALSE)
save(encuesta, file = "data/encuesta.rda", compress = "bzip2", version = 2)
