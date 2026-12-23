# RodasEstadistica

Paquete de R en español con tablas y gráficos para **estadística descriptiva e
inferencial**, pensado para la enseñanza y para informes.

## Instalación

```r
# install.packages("remotes")
remotes::install_github("joserodas23/RodasEstadistica")
library(RodasEstadistica)
```

## Funciones

| Función | Qué hace |
|---|---|
| `tabla_cualitativa()` | Tabla de frecuencias de una variable categórica (fi, hi%, y Fi, Hi% si es ordinal) |
| `grafico_barras()` | Gráfico de barras con porcentaje y frecuencia en cada barra |
| `grafico_circular()` | Gráfico circular o de dona |
| `tabla_cuantitativa()` | Tabla por intervalos de clase (xi, fi, Fi, hi%, Hi%) |
| `graficos_cuantitativos()` | Histograma, polígono de frecuencias, ojiva y diagrama de cajas |
| `tabla_frecuencia()` | Tabla por intervalos y sus gráficos en un solo paso |
| `tabla_descriptivo()` | Presenta un resumen de estadísticos (medias, desviaciones…) agrupado |
| `descriptivos_grupo()` | Calcula los descriptivos por grupos (sexo, ciudad…) desde los datos originales |
| `graficos_grupo()` | Compara grupos: boxplot, violín, medias con IC, histogramas y densidades |
| `graficar_distribucion()` | Curvas Z, t, Chi² y F con región de rechazo, valores críticos y decisión sobre H0 |

Cada función tiene ejemplos en su ayuda (`?tabla_cualitativa`, `?graficar_distribucion`, …)
y hay una guía completa: `vignette("guia-rodasestadistica")`.

## Ejemplos rápidos

### Variable cualitativa

```r
transporte <- c("Bus", "Auto", "Bus", "Bicicleta", "Bus", "Auto",
                "A pie", "Bus", "Auto", "Bus", "Bicicleta", "Bus")

tabla_cualitativa(transporte, ordenar = "frecuencia")   # tabla con fila Total
grafico_barras(transporte)                              # barras "50% (6)"
grafico_circular(transporte, dona = TRUE)               # gráfico de dona

# Variable ordinal: se indica el orden natural para que los acumulados tengan sentido
satisfaccion <- c("Alta", "Media", "Baja", "Media", "Alta", "Muy alta")
tabla_cualitativa(satisfaccion, ordinal = TRUE,
                  niveles = c("Baja", "Media", "Alta", "Muy alta"))
```

### Variable cuantitativa

```r
set.seed(123)
edades <- round(rnorm(60, mean = 35, sd = 10))

tabla_cuantitativa(edades)                         # intervalos según Sturges
tabla_cuantitativa(edades, k = 5)                  # exactamente 5 intervalos
graficos_cuantitativos(edades, grafico = "todos")  # los 5 gráficos juntos
tabla_frecuencia(edades, grafico = "histograma")   # tabla + histograma

# Guardar y reutilizar los resultados
res <- tabla_cuantitativa(edades, mostrar_tabla = FALSE)
res$tabla          # data frame con xi, fi, Fi, hi, Hi
graficos_cuantitativos(res, grafico = "ojiva")
```

### Varias poblaciones (por sexo, ciudad…)

```r
# 'encuesta' son datos simulados que vienen con el paquete
head(encuesta)

# Descriptivos de la estatura separados por sexo
descriptivos_grupo(encuesta, variables = "estatura", grupos = "sexo")

# Varias variables por ciudad, con fila Total
descriptivos_grupo(encuesta, variables = c("edad", "peso", "ingreso"),
                   grupos = "ciudad", total = TRUE)

# Sexo dentro de cada ciudad
descriptivos_grupo(encuesta, variables = "peso", grupos = c("ciudad", "sexo"))

# Gráficos para comparar los grupos
graficos_grupo(encuesta, "estatura", "sexo")                    # diagrama de cajas
graficos_grupo(encuesta, "peso", "ciudad", tipo = "media")      # medias con IC 95%
graficos_grupo(encuesta, "estatura", "sexo", tipo = "densidad") # densidades
graficos_grupo(encuesta, "peso", "sexo", faceta = "ciudad")     # paneles por ciudad
```

### Inferencia

```r
# Prueba Z bilateral al 95% con estadístico calculado 2.3
graficar_distribucion("z", valor_cal = 2.3)
#> Pie del gráfico: "Decisión: Cal = 2.30 cae en la región de rechazo: se rechaza H0"

# Prueba t de cola izquierda con 14 gl
graficar_distribucion("t", gl = 14, tipo_prueba = "una_cola_izquierda", valor_cal = -1.1)

# Prueba bilateral para una varianza con Chi-cuadrado
graficar_distribucion("chi", gl = 8, tipo_prueba = "dos_colas", valor_cal = 3.1)

# ANOVA: F con (3, 24) gl
graficar_distribucion("f", gl = c(3, 24), valor_cal = 4.2)
```

## Autor

José Luis Rodas Cobos
