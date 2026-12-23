# RodasEstadistica

Paquete de R en español con tablas y gráficos para **estadística descriptiva,
probabilidad e inferencia**, pensado para la enseñanza y para informes. Cada
resultado trae la tabla con estilo, el gráfico y una frase con la
interpretación.

## Instalación

```r
# install.packages("remotes")
remotes::install_github("joserodas23/RodasEstadistica")
library(RodasEstadistica)
```

## Funciones

### Estadística descriptiva

| Función | Qué hace |
|---|---|
| `tabla_cualitativa()` | Tabla de frecuencias de una variable categórica (fi, hi%, y Fi, Hi% si es ordinal) |
| `grafico_barras()` | Gráfico de barras con porcentaje y frecuencia en cada barra |
| `grafico_circular()` | Gráfico circular o de dona |
| `entropia_shannon()` | Entropía de Shannon, equidad de Pielou, índice de Simpson (también por grupos) |
| `diagrama_pareto()` | Categorías ordenadas con la línea del % acumulado (regla 80/20) |
| `tabla_contingencia()` | Dos variables cualitativas cruzadas, chi-cuadrado, V de Cramér y barras |
| `tabla_cuantitativa()` | Tabla por intervalos de clase (xi, fi, Fi, hi%, Hi%) |
| `graficos_cuantitativos()` | Histograma, polígono de frecuencias, ojiva y diagrama de cajas |
| `tabla_frecuencia()` | Tabla por intervalos y sus gráficos en un solo paso |
| `tabla_descriptivo()` | Presenta un resumen de estadísticos ya calculado |
| `detectar_atipicos()` | Valores atípicos por IQR (Tukey), z, z modificado o Grubbs, con gráfico |
| `grafico_qq()` | Gráfico Q-Q de normalidad con banda de confianza y Shapiro-Wilk |
| `correlacion()` | Correlación (Pearson, Spearman, Kendall), recta de regresión y R² |
| `matriz_correlacion()` | Mapa de calor de correlaciones con asteriscos de significación |
| `curva_lorenz()` | Curva de Lorenz y coeficiente de Gini (desigualdad) |

### Varias poblaciones (grupos)

| Función | Qué hace |
|---|---|
| `descriptivos_grupo()` | Descriptivos por grupos (sexo, ciudad…) desde los datos originales |
| `graficos_grupo()` | Compara grupos: boxplot, violín, medias con IC, histogramas y densidades |
| `anova_grupos()` | ANOVA de un factor: supuestos, tabla, η², Welch, Kruskal-Wallis, Tukey con letras y gráficos |

### Probabilidad

| Función | Qué hace |
|---|---|
| `graficar_discreta()` | Binomial, Poisson, hipergeométrica, geométrica, binomial negativa: P(X = k), P(X ≤ k), ... |
| `graficar_probabilidad()` | Áreas bajo la Normal, t, Chi², F, exponencial y uniforme; también percentiles |
| `teorema_bayes()` | Probabilidades posteriores con tabla y diagrama de árbol |
| `prueba_diagnostica()` | Valores predictivos (VPP, VPN) de una prueba médica |
| `simular_tcl()` | Simulación del teorema central del límite |
| `simular_lgn()` | Simulación de la ley de los grandes números |

### Inferencia

| Función | Qué hace |
|---|---|
| `graficar_distribucion()` | Curvas Z, t, Chi² y F con región de rechazo, valores críticos y decisión sobre H0 |
| `anova_grupos()` | Ver arriba |

Cada función tiene ejemplos en su ayuda (`?entropia_shannon`, `?anova_grupos`, …)
y hay una guía completa: `vignette("guia-rodasestadistica")`. El paquete trae
los datos simulados `encuesta` para practicar.

## Ejemplos rápidos

### Variable cualitativa

```r
transporte <- c("Bus", "Auto", "Bus", "Bicicleta", "Bus", "Auto",
                "A pie", "Bus", "Auto", "Bus", "Bicicleta", "Bus")

tabla_cualitativa(transporte, ordenar = "frecuencia")   # tabla con fila Total
grafico_barras(transporte)                              # barras "50% (6)"
grafico_circular(transporte, dona = TRUE)               # gráfico de dona
diagrama_pareto(transporte)                             # Pareto

# Entropía de Shannon: ¿qué tan repartidas están las respuestas?
entropia_shannon(encuesta$satisfaccion)
entropia_shannon(encuesta$satisfaccion, grupo = encuesta$ciudad)

# Dos variables: ¿hay asociación entre sexo y satisfacción?
tabla_contingencia(encuesta$sexo, encuesta$satisfaccion)
```

### Variable cuantitativa

```r
set.seed(123)
edades <- round(rnorm(60, mean = 35, sd = 10))

tabla_cuantitativa(edades)                         # intervalos según Sturges
graficos_cuantitativos(edades, grafico = "todos")  # los 5 gráficos juntos
tabla_frecuencia(edades, grafico = "histograma")   # tabla + histograma

detectar_atipicos(encuesta$ingreso)                # atípicos (IQR de Tukey)
grafico_qq(encuesta$estatura)                      # ¿es normal?
correlacion(encuesta, "estatura", "peso")          # dispersión con recta
curva_lorenz(encuesta$ingreso)                     # desigualdad (Gini)
```

### Varias poblaciones (por sexo, ciudad…)

```r
descriptivos_grupo(encuesta, variables = "estatura", grupos = "sexo")
descriptivos_grupo(encuesta, c("edad", "peso", "ingreso"), grupos = "ciudad", total = TRUE)

graficos_grupo(encuesta, "estatura", "sexo")                # diagrama de cajas
graficos_grupo(encuesta, "peso", "ciudad", tipo = "media")  # medias con IC 95%

# ANOVA completo: supuestos, tabla, Tukey y gráficos
anova_grupos(encuesta, variable = "peso", grupo = "ciudad")
```

### Probabilidad

```r
graficar_discreta("binomial", n = 10, p = 0.3, valor = 3)                  # P(X = 3)
graficar_discreta("poisson", lambda = 3, tipo = "mayor_igual", valor = 5)  # P(X ≥ 5)
graficar_probabilidad("normal", media = 165, de = 8, tipo = "entre", a = 160, b = 175)
graficar_probabilidad("normal", media = 165, de = 8, probabilidad = 0.90)  # percentil 90

teorema_bayes(c(M1 = 0.5, M2 = 0.3, M3 = 0.2), c(0.02, 0.03, 0.05), evento = "Defectuosa")
prueba_diagnostica(prevalencia = 0.01, sensibilidad = 0.95, especificidad = 0.90)

simular_tcl("exponencial", semilla = 1)
simular_lgn(p = 0.5, semilla = 1)
```

### Inferencia

```r
# Prueba Z bilateral al 95% con estadístico calculado 2.3
graficar_distribucion("z", valor_cal = 2.3)
#> Pie del gráfico: "Decisión: Cal = 2.30 cae en la región de rechazo: se rechaza H0"

graficar_distribucion("t", gl = 14, tipo_prueba = "una_cola_izquierda", valor_cal = -1.1)
graficar_distribucion("chi", gl = 8, tipo_prueba = "dos_colas", valor_cal = 3.1)
graficar_distribucion("f", gl = c(3, 24), valor_cal = 4.2)
```

## Autor

José Luis Rodas Cobos
