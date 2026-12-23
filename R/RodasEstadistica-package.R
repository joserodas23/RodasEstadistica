#' RodasEstadistica: tablas y gráficos para estadística descriptiva e inferencial
#'
#' Funciones en español para enseñar y aplicar estadística.
#'
#' **Variables cualitativas**
#' * [tabla_cualitativa()]: tabla de frecuencias (fi, hi%, y Fi, Hi% si es ordinal).
#' * [grafico_barras()]: gráfico de barras con porcentajes y frecuencias.
#' * [grafico_circular()]: gráfico circular o de dona.
#' * [entropia_shannon()]: entropía de Shannon, equidad e índice de Simpson.
#' * [diagrama_pareto()]: categorías ordenadas con el % acumulado (regla 80/20).
#' * [tabla_contingencia()]: dos variables cruzadas con chi-cuadrado y V de Cramér.
#'
#' **Variables cuantitativas**
#' * [tabla_cuantitativa()]: tabla por intervalos de clase (xi, fi, Fi, hi%, Hi%).
#' * [graficos_cuantitativos()]: histograma, polígono, ojiva y diagrama de cajas.
#' * [tabla_frecuencia()]: tabla por intervalos y sus gráficos en un solo paso.
#' * [tabla_descriptivo()]: presenta un resumen de medias, desviaciones, etc.
#' * [detectar_atipicos()]: valores atípicos por IQR, z, z modificado o Grubbs.
#' * [grafico_qq()]: gráfico Q-Q de normalidad con banda y Shapiro-Wilk.
#' * [curva_lorenz()]: curva de Lorenz y coeficiente de Gini.
#' * [correlacion()] y [matriz_correlacion()]: correlación y regresión lineal.
#'
#' **Varias poblaciones (grupos)**
#' * [descriptivos_grupo()]: estadísticos descriptivos por sexo, ciudad, etc.
#' * [graficos_grupo()]: boxplot, violín, medias con barras de error,
#'   histogramas y densidades para comparar grupos.
#' * [anova_grupos()]: ANOVA de un factor con supuestos, Tukey y alternativas.
#' * [encuesta]: datos simulados para practicar.
#'
#' **Probabilidad**
#' * [graficar_discreta()]: binomial, Poisson, hipergeométrica, geométrica y
#'   binomial negativa.
#' * [graficar_probabilidad()]: áreas y percentiles de distribuciones continuas.
#' * [teorema_bayes()] y [prueba_diagnostica()]: probabilidades posteriores
#'   con diagrama de árbol.
#' * [simular_tcl()] y [simular_lgn()]: teorema central del límite y ley de los
#'   grandes números.
#'
#' **Inferencia**
#' * [graficar_distribucion()]: curvas Z, t, Chi-cuadrado y F con regiones de
#'   rechazo, valores críticos y decisión sobre H0.
#'
#' Para un recorrido con ejemplos: `vignette("guia-rodasestadistica")`.
#'
#' @keywords internal
#' @importFrom ggplot2 .data
"_PACKAGE"

# Variables calculadas por ggplot2 (after_stat) que no son objetos del paquete
utils::globalVariables("density")
