#PRIMERA VERSIÖN

#PREGUNTA PROBLEMA
## ¿De qué manera se relaciona el crecimiento económico municipal 
#   con la deserción escolar en la educación media en Colombia durante 
#   el periodo 2012-2024?

# HIPÓTESIS
## El crecimiento económico municipal se relaciona positivamente 
#  con la deserción escolar, especialmente en la educación media, 
#  debido al mayor costo de oportunidad de permanecer estudiando 
#  ante una expansión de las oportunidades laborales.
# BASADO EN: teoría del capital humano 

#-----------------------
# Librerias

pacman::p_load(
  
  plm,        # Para usar modelos con Data Panel
  gplots,     # Para usar herramientas de graficación 
  stargazer,  # Para generar tablas comparativas en los modelos
  haven,      # Para importar datos
  sandwich,   # Para estimar errores robustos
  lmtest,     # Para realizar inferencia estadística
  tseries,    # Para manipular series de tiempo
  wooldridge,  # Para usar los datasets del libro de Woolridge
  tidyverse,  # Paquete que incluye ggplot2 y dplyr
  car         # Para verificar normalidad con gráficos de distribución cuantil.
  
)

library(plm)
library(gplots)
library(ggplot2)
library(stargazer)
library(sandwich)
library(lmtest)
library(tseries)
library(wooldridge)
library(haven) #importar datos
library (tidyverse)
library(car)


# 1. DATOS DE LA MUESTRA FINAL --------------------------------------------
datos <- read.csv(
  here("bases_excel_csv", "datos_media_2012_2024.csv"),
  fileEncoding = "UTF-8",
  colClasses = c(cod_municipio = "character")
)

datos <- read.csv(
  "/home/roldan/econometria2_workspace/econometrics_podcast/bases_excel_csv/datos_media_2012_2024.csv",
  fileEncoding = "UTF-8",
  colClasses   = c(cod_municipio = "character"))

datos <- datos[order(datos$cod_municipio, datos$anio), ]

print(dim(datos))             # 13955 filas y 7 columnas
print(names(datos))
print(colSums(is.na(datos)))
stopifnot(!anyNA(datos), !anyDuplicated(datos[c("cod_municipio", "anio")]))
stopifnot(all(datos$poblacion > 0))
stopifnot(all(abs(datos$ln_pob - log(datos$poblacion)) < 1e-8))
stopifnot(sd(datos$crecimiento_log_100) > 0)

# 2. ANÁLISIS DEL COMPORTAMIENTO -------------------------------------------
# Deserción y reprobación están en %. Crecimiento es 100 por la diferencia
# de logaritmos del valor agregado municipal ajustado por precios departamentales.
# El control demográfico mide población de 5 a 16 años, no matrícula en media.
print(summary(datos[, c("desercion_media", "crecimiento_log_100",
                        "poblacion", "reprobacion_media_lag1")]))
print(table(datos$anio))
print(table(datos$desercion_media))

# Cada municipio observado en el año pesa igual. La composición puede cambiar.
# Estos promedios no son tasas nacionales ponderadas por matrícula.
promedios <- aggregate(cbind(desercion_media, crecimiento_log_100) ~ anio,
                       data = datos, FUN = mean)
print(promedios)

plot(promedios$anio, promedios$desercion_media, type = "l", pch = 19,
     col = "#18665D", lwd = 2, xlab = "Año", ylab = "Deserción media (%)",
     main = "Deserción en educación media(Promedio municipal)")

plot(promedios$anio, promedios$crecimiento_log_100, type = "l", pch = 19,
     col = "#295982", lwd = 2, xlab = "Año", ylab = "Crecimiento (100 x cambio en log)",
     main = "Crecimiento del valor agregado (Promedio municipal)")
abline(h = 0, lty = 2, col = "gray50")

# 3. CONVERSIÓN A DATOS DE PANEL ------------------------------------------
panel <- pdata.frame(datos, index = c("cod_municipio", "anio"))
print(pdim(panel))                 # Unidades, años por unidad y total de filas
print(is.pbalanced(panel))         # FALSE: no todos tienen los mismos años
print(table(is.pconsecutive(panel)))  # FALSE indica al menos un salto de año

# 4. VARIACIÓN ENTRE MUNICIPIOS Y EN EL TIEMPO ------------------------------
# pvar indica qué variables NO cambian en alguna dimensión.
# Una variable constante dentro de cada municipio no se identifica con EF.
print(pvar(panel))
# Para ver el cambio de las dos variables principales en un municipio:
print(subset(datos, cod_municipio == "25745"))  # Simijaca

# 5. MODELOS --------------------------------------
# factor(anio) incluye binarias anuales para choques comunes. Año base en niveles: 2012.
# El CSV ya contiene el rezago de reprobación. No hay que volver a rezagarlo.

edu <- desercion_media ~ crecimiento_log_100 + ln_pob +
  reprobacion_media_lag1 + factor(anio)

Pooled <- plm(edu, data = panel, model = "pooling")
Fixed  <- plm(edu, data = panel, model = "within", effect = "individual")
# Con este panel incompleto y las binarias anuales, el método predeterminado
# de EA produce una matriz singular. Wallace-Hussain estima las varianzas
# a partir de los residuos de MCO combinados y mantiene la misma ecuación.
Random <- plm(edu, data = panel, model = "random", random.method = "walhus")

# Primeras diferencias (PD). Solo restamos años consecutivos del mismo municipio.
# Iniciamos un tramo al cambiar de municipio o al encontrar un salto de año.
# En summary(FD), n = 1414 cuenta tramos y no municipios. Hay 12541 cambios anuales.
# Los otros tres estimadores siguen usando los 1122 códigos municipales.
cambia_municipio <- diff(as.integer(datos$cod_municipio)) != 0
salto_de_anio <- diff(datos$anio) != 1
datos$tramo <- cumsum(c(TRUE, cambia_municipio | salto_de_anio))
FD <- plm(edu, data = datos, index = c("tramo", "anio"), model = "fd")
stopifnot(nobs(FD) == sum(!cambia_municipio & !salto_de_anio))

print(summary(Pooled))
print(summary(Fixed))
print(summary(Random))
print(summary(FD))

# Comparación sencilla de las pendientes. No elegimos el mayor R cuadrado.
variables <- c("crecimiento_log_100", "ln_pob", "reprobacion_media_lag1")
tabla <- cbind(MCO = coef(Pooled)[variables], EF = coef(Fixed)[variables],
               EA = coef(Random)[variables], PD = coef(FD)[variables])
print(round(tabla, 6))

# 6. SELECCIÓN DEL MODELO --------------------------------------------------
# Con un nivel de 5 %, p < 0.05 implica rechazar la hipótesis nula (H0).
# Un valor p mayor o igual a 0.05 no demuestra que la H0 sea cierta.

# 6.1. F: H0 = todos los municipios comparten el mismo intercepto.
# Si se rechaza, hay evidencia a favor de EF frente a MCO combinados.
print(pFtest(Fixed, Pooled))

# 6.2. LM de Breusch-Pagan: H0 = varianza del efecto municipal igual a cero.
# Si se rechaza, hay un componente municipal. Aún falta comparar EA y EF.
print(plmtest(Pooled, effect = "individual", type = "bp"))

# 6.3. Hausman: H0 = diferencias no sistemáticas entre EF y EA.
# Si se rechaza, preferimos EF bajo los supuestos del modelo.
print(phtest(Fixed, Random))

# 6.4. Wooldridge, como en la monitoría. Se usa el objeto de PD ya estimado.
# h0 = "fe": H0 = sin correlación serial en los errores originales.
# h0 = "fd": H0 = sin correlación serial en los errores diferenciados.
# Si solo se rechaza la segunda, los resultados favorecen EF frente a PD.
# Si se rechazan ambas, la prueba no decide cuál es más eficiente.
print(pwfdtest(FD, h0 = "fe"))
print(pwfdtest(FD, h0 = "fd"))

# 7. VALIDACIÓN DE SUPUESTOS Y ERRORES ROBUSTOS -----------------------------
# Con el CSV analizado, las pruebas anteriores respaldan efectos fijos.
# EF compara cada municipio consigo mismo y conserva las binarias de año.
# La exogeneidad estricta no se demuestra con estos tests. Un choque escolar
# pasado puede afectar la reprobación rezagada. Interpretaremos asociaciones.

# 7.1. Heterocedasticidad. H0 = varianza constante.
# bptest es un diagnóstico orientativo. Para EF usamos los datos centrados
# por municipio. Así evitamos volver a evaluar el modelo combinado.
print(bptest(Pooled))
y_ef <- as.numeric(pmodel.response(Fixed))
x_ef <- model.matrix(Fixed)
print(bptest(y_ef ~ x_ef))

# 7.2. Autocorrelación: se examinó en 6.4 con Wooldridge para panel.
# 7.3. Normalidad. H0 de Jarque-Bera = normalidad de los errores.
# Su valor p es orientativo porque las filas de un municipio pueden depender entre sí.
errores <- as.numeric(residuals(Fixed))
hist(errores, breaks = 50, col = "#86BDB3", border = "white",
     main = "Residuos de efectos fijos", xlab = "Residuo", ylab = "Frecuencia")
qqnorm(errores, pch = 20, cex = 0.5, main = "Cuantiles normales y residuos de EF",
       xlab = "Cuantiles teóricos", ylab = "Cuantiles observados")
qqline(errores, col = "#B8452A", lwd = 2)
print(jarque.bera.test(errores))

# 7.4. Errores estándar de Arellano agrupados por municipio.
# Admiten heterocedasticidad y correlación dentro del municipio.
# Cambian los errores estándar y las pruebas, no los coeficientes de EF.
MCOV <- vcovHC(Fixed, method = "arellano", type = "HC1", cluster = "group")
resultado_final <- coeftest(Fixed, vcov. = MCOV)
print(resultado_final)
# La primera columna mide la asociación en puntos porcentuales de deserción
# por una unidad adicional de crecimiento_log_100, manteniendo lo demás fijo.
print(resultado_final["crecimiento_log_100", ])

# 8. COMPROBACIÓN COMPLEMENTARIA DE HAUSMAN (OPCIONAL) ---------------------
# La prueba clásica es sensible a la heterocedasticidad. Según el capítulo 6
# de las notas, se puede contrastar la importancia conjunta de las medias
# municipales de los tres regresores con una prueba de Wald robusta.
# Between() repite la media de cada municipio en sus años observados.
panel$prom_crec <- Between(panel$crecimiento_log_100)
panel$prom_pob <- Between(panel$ln_pob)
panel$prom_repr <- Between(panel$reprobacion_media_lag1)
ampliada <- update(ecuacion, . ~ . + prom_crec + prom_pob + prom_repr)
Mundlak <- plm(ampliada, data = panel, model = "pooling")
V_mundlak <- vcovHC(Mundlak, method = "arellano", type = "HC1", cluster = "group")
# H0 = los tres coeficientes de las medias son cero. Rechazar apoya EF.
print(waldtest(Pooled, Mundlak, vcov = V_mundlak, test = "Chisq"))

# Para consultar solo los tres coeficientes de interés del modelo final:
print(resultado_final[variables, ])



