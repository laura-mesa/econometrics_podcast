# ECONOMETRÍA II
# Empleo formal, deserción y recursos educativos
# Panel municipal de Colombia (2012-2016).

# librerias y base ------------------------------------------
library(plm)
library(lmtest)
library(sandwich)
library(corrplot)


variables <- c("cotizantes", "pet", "desercion_media", "sgp_cop")

datos <- read.csv(file.choose(), fileEncoding = "UTF-8",
                  colClasses = c(cod_municipio = "character"),
                  na.strings = c("", "NA", "NaN"), strip.white = TRUE)

necesarias <- c("cod_municipio", "anio", variables)
print(colSums(is.na(datos[necesarias])))

datos <- datos[complete.cases(datos[necesarias]), ]
datos <- datos[order(datos$cod_municipio, datos$anio), ]

print(head(datos[necesarias]))
print(summary(datos[variables]))
print(table(datos$anio))

# Matriz de correlaciones
mat_cor <- round(cor(datos[variables]),2); mat_cor

# Gráfico
corrplot(
  mat_cor,
  method = "square",
  type = "upper",
  order = "hclust",
  addCoef.col = "black",
  number.cex = 0.7,
  tl.col = "black",
  tl.cex = 0.9,
  col = colorRampPalette(c("darkblue", "#F7F7F7", "lightblue"))(200)
)

# Promedios simples de municipios. Cada municipio tiene el mismo peso.
medias <- aggregate(cbind(cotizantes, pet, desercion_media, sgp_cop) ~ anio,
                    datos, mean); medias

plot(medias$anio, medias$cotizantes, type = "b", pch = 19, col = "#11665E",
     main = "Empleo formal", xlab = "Año", ylab = "Promedio municipal de cotizantes")
plot(medias$anio, medias$sgp_cop, type = "b", pch = 19, col = "#365584",
     main = "SGP de calidad educativa", xlab = "Año",
     ylab = "Promedio municipal (COP corrientes)")

# Relación entre las explicativas y los cotizantes en niveles
par(mfrow = c(2,2))

plot(datos$pet, datos$cotizantes,
     main = "PET y empleo formal",
     xlab = "Población en edad de trabajar", ylab = "Cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ pet, data = datos), col = "darkred", lwd = 2)

plot(datos$desercion_media, datos$cotizantes,
     main = "Deserción y empleo formal",
     xlab = "Deserción en educación media (%)", ylab = "Cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ desercion_media, data = datos), col = "darkred", lwd = 2)

plot(datos$sgp_cop, datos$cotizantes,
     main = "SGP y empleo formal",
     xlab = "SGP de calidad (COP)", ylab = "Cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ sgp_cop, data = datos), col = "darkred", lwd = 2)

par(mfrow = c(1,1))

# 1. Convertir a panel y revisar la variación -------------------------------

# SGP en millones de pesos.
datos$sgp_millones <- datos$sgp_cop / 1000000

panel <- pdata.frame(datos, index = c("cod_municipio", "anio"))
print(pdim(panel))
print(pvar(panel[variables]))

# 2. Estimar los cuatro modelos --------------------------------------------

# Y = número de cotizantes. PET + población en edad de trabajar.
empleo <- cotizantes ~ pet + desercion_media + sgp_millones

# MCO combinados
mco <- plm(empleo, data = panel, model = "pooling")

# Efectos aleatorios
aleatorios <- plm(empleo, data = panel, model = "random",
                  random.method = "walhus")

# Efectos fijos individuales
fijos <- plm(empleo, data = panel, model = "within", effect = "individual")

# Primeras diferencias. Cada tramo contiene años consecutivos del mismo municipio.
nuevo_municipio <- diff(as.integer(datos$cod_municipio)) != 0
salto <- diff(datos$anio) != 1
datos_fd <- datos
datos_fd$tramo <- cumsum(c(TRUE, nuevo_municipio | salto))

diferencias <- plm(empleo, data = datos_fd,
                   index = c("tramo", "anio"), model = "fd")

print(c(MCO = nobs(mco), EF = nobs(fijos), EA = nobs(aleatorios),
        Diferencias = nobs(diferencias)))
print(summary(mco))
print(summary(fijos))
print(summary(aleatorios))
print(summary(diferencias))

# 3. Seleccionar el modelo --------------------------------------------------
# Si p < 0,05, rechazamos la hipótesis nula de la prueba.
print(pFtest(fijos, mco))         # H0: basta el modelo combinado.
print(plmtest(mco, type = "bp"))  # H0: la varianza del efecto municipal es cero.
print(phtest(fijos, aleatorios))  # H0: las diferencias no son sistemáticas.

# Wooldridge. H0 para los errores en niveles y en diferencias.
print(pwfdtest(diferencias, h0 = "fe"))  # H0: sin autocorrelación en niveles.
print(pwfdtest(diferencias, h0 = "fd"))  # H0: sin autocorrelación en diferencias.

print(bptest(mco))    # H0: varianza constante en MCO combinados.
print(pwartest(fijos)) # Prueba auxiliar de EF. Hay saltos de año en el panel.

# Wald sobre las medias municipales. Complementa la comparación de EF y EA.
aux <- datos
aux$m_pet <- ave(aux$pet, aux$cod_municipio)
aux$m_des <- ave(aux$desercion_media, aux$cod_municipio)
aux$m_sgp <- ave(aux$sgp_millones, aux$cod_municipio)

ampliado <- plm(update(empleo, . ~ . + m_pet + m_des + m_sgp),
                data = aux, index = c("cod_municipio", "anio"), model = "pooling")
print(waldtest(ampliado, mco, test = "Chisq",
               vcov = vcovHC(ampliado, method = "arellano", cluster = "group")))

# 4. Validación de supuestos del modelo en primeras diferencias -------------
# De acurdo a prueba Wooldridge, se elige PD
datos_pd <- datos[-1, c("cod_municipio", "anio")]
datos_pd$cotizantes <- diff(datos$cotizantes)
datos_pd$pet <- diff(datos$pet)
datos_pd$desercion_media <- diff(datos$desercion_media)
datos_pd$sgp_millones <- diff(datos$sgp_millones)
datos_pd <- datos_pd[!nuevo_municipio & !salto, ]

# Gráficas en primeras diferencias
par(mfrow = c(2,2))
# PET y empleo formal
plot(datos_pd$pet, datos_pd$cotizantes,
     main = "Variación de PET y empleo formal",
     xlab = "Variación de la PET",
     ylab = "Variación de cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ pet, data = datos_pd),
       col = "darkred", lwd = 2)

# Deserción y empleo formal
plot(datos_pd$desercion_media, datos_pd$cotizantes,
     main = "Variación de deserción y empleo formal",
     xlab = "Variación de la deserción (p.p.)",
     ylab = "Variación de cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ desercion_media, data = datos_pd),
       col = "darkred", lwd = 2)
# SGP y empleo formal
plot(datos_pd$sgp_millones, datos_pd$cotizantes,
     main = "Variación del SGP y empleo formal",
     xlab = "Variación del SGP (millones COP)",
     ylab = "Variación de cotizantes",
     pch = 16, col = "grey")
abline(lm(cotizantes ~ sgp_millones, data = datos_pd),
       col = "darkred", lwd = 2)
par(mfrow = c(1,1))

# MCO sobre estos cambios equivale a PD.
panel_pd <- pdata.frame(datos_pd, index = c("cod_municipio", "anio"))
modelo_pd <- plm(empleo, data = panel_pd, model = "pooling")
print(cbind(PD = coef(diferencias), PD_por_municipio = coef(modelo_pd)))
print(pdim(panel_pd))

#Residuos
residuos <- residuals(modelo_pd)
ajustados <- fitted(modelo_pd)

par(mfrow = c(2,2))

# Histograma de residuos
hist(as.numeric(residuos), breaks = 40,
     main = "Distribución de los residuos", xlab = "Residuos",
     col = "lightblue", border = "white")

# Gráfico de normalidad
qqnorm(as.numeric(residuos), main = "Normalidad de los residuos")
qqline(as.numeric(residuos), col = "red", lwd = 2)

# Residuos vs. valores ajustados
plot(as.numeric(ajustados), as.numeric(residuos),
     main = "Residuos vs. ajustados",
     xlab = "Cambio ajustado en cotizantes", ylab = "Residuos",
     pch = 16, col = "#11665E30")
abline(h = 0, col = "red", lwd = 2)

# Rezago del residuo dentro del mismo municipio, respetando los años faltantes.
panel_pd$residuo <- as.numeric(residuos)
residuos_ant <- stats::lag(panel_pd$residuo, 1)
plot(as.numeric(residuos_ant), as.numeric(residuos),
     main = "Autocorrelación de residuos",
     xlab = "Residuo anterior", ylab = "Residuo actual",
     pch = 16, col = "#11665E30")
abline(lm(as.numeric(residuos) ~ as.numeric(residuos_ant)),
       col = "red", lwd = 2)
par(mfrow = c(1,1))

# Normalidad
print(tseries::jarque.bera.test(as.numeric(residuos)))

# Heterocedasticidad en primeras diferencias. H0: varianza constante.
print(bptest(empleo, data = datos_pd))

# Errores Robustos -----------------------------
# Errores robustos de Arellano agrupados por municipio.

errores <- vcovHC(modelo_pd, method = "arellano", type = "sss", cluster = "group")
resultado <- coeftest(modelo_pd, vcov. = errores,
                      df = length(unique(datos_pd$cod_municipio)) - 1)
print(resultado)

# El coeficiente del SGP corresponde a un millón de pesos.
cat("Coeficiente del SGP por peso:", coef(modelo_pd)["sgp_millones"] / 1000000, "\n")
cat("R2 en primeras diferencias:", summary(diferencias)$r.squared[1], "\n")

# Significancia global del modelo en primeras diferencias con errores robustos.
print(pwaldtest(modelo_pd, test = "Chisq", vcov = errores))
