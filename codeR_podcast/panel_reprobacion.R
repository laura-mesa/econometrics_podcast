# ECONOMETRÍA II | ¿Cómo se relacionan los recursos educativos y la reprobación?
# Datos de panel municipal de Colombia, 2012-2024. Sin rezagos.
# Guías: Monitoría 9 y Notas de clase Datos de Panel (caps. 4 a 6).
#
# En RStudio, ejecuta con Source o por bloques en orden con Ctrl + Enter.
# Al abrirse el explorador selecciona base_unificada.csv. El original se conserva.
# Si prefieres empezar con Panel_reprobacion.csv, lee la nota de la sección 3.

# 0. Paquetes --------------------------------------------------------------
# Instala solo la primera vez, quitando el signo # de la siguiente línea.
# install.packages(c("plm", "lmtest", "sandwich"))
library(plm)
library(lmtest)
library(sandwich)

# Variables necesarias para estimar el modelo.
# Variables necesarias para estimar el modelo.
variables <- c("reprobacion", "ln_sgp", "cobertura", "crecimiento",
               "pentagono", "matricula", "ln_poblacion", "grande")

datos <- read.csv(file.choose(), fileEncoding = "UTF-8",
                  colClasses = c(cod_municipio = "character"))

datos <- datos[order(datos$cod_municipio, datos$anio), ]

# Verificar variables dummy
table(datos$pentagono)
table(datos$grande)

print(head(datos))
print(summary(datos[variables]))

# Distribución de las dummies por año
print(table(datos$anio, datos$pentagono))
print(table(datos$anio, datos$grande))

# Matriz de correlaciones
print(round(cor(datos[variables]), 2))

# Promedio de reprobación según clasificación municipal
print(aggregate(reprobacion ~ pentagono, datos, mean))
print(aggregate(reprobacion ~ grande, datos, mean))

# Promedios simples de municipios. Cada municipio tiene el mismo peso.
medias <- aggregate(cbind(reprobacion, sgp_pc) ~ anio, datos, mean)
print(medias)

plot(medias$anio, medias$reprobacion, type = "b", pch = 19, col = "#11665E",
     main = "Reprobación en educación media", xlab = "Año", ylab = "Promedio municipal (%)")
plot(medias$anio, medias$sgp_pc, type = "b", pch = 19, col = "#365584",
     main = "SGP de calidad por habitante de 5 a 16 años",
     xlab = "Año", ylab = "Promedio municipal (COP corrientes)")

#Graficas respecto a la variable dependiente
# Relación entre las variables independientes y la dependiente
par(mfrow = c(2,3))

plot(datos$ln_sgp, datos$reprobacion,
     main = "SGP y reprobación",
     xlab = "Ln SGP", ylab = "Reprobación",
     pch = 16, col = "grey")
abline(lm(reprobacion ~ ln_sgp, data = datos),
       col = "darkred", lwd = 2)

plot(datos$cobertura, datos$reprobacion,
     main = "Cobertura y reprobación",
     xlab = "Cobertura", ylab = "Reprobación",
     pch = 16, col = "grey")
abline(lm(reprobacion ~ cobertura, data = datos),
       col = "darkred", lwd = 2)

plot(datos$crecimiento, datos$reprobacion,
     main = "Crecimiento y reprobación",
     xlab = "Crecimiento", ylab = "Reprobación",
     pch = 16, col = "grey")
abline(lm(reprobacion ~ crecimiento, data = datos),
       col = "darkred", lwd = 2)

plot(datos$matricula, datos$reprobacion,
     main = "Matriculación y reprobación",
     xlab = "Matriculación", ylab = "Reprobación",
     pch = 16, col = "grey")
abline(lm(reprobacion ~ matricula, data = datos),
       col = "darkred", lwd = 2)

plot(datos$ln_poblacion, datos$reprobacion,
     main = "Población y reprobación",
     xlab = "Ln Población", ylab = "Reprobación",
     pch = 16, col = "grey")
abline(lm(reprobacion ~ ln_poblacion, data = datos),
       col = "darkred", lwd = 2)
par(mfrow = c(1,1))

# Gráficas de las variables dummy
par(mfrow = c(1,2))

boxplot(reprobacion ~ pentagono, data = datos,
        main = "Pentágono de Oro",
        names = c("Otros territorios", "Pentágono"),
        ylab = "Reprobación (%)",
        col = c("lightblue", "lightgreen"))

boxplot(reprobacion ~ grande, data = datos,
        main = "Tamaño poblacional del municipio",
        names = c("Hasta 100.000 hab.", "Más de 100.000 hab."),
        ylab = "Reprobación (%)",
        col = c("lightblue", "lightgreen"))

par(mfrow = c(1,1))


# 1. Convertir a panel y revisar la variación ------------------------------
panel <- pdata.frame(datos, index = c("cod_municipio", "anio"))

print(pdim(panel))
print(pvar(panel[variables]))

# 2. Estimar los cuatro modelos ----------------------------

# Y = reprobación en media. Las demás variables son explicativas.
repro <- reprobacion ~ ln_sgp * grande + cobertura + crecimiento +
  matricula + ln_poblacion
formula_grupo <- update(repro, . ~ . + pentagono)

# MCO combinados
mco <- plm(formula_grupo, data = panel, model = "pooling")

# Efectos aleatorios
aleatorios <- plm(formula_grupo, data = panel, model = "random",
                  random.method = "walhus")

# Efectos fijos 
fijos <- plm(repro, data = panel, model = "within", effect = "individual")

# Primeras diferencias. 
nuevo_municipio <- diff(as.integer(datos$cod_municipio)) != 0
salto <- diff(datos$anio) != 1
datos_fd <- datos
datos_fd$tramo <- cumsum(c(TRUE, nuevo_municipio | salto))

diferencias <- plm(repro, data = datos_fd,
                   index = c("tramo", "anio"),
                   model = "fd")


print(c(MCO = nobs(mco), EF = nobs(fijos), EA = nobs(aleatorios),
        Diferencias = nobs(diferencias)))
print(summary(mco))
print(summary(fijos))
print(summary(aleatorios))
print(summary(diferencias))

# 3. Seleccionar el modelo -------------------------------------------------
# Si p < 0,05, rechazamos la hipótesis nula de la prueba.
print(pFtest(fijos, mco))            # H0: basta el modelo combinado.
print(plmtest(mco, type = "bp"))     # H0: la varianza del efecto municipal es cero.
print(phtest(fijos, aleatorios))     # H0: las diferencias no son sistemáticas.
pwfdtest(diferencias, h0 = "fe") # Wooldridge, autocorrelación en los errores
pwfdtest(diferencias, h0 = "fd") # Wooldridge, autocorrelación en los errores diferenciados

print(bptest(mco))                   # H0: varianza constante en MCO combinados.
print(pwartest(fijos))               # H0: no hay autocorrelación en los errores de EF.

# 4. Validación de supuestos ----------------------------

residuos <- residuals(fijos)
ajustados <- fitted(fijos)

par(mfrow = c(2,2))

# Histograma de residuos
hist(as.numeric(residuos),
     breaks = 40,
     main = "Distribución de los residuos",
     xlab = "Residuos",
     col = "lightblue",
     border = "white")

# Gráfico de normalidad
qqnorm(as.numeric(residuos),
       main = "Normalidad de los residuos")
qqline(as.numeric(residuos), col = "red", lwd = 2)

# Residuos vs valores ajustados
plot(as.numeric(ajustados), as.numeric(residuos),
     main = "Residuos vs ajustados",
     xlab = "Valores ajustados",
     ylab = "Residuos",
     pch = 16, col = "#11665E30")
abline(h = 0, col = "red", lwd = 2)

# Autocorrelación de residuos
residuos_ant <- stats::lag(residuos, 1)
plot(as.numeric(residuos_ant), as.numeric(residuos),
     main = "Autocorrelación de residuos",
     xlab = "Residuo anterior",
     ylab = "Residuo actual",
     pch = 16, col = "#11665E30")

abline(lm(as.numeric(residuos) ~ as.numeric(residuos_ant)),
       col = "red", lwd = 2)

par(mfrow = c(1,1))

#Normalidad
tseries::jarque.bera.test(as.numeric(residuos))

# Heterocedasticidad en efectos fijos
y <- pmodel.response(fijos)
X <- model.matrix(fijos)

bptest(y ~ X)

# Autocorrelación en efectos fijos
pwartest(fijos)

#Wald
# Si se rechaza H0, esto respalda preferir fijos frente a aleatorios.
aux <- datos
aux$m_sgp <- ave(aux$ln_sgp, aux$cod_municipio)
aux$m_cob <- ave(aux$cobertura, aux$cod_municipio)
aux$m_cre <- ave(aux$crecimiento, aux$cod_municipio)
aux$m_mat <- ave(aux$matricula, aux$cod_municipio)
aux$m_pob <- ave(aux$ln_poblacion, aux$cod_municipio)
ampliado <- plm(update(formula_grupo, . ~ . + m_sgp + m_cob + m_cre + m_mat + m_pob),
                data = aux, index = c("cod_municipio", "anio"), model = "pooling")
print(waldtest(ampliado, mco, test = "Chisq",
               vcov = vcovHC(ampliado, method = "arellano", cluster = "group")))


# Errores robustos(arellano)
errores <- vcovHC(fijos, method = "arellano", cluster = "group")
resultado <- coeftest(fijos, vcov. = errores)
print(resultado)
cat("R2 dentro de los municipios:", summary(fijos)$r.squared[1], "\n")



