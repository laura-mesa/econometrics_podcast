#Clasificar individuos a partir del pentagono de ORO
#Antioquia, Bogotá, Valle del cauca, santander, Atlántico, otros
#Una DUMMY para cada año??
#Acaso ambos a la vez, creo que sería un modelo two-side-effect
#1. Aprobación/desercion ~ cobertura internet, tamaño grupo, 
#2. Cobertura neta ~ pentagono de oro.
rm(list = ls())
dev.off()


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

edu_municipal <- read.csv("/home/roldan/econometria2_workspace/econometrics_podcast/bases_excel_csv/colombia_men_educacion_municipal.csv")
view (edu_municipal)




panel.edu_municipal= pdata.frame(edu_municipal, index= c("CÓDIGO_MUNICIPIO", "AÑO"))



#DIMENSION
pdim(panel.edu_municipal)
pvar(panel.edu_municipal)



#1. Relación de las variables en la base de datos----
#calculemos promedio por año 
mean_year <- edu_municipal %>%
  group_by(AÑO)  %>%
  summarise(across(c(POBLACIÓN_5_16, TASA_MATRICULACIÓN_5_16, COBERTURA_NETA,
                     COBERTURA_NETA_TRANSICIÓN, COBERTURA_NETA_PRIMARIA, COBERTURA_NETA_SECUNDARIA, 
                     COBERTURA_NETA_MEDIA, COBERTURA_BRUTA, COBERTURA_BRUTA_TRANSICIÓN, COBERTURA_BRUTA_PRIMARIA,
                     COBERTURA_BRUTA_SECUNDARIA,COBERTURA_BRUTA_MEDIA, TAMAÑO_PROMEDIO_DE_GRUPO, SEDES_CONECTADAS_A_INTERNET,
                     DESERCIÓN, DESERCIÓN_TRANSICIÓN, DESERCIÓN_PRIMARIA, DESERCIÓN_SECUNDARIA, DESERCIÓN_MEDIA, 
                     APROBACIÓN, APROBACIÓN_TRANSICIÓN, APROBACIÓN_PRIMARIA, APROBACIÓN_SECUNDARIA, APROBACIÓN_MEDIA,
                     REPROBACIÓN, REPROBACIÓN_TRANSICIÓN, REPROBACIÓN_PRIMARIA, REPROBACIÓN_SECUNDARIA, REPROBACIÓN_MEDIA,
                     REPITENCIA, REPITENCIA_TRANSICIÓN, REPITENCIA_PRIMARIA, REPITENCIA_SECUNDARIA, REPITENCIA_MEDIA),
            \(x) mean(x, na.rm=TRUE)))



#calculamos promedio departamental
mean_departm <- edu_municipal %>%
  group_by(CÓDIGO_DEPARTAMENTO) %>%
  summarise(across(c(POBLACIÓN_5_16, TASA_MATRICULACIÓN_5_16, COBERTURA_NETA,
                     COBERTURA_NETA_TRANSICIÓN, COBERTURA_NETA_PRIMARIA, COBERTURA_NETA_SECUNDARIA, 
                     COBERTURA_NETA_MEDIA, COBERTURA_BRUTA, COBERTURA_BRUTA_TRANSICIÓN, COBERTURA_BRUTA_PRIMARIA,
                     COBERTURA_BRUTA_SECUNDARIA,COBERTURA_BRUTA_MEDIA, TAMAÑO_PROMEDIO_DE_GRUPO, SEDES_CONECTADAS_A_INTERNET,
                     DESERCIÓN, DESERCIÓN_TRANSICIÓN, DESERCIÓN_PRIMARIA, DESERCIÓN_SECUNDARIA, DESERCIÓN_MEDIA, 
                     APROBACIÓN, APROBACIÓN_TRANSICIÓN, APROBACIÓN_PRIMARIA, APROBACIÓN_SECUNDARIA, APROBACIÓN_MEDIA,
                     REPROBACIÓN, REPROBACIÓN_TRANSICIÓN, REPROBACIÓN_PRIMARIA, REPROBACIÓN_SECUNDARIA, REPROBACIÓN_MEDIA,
                     REPITENCIA, REPITENCIA_TRANSICIÓN, REPITENCIA_PRIMARIA, REPITENCIA_SECUNDARIA, REPITENCIA_MEDIA),
                   \(x) mean(x, na.rm=TRUE)))




#Deserción, resaltado pentágono de oro
pent <- c(5, 11, 76, 68, 8)   # Antioquia, Bogotá, Valle, Santander, Atlántico
mean_departm %>%
  mutate(cod  = as.numeric(CÓDIGO_DEPARTAMENTO),
         grupo = ifelse(cod %in% pent, "Pentágono de oro", "Resto")) %>%
  ggplot(aes(x = reorder(factor(CÓDIGO_DEPARTAMENTO), DESERCIÓN),
             y = DESERCIÓN, fill = grupo)) +
  geom_col() +
  geom_hline(aes(yintercept = mean(DESERCIÓN, na.rm = TRUE)), linetype = "dashed") +
  geom_text(aes(label = round(DESERCIÓN, 1)), hjust = -0.1, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Pentágono de oro" = "goldenrod", "Resto" = "grey60")) +
  labs(x = "Departamento", y = "Deserción promedio (%)", fill = NULL,
       title = "Deserción escolar promedio por departamento, 2011–2024") +
  theme_minimal()



#Tasa de matriculación promedio
mean_departm %>%
  mutate(cod   = as.numeric(CÓDIGO_DEPARTAMENTO),
         grupo = ifelse(cod %in% pent, "Pentágono de oro", "Resto")) %>%
  ggplot(aes(x = reorder(factor(CÓDIGO_DEPARTAMENTO), TASA_MATRICULACIÓN_5_16),
             y = TASA_MATRICULACIÓN_5_16, fill = grupo)) +
  geom_col() +
  geom_hline(aes(yintercept = mean(TASA_MATRICULACIÓN_5_16, na.rm = TRUE)),
             linetype = "dashed") +
  geom_text(aes(label = round(TASA_MATRICULACIÓN_5_16, 1)), hjust = -0.1, size = 3) +
  coord_flip() +
  scale_fill_manual(values = c("Pentágono de oro" = "goldenrod", "Resto" = "grey60")) +
  labs(x = "Departamento", y = "Tasa de matriculación 5–16 años (%)", fill = NULL,
       title = "Tasa de matriculación promedio por departamento, 2011–2024") +
  theme_minimal()



#aprobación media vs repitencia media
ggplot(panel.edu_municipal, aes(x = REPITENCIA_MEDIA, y =APROBACIÓN_MEDIA)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "Aprobación media vs repitencia media (x)", 
       x = "..", y = "..") +
  theme_bw()

#reprobación primaria vs deserción secundaria
ggplot(edu_municipal, aes(x = DESERCIÓN_SECUNDARIA, y =REPROBACIÓN_PRIMARIA)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "reprobación primaria vs deserción secundaria (x)", 
       x = "..", y = "..") +
  theme_bw()



#Relaciones a lo largo del tiempo
ggplot(mean_year, aes(x = AÑO, y =COBERTURA_BRUTA_MEDIA)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "cobertura bruta por año por año", 
       x = "..", y = "..") +
  theme_bw()

#Relaciones a lo largo del tiempo
ggplot(mean_year, aes(x = AÑO, y =COBERTURA_NETA_MEDIA)) +
  geom_point(alpha = 0.4) +
  geom_smooth(method = "lm", se = FALSE, color = "darkblue") +
  labs(title = "cobertura neta por año", 
       x = "..", y = "..") +
  theme_bw()

#2. estimación modelo----
#tasa aprobación ~  +tamaño promedio grupo + sedes conectadas internet + repitencia media 
# + dummies pentagono oro

modelo1 <- APROBACIÓN_MEDIA ~ TAMAÑO_PROMEDIO_DE_GRUPO + SEDES_CONECTADAS_A_INTERNET + REPITENCIA_PRIMARIA + REPITENCIA_SECUNDARIA

pooled_modelo1 <- plm(modelo1, data = panel.edu_municipal, model = "pooling")
fixed_modelo1  <- plm(modelo1, data = panel.edu_municipal, model = "within", effect = "individual")
random_modelo1 <- plm(modelo1, data = panel.edu_municipal, model = "random", random.method = "walhus")
FD_modelo1 <- plm(modelo1, data = edu_municipal, index = c("CÓDIGO_MUNICIPIO", "AÑO"), model = "fd")

summary(pooled_modelo1)
summary(fixed_modelo1)
summary(random_modelo1)
summary(FD_modelo1)

#breusch ~ pagan
print(plmtest(pooled_modelo1, effect = "individual", type = "bp"))

#Hausman
print(phtest(fixed_modelo1, random_modelo1))


# 6.4. Wooldridge, como en la monitoría. Se usa el objeto de PD ya estimado.
# h0 = "fe": H0 = sin correlación serial en los errores originales.
# h0 = "fd": H0 = sin correlación serial en los errores diferenciados.
# Si solo se rechaza la segunda, los resultados favorecen EF frente a PD.
# Si se rechazan ambas, la prueba no decide cuál es más eficiente.
print(pwfdtest(FD_modelo1, h0 = "fe"))
print(pwfdtest(FD_modelo1, h0 = "fd"))

#no decide la prueba


