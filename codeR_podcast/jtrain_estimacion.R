#importar librerias


#~~~~~~~~~~~~~~~~~~~~~~~~~#
#### 2. Ejemplo Jtrain ####
#~~~~~~~~~~~~~~~~~~~~~~~~~#

# En este ejercicio se utiliza la base de datos JTRAIN.RAW para determinar el 
# efecto del subsidio a la capacitación laboral en las horas de capacitación por 
# empleado. 

# El modelo  básico para los tres años es: 
# hrsemp~ Bo + S1d88 + S2d89+ B1grant + B2grant_1 + B3lemploy + ai + uit

# Base de datos
jtrain = read_dta("http://fmwww.bc.edu/ec-p/data/wooldridge/jtrain.dta")  

data ("jtrain")
jtrain <- jtrain


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
##### 2.1. Conversión a Data Panel ####
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

panel.jtrain = pdata.frame(jtrain, index = c("fcode","year"))

#Analizamos las caracteristicas principales.

View(jtrain)
pdim(panel.jtrain) 
pvar(panel.jtrain)

# Creamos la dummy para cada uno de los años
years = factor(panel.jtrain$year)  



# Modelo MCO Pooled
Pool.jtrain = plm(hrsemp~grant + grant_1 + lemploy,
                  data=panel.jtrain, model="pooling")

#(MCO Combinados + Time effect + Individual effects)
Pool.E1 =plm(hrsemp~ grant + grant_1 + lemploy + factor(year)+factor(fcode),
            data=panel.jtrain, model="pooling")

Pool.E2= lm(hrsemp~ grant + grant_1 + lemploy + factor(year)+factor(fcode), 
             data = panel.jtrain)

stargazer(Pool.jtrain, Pool.E1, Pool.E2, 
          keep = c("grant", "gran_1", "lemploy","constant"),type = "text", 
          style = "AER")

# Al estimar MCOC incluyendo  efectos de tiempo e individuales se puede 
# realizar con el comando plm y lm y los resultados son equivalentes.


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
##### 2.3. Estimaciones por Efectos Aleatorios, Efectos fijos y PD ####
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

EF.jtrain = plm(hrsemp~years+ grant + grant_1 + lemploy,
                    data=panel.jtrain, model="within") 

PD.jtrain = plm(hrsemp~years+ grant + grant_1 + lemploy,
                data=panel.jtrain, model="fd")

EA.jtrain = plm(hrsemp~years+ grant + grant_1 + lemploy,
                data=panel.jtrain, model="random")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
##### 2.4. Resultados de Modelos ####
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

# Resultados
summary(EF.jtrain); summary(PD.jtrain); summary(EA.jtrain); summary(Pool.jtrain)

# Tabla en los resultados
stargazer(EF.jtrain,PD.jtrain,EA.jtrain, Pool.E1, type="text", 
          column.labels=c("Efectos Fijos", "Primeras Diferencias", 
                          "Efectos Aleatorios","Pooled"),keep.stat=c("n","rsq"))

# Tabla de Latex
stargazer(EF.jtrain,PD.jtrain,EA.jtrain, Pool.jtrain, type="latex", 
          column.labels=c("Efectos Fijos", "Primeras Diferencias", 
          "Efectos Aleatorios"),keep.stat=c("n","rsq"))
 
# Un modelo de variables binarias se realiza con el comando lm y lo unico que hay 
# que incluir dentro de las variables explicativas, son dummies relacionadas a 
# los individuo. Recuerde que incluir o no la constante afecta el número de dummies
# que se incluiran en el modelo para evitar multicolinealidad. 

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
##### 2.5. Ejercicio para ensayar ####
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

# QUEDA COMO EJERCICIO REALIZAR LAS PRUEBAS RESPECTIVAS PARA COMPARAR LOS MODELOS

# COMO LA RESPECTIVA VALIDACI?N DE SUPUESTOS Y SU RESPECTIVA CORRECCIÓN, CUANDO 
# SEA NECESARIO.

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#                                    FIN DEL CÓDIGO                                      #
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
