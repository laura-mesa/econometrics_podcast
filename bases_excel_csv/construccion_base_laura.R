# ============================================================
# Panel municipal Colombia 2011-2024
# ============================================================
# Ejecuta el script desde el proyecto que contiene la carpeta bases_excel_csv.
# Solo si faltan paquetes, ejecuta la línea siguiente sin el signo #.
# install.packages(c("readxl", "dplyr", "here"))
library(readxl)
library(dplyr)


# --- 1. Carpeta de trabajo ----------------------------------
# Ajusta esta ruta a tu carpeta con los archivos originales
library(here)

carpeta <- here("bases_excel_csv")

f_men <- here("bases_excel_csv", "colombia_men_educacion_municipal.csv")
f_vam <- here("bases_excel_csv", "anex-PIBDep-ValorAgreMuni-2011-2024p.xlsx")
f_dep <- here("bases_excel_csv", "anex-PIBDep-departamento-2025pr.xlsx")
f_pib <- here("bases_excel_csv", "anex-PIBDep-TotalDep-2025pr.xlsx")

# La copia enviada del anexo municipal incluye (2) al final del nombre.
if (!file.exists(f_vam)) {
  f_vam <- here("bases_excel_csv", "anex-PIBDep-ValorAgreMuni-2011-2024p(2).xlsx")
}
stopifnot(file.exists(f_men), file.exists(f_vam), file.exists(f_dep), file.exists(f_pib))

anios <- 2011:2024

# --- 2. Utilidades simples ----------------------------------
# Quitar tildes y normalizar texto
sin_tildes <- function(x) {
  chartr("ÁÉÍÓÚÜÑáéíóúüñ", "AEIOUUNaeiouun", enc2utf8(x))
}
normalizar <- function(x) gsub("[^a-z]", "", tolower(sin_tildes(x)))

# Convertir a número limpiando comas y espacios
a_numero <- function(x) {
  x <- trimws(as.character(x))
  x[x %in% c("", "NA")] <- NA
  as.numeric(gsub(",", "", x))
}

# Rellenar códigos con ceros a la izquierda
a_codigo <- function(x, ancho) {
  sprintf(paste0("%0", ancho, "d"), as.integer(trimws(x)))
}

# ============================================================
# 3. MEN: educación municipal
# ============================================================
men <- read.csv(f_men, fileEncoding = "UTF-8", colClasses = "character",
                check.names = FALSE, na.strings = c("", "NA"))

# Limpiar nombres de columnas
names(men) <- tolower(sin_tildes(names(men)))
names(men) <- gsub("^\ufeff", "", names(men))
names(men)[names(men) == "ano"] <- "anio"
names(men) <- sub("^codigo_", "cod_", names(men))

# Códigos y año
men$cod_municipio     <- a_codigo(men$cod_municipio, 5)
men$cod_departamento  <- a_codigo(men$cod_departamento, 2)
men$anio              <- as.integer(men$anio)

# Quitar total nacional (00000) y años fuera de rango
men <- men %>% filter(cod_municipio != "00000", anio %in% anios)

# Población con comas (Bogotá 2021)
men$poblacion_5_16 <- gsub(",", "", men$poblacion_5_16, fixed = TRUE)

# Convertir indicadores numéricos (todo menos identificadores)
ids <- c("cod_municipio", "anio", "municipio", "cod_departamento",
         "departamento", "cod_etc", "etc")
cols_num <- setdiff(names(men), ids)
men[cols_num] <- lapply(men[cols_num], a_numero)

# ============================================================
# 4. PIB total departamental (control)
# ============================================================
pib_raw <- read_excel(f_pib, sheet = "Cuadro 1", range = "A10:W44",
                      col_names = FALSE, col_types = "text")

# Fila 1 del rango = encabezados de años
encabezado <- as.character(unlist(pib_raw[1, ]))
pos_anios  <- match(as.character(anios), sub("(pr|p)$", "", encabezado))

# Filas 3 a 35 = departamentos
pib_dep <- pib_raw[3:35, ]
cod_dep_pib <- a_codigo(pib_dep[[1]], 2)

pib_largo <- do.call(rbind, lapply(seq_along(anios), function(j) {
  data.frame(
    cod_departamento = cod_dep_pib,
    anio             = anios[j],
    pib_control      = a_numero(pib_dep[[pos_anios[j]]])
  )
}))

# ============================================================
# 5. VAB departamental (corriente y volumen)
# ============================================================
# Busca los 33 bloques "Valor agregado bruto" en una hoja
extraer_vab <- function(hoja) {
  x <- read_excel(f_dep, sheet = hoja, range = "A1:X990",
                  col_names = FALSE, col_types = "text")
  x <- as.data.frame(x)
  
  # Filas donde la columna 3 dice "valor agregado bruto"
  filas <- which(normalizar(x[[3]]) == "valoragregadobruto")
  
  resultados <- lapply(filas, function(i) {
    # Nombre del departamento está 18 filas arriba, columna 1
    titulo <- x[[1]][i - 18]
    nombre <- normalizar(sub(":.*", "", strsplit(titulo, "\n")[[1]][1]))
    cod    <- cod_dep_pib[match(nombre, normalizar(pib_dep[[2]]))]
    
    # Encabezado de años está 13 filas arriba
    encab <- as.character(unlist(x[i - 13, ]))
    pos   <- match(as.character(anios), sub("(pr|p)$", "", encab))
    
    data.frame(
      cod_departamento = cod,
      anio             = anios,
      vab              = a_numero(unlist(x[i, pos])),
      pib              = a_numero(unlist(x[i + 2, pos]))
    )
  })
  do.call(rbind, resultados)
}

vab_corriente <- extraer_vab("Cuadro 1")
vab_volumen   <- extraer_vab("Cuadro 2")

# Unir corriente + volumen + control
departamentos <- vab_corriente %>%
  rename(vab_nominal = vab, pib_nominal = pib) %>%
  left_join(
    vab_volumen %>% rename(vab_volumen = vab, pib_volumen = pib),
    by = c("cod_departamento", "anio")
  ) %>%
  left_join(pib_largo, by = c("cod_departamento", "anio")) %>%
  mutate(deflactor_vab_dep = 100 * vab_nominal / vab_volumen)

# Verificación simple
stopifnot(
  nrow(departamentos) == 33 * length(anios),
  all(abs(departamentos$pib_nominal - departamentos$pib_control) < 1e-4),
  all(abs(departamentos$deflactor_vab_dep[departamentos$anio == 2015] - 100) < 1e-6)
)

# ============================================================
# 6. VAB municipal 
# ============================================================
vam_raw <- read_excel(f_vam, sheet = "Cuadro 1", range = "A11:R1134",
                      col_names = FALSE, col_types = "text")
vam_raw <- as.data.frame(vam_raw)

# Encabezado de años en fila 1
encab <- as.character(unlist(vam_raw[1, ]))
pos_anios <- match(as.character(anios), sub("(pr|p)$", "", encab))

# Filas con código municipal de 4-5 dígitos
filas <- which(grepl("^[0-9]{4,5}$", vam_raw[[1]]))
cod_m <- a_codigo(vam_raw[[1]][filas], 5)
cod_d <- a_codigo(vam_raw[[3]][filas], 2)

vam <- do.call(rbind, lapply(seq_along(anios), function(j) {
  data.frame(
    cod_municipio     = cod_m,
    cod_departamento  = cod_d,
    anio              = anios[j],
    vam_nominal       = a_numero(vam_raw[[pos_anios[j]]][filas])
  )
}))

# Verificar suma municipal = VAB departamental
sumas_mun <- vam %>%
  group_by(cod_departamento, anio) %>%
  summarise(vam_nominal_mun = sum(vam_nominal), .groups = "drop")

revision <- departamentos %>%
  left_join(sumas_mun, by = c("cod_departamento", "anio"))

stopifnot(max(abs(revision$vab_nominal - revision$vam_nominal_mun)) < 1e-4)

# Agregar deflactor al VAM municipal
vam <- vam %>%
  left_join(departamentos %>% dplyr::select(cod_departamento, anio, deflactor_vab_dep),
            by = c("cod_departamento", "anio"))

# ============================================================
# 7. Cruce MEN + VAM
# ============================================================
panel <- men %>%
  full_join(vam, by = c("cod_municipio", "cod_departamento", "anio")) %>%
  filter(vam_nominal > 0) %>%                # quita ceros / sin match
  arrange(cod_municipio, anio)

# VAM ajustado y log
panel <- panel %>%
  mutate(
    vam_ajustado    = 100 * vam_nominal / deflactor_vab_dep,
    ln_vam_ajustado = log(vam_ajustado)
  )

# ============================================================
# 8. Rezagos y crecimientos
# ============================================================
# Solo si la fila anterior es del mismo municipio y del año anterior
panel <- panel %>%
  group_by(cod_municipio) %>%
  arrange(anio, .by_group = TRUE) %>%
  mutate(
    # dplyr::lag toma la fila previa. Verificamos que sea el año anterior.
    consecutivo = anio == dplyr::lag(anio) + 1,
    ln_vam_lag = if_else(consecutivo, dplyr::lag(ln_vam_ajustado), NA_real_),
    
    # Crecimiento en % (100 * diff log)
    crecimiento_log_100 = 100 * (ln_vam_ajustado - ln_vam_lag),
    
    # Crecimiento % simple
    vam_lag = if_else(consecutivo, dplyr::lag(vam_ajustado), NA_real_),
    crecimiento_pct = 100 * (vam_ajustado / vam_lag - 1),
    
    # Rezagos de reprobación/repitencia (si existen)
    across(
      any_of(c("reprobacion_secundaria", "reprobacion_media",
               "repitencia_secundaria", "repitencia_media")),
      ~ if_else(consecutivo, dplyr::lag(.x), NA_real_),
      .names = "{.col}_lag1"
    )
  ) %>%
  ungroup() %>%
  dplyr::select(-consecutivo)

# 9A. Corregir la población ANTES de crear las submuestras.
print(head(panel[, c("cod_municipio", "municipio", "anio", "desercion_media")]))

# Cada municipio debe aparecer una sola vez por año.
stopifnot(!anyDuplicated(panel[c("cod_municipio", "anio")]))

# En el CSV de este proyecto varios conteos de 2021 quedaron divididos por 1000.
# Ejemplo: el CSV dice 379.616 para Medellín y el conteo correcto es 379616.
# En tres casos se perdieron los ceros finales: 2, 1 y 13 representan miles.
# Se verificaron con 2020 y 2022. La corrección solo se aplica a esta base.
panel$poblacion <- panel$poblacion_5_16
fraccion   <- panel$poblacion != round(panel$poblacion)
tres_casos <- panel$cod_municipio %in% c("17272", "68147", "70713") & panel$poblacion < 100
corregir   <- which(panel$anio == 2021 & (fraccion | tres_casos))
panel$poblacion[corregir] <- round(panel$poblacion[corregir] * 1000)
print(length(corregir))  # 928 en el CSV recibido

# Control con la fila NACIONAL de 2021 del archivo original del MEN.
stopifnot(sum(panel$poblacion[panel$anio == 2021]) == 9548263)

# 9B. Muestras de estimación. Ahora también incluyen la población corregida.
panel <- panel %>%
  mutate(
    muestra_secundaria = as.integer(!is.na(crecimiento_log_100) & !is.na(desercion_secundaria)),
    muestra_media      = as.integer(!is.na(crecimiento_log_100) & !is.na(desercion_media)),
    muestra_comun      = as.integer(muestra_secundaria == 1 & muestra_media == 1)
  )

secundaria <- panel %>% filter(muestra_secundaria == 1)
media      <- panel %>% filter(muestra_media == 1)
comparacion<- panel %>% filter(muestra_comun == 1)


# 9C. Reservar solo las variables que necesita la ecuación de educación media.
# No aplicamos na.omit al panel completo.
datos <- media %>%
  dplyr::select(cod_municipio, anio, desercion_media, crecimiento_log_100,
                poblacion, reprobacion_media_lag1)

cat("Panel completo:", nrow(panel), "\n")                    # 15704
cat("Muestra de media sin limpiar:", nrow(datos), "\n")     # 14057
print(colSums(is.na(datos)))   # 102 en reprobacion_media_lag1
datos <- na.omit(datos)
datos <- datos[order(datos$cod_municipio, datos$anio), ]
stopifnot(all(datos$poblacion > 0))
datos$ln_pob <- log(datos$poblacion)
cat("Muestra final para la ecuación:", nrow(datos), "\n")    # 13955
cat("Códigos municipales:", n_distinct(datos$cod_municipio), "\n")  # 1122

# 10. Exportar solo la muestra de educación media lista para la estimación.
# Los demás objetos se conservan en memoria. No se eliminan archivos previos.
destino <- file.path(carpeta, "datos_media_2012_2024.csv")
write.csv(datos, destino, row.names = FALSE, na = "", fileEncoding = "UTF-8")
