# =====================================================================
# Construcción de la base panel: empleo formal, SGP y deserción
# Modelo de referencia: COTIZANTES ~ PET + DESERCIÓN_MEDIA + crecimiento + sgp
#
# Entradas (bases_excel_csv/):
#   colombia_empleo_formal_municipal.csv   empleo formal PILA   2009-2016
#   colombia_men_educacion_municipal.csv   educación MEN        2011-2024
#   panel_reprobacion.csv                  SGP y crecimiento    2012-2024
# Resultado (en memoria, no se escriben archivos):
#   base_final    base panel final (data frame)
#   base_final_p  la misma base como pdata.frame para plm
#   diccionario   descripción de columnas (ver con View(diccionario))
#
# Pasos: 0 paquetes y rutas | 1 lectura | 2 unión | 3 transformaciones
#        4 nombres armonizados | 5 verificación
# =====================================================================


#0 paquetes y rutas ----
library(tidyverse)
library(plm)

ruta <- if (dir.exists("bases_excel_csv")) "bases_excel_csv" else "../bases_excel_csv"

leer <- function(archivo, ...) {
  read_csv(file.path(ruta, archivo), locale = locale(encoding = "UTF-8"),
           show_col_types = FALSE, progress = FALSE, ...)
}
sin_duplicados <- function(df, nombre) {
  n <- df %>% count(AÑO, CÓDIGO_MUNICIPIO) %>% filter(n > 1) %>% nrow()
  if (n > 0) stop(nombre, ": hay ", n, " pares (CÓDIGO_MUNICIPIO, AÑO) duplicados")
  df
}


#1 lectura de las 3 bases ----
# Los códigos se leen como texto (5 dígitos con ceros a la izquierda).

# 1.1 Empleo formal (cotizantes PILA; población y PET del DANE)
empleo_raw <- leer("colombia_empleo_formal_municipal.csv",
                   col_types = cols(CÓDIGO_MUNICIPIO = col_character(),
                                    CÓDIGO_DEPARTAMENTO = col_character()))
empleo <- empleo_raw %>%
  transmute(AÑO = as.integer(AÑO),
            CÓDIGO_MUNICIPIO = str_pad(CÓDIGO_MUNICIPIO, 5, pad = "0"),
            POBLACION_TOTAL, COTIZANTES, PET) %>%
  sin_duplicados("empleo")

# 1.2 Educación (MEN)
vars_men <- c("POBLACIÓN_5_16", "TASA_MATRICULACIÓN_5_16", "COBERTURA_NETA",
              "COBERTURA_NETA_MEDIA", "COBERTURA_BRUTA", "COBERTURA_BRUTA_MEDIA",
              "TAMAÑO_PROMEDIO_DE_GRUPO", "SEDES_CONECTADAS_A_INTERNET",
              "DESERCIÓN", "DESERCIÓN_TRANSICIÓN", "DESERCIÓN_PRIMARIA",
              "DESERCIÓN_SECUNDARIA", "DESERCIÓN_MEDIA", "REPITENCIA",
              "REPITENCIA_MEDIA")
men_raw <- leer("colombia_men_educacion_municipal.csv",
                col_types = cols(CÓDIGO_MUNICIPIO = col_character(),
                                 CÓDIGO_DEPARTAMENTO = col_character(),
                                 POBLACIÓN_5_16 = col_character())) %>%
  # Bogotá 2021 trae POBLACIÓN_5_16 = "1,174,274" (con separador de miles)
  mutate(POBLACIÓN_5_16 = parse_number(POBLACIÓN_5_16),
         AÑO = as.integer(AÑO),
         CÓDIGO_MUNICIPIO = str_pad(CÓDIGO_MUNICIPIO, 5, pad = "0")) %>%
  filter(!is.na(CÓDIGO_MUNICIPIO), !str_detect(CÓDIGO_MUNICIPIO, "000$"))  # sin totales
men <- men_raw %>%
  select(AÑO, CÓDIGO_MUNICIPIO, all_of(vars_men)) %>%
  sin_duplicados("MEN")

# 1.3 Panel reprobación (SGP y crecimiento)
repro <- leer("panel_reprobacion.csv",
              col_types = cols(cod_municipio = col_character())) %>%
  transmute(AÑO = as.integer(anio),
            CÓDIGO_MUNICIPIO = str_pad(cod_municipio, 5, pad = "0"),
            sgp_cop = as.numeric(sgp_cop), sgp_pc, ln_sgp, crecimiento) %>%
  sin_duplicados("reprobación")


#2 unión por (AÑO, CÓDIGO_MUNICIPIO) ----
# full_join: cada variable conserva su periodo original y queda NA en los
# años sin dato. Nombres: un solo diccionario por código (DIVIPOLA del DANE
# de la base de empleo; si el municipio no está allí, el nombre más
# reciente de la base MEN).
dic_dane <- empleo_raw %>% distinct(CÓDIGO_MUNICIPIO, MUNICIPIO, DEPARTAMENTO)
dic_dep  <- empleo_raw %>% distinct(CÓDIGO_DEPARTAMENTO, DEPARTAMENTO_DANE = DEPARTAMENTO)
dic_men  <- men_raw %>%
  arrange(desc(AÑO)) %>%
  distinct(CÓDIGO_MUNICIPIO, .keep_all = TRUE) %>%
  select(CÓDIGO_MUNICIPIO, MUNICIPIO_MEN = MUNICIPIO, DEPARTAMENTO_MEN = DEPARTAMENTO)

panel <- empleo %>%
  full_join(men,   by = c("AÑO", "CÓDIGO_MUNICIPIO")) %>%
  full_join(repro, by = c("AÑO", "CÓDIGO_MUNICIPIO")) %>%
  mutate(CÓDIGO_DEPARTAMENTO = substr(CÓDIGO_MUNICIPIO, 1, 2)) %>%
  left_join(dic_dane, by = "CÓDIGO_MUNICIPIO") %>%
  left_join(dic_men,  by = "CÓDIGO_MUNICIPIO") %>%
  left_join(dic_dep,  by = "CÓDIGO_DEPARTAMENTO") %>%
  mutate(MUNICIPIO    = coalesce(MUNICIPIO, MUNICIPIO_MEN),
         DEPARTAMENTO = coalesce(DEPARTAMENTO, DEPARTAMENTO_DANE, DEPARTAMENTO_MEN))


#3 transformaciones ----
# Criterio (asimetría calculada sobre la base unida, antes -> después):
#   conteos y pesos con asimetría > 1: ln_ = log(x); si hay ceros, ln1p_ = log(1 + x)
#   tasas en %: solo si la asimetría es extrema (> 3)
#   no se transforman: deserción total y repitencia (asimetría 1.2-2.8),
#   coberturas, tamaño de grupo y sedes (< 1), crecimiento (tiene negativos)
#   sgp_pc ya trae su log (ln_sgp en panel_reprobacion)
panel <- panel %>%
  mutate(
    # tasa de empleo formal: cotizantes por cada 100 personas de la PET
    TASA_FORMAL_PET      = 100 * COTIZANTES / PET,
    ln_POBLACION_TOTAL   = log(POBLACION_TOTAL),     # asimetría 23.7 -> 0.9
    ln_PET               = log(PET),                 # 23.9 -> 1.0
    ln1p_COTIZANTES      = log1p(COTIZANTES),        # 25.8 -> 1.1 (24 ceros)
    ln1p_TASA_FORMAL_PET = log1p(TASA_FORMAL_PET),   # 25.4 -> 1.0 (24 ceros)
    ln_POBLACIÓN_5_16    = log(POBLACIÓN_5_16),      # 23.7 -> -1.7
    ln1p_DESERCIÓN_MEDIA = log1p(DESERCIÓN_MEDIA),   # 5.9 -> -0.1 (787 ceros)
    ln_sgp_cop           = log(sgp_cop))             # 15.8 -> 0.3


#4 nombres armonizados y orden de columnas ----
# minúsculas, snake_case, sin tildes ni ñ; cada log al lado de su variable.
# ln_ = log(x); ln1p_ = log(1 + x). ln_sgp pasa a ln_sgp_pc (es log de sgp_pc).
nombres_finales <- c(
  # identificadores
  anio = "AÑO", cod_municipio = "CÓDIGO_MUNICIPIO", municipio = "MUNICIPIO",
  cod_departamento = "CÓDIGO_DEPARTAMENTO", departamento = "DEPARTAMENTO",
  # empleo formal (2009-2016)
  poblacion_total = "POBLACION_TOTAL", ln_poblacion_total = "ln_POBLACION_TOTAL",
  pet = "PET", ln_pet = "ln_PET",
  cotizantes = "COTIZANTES", ln1p_cotizantes = "ln1p_COTIZANTES",
  tasa_formal_pet = "TASA_FORMAL_PET", ln1p_tasa_formal_pet = "ln1p_TASA_FORMAL_PET",
  # educación MEN (2011-2024)
  poblacion_5_16 = "POBLACIÓN_5_16", ln_poblacion_5_16 = "ln_POBLACIÓN_5_16",
  tasa_matriculacion_5_16 = "TASA_MATRICULACIÓN_5_16",
  cobertura_neta = "COBERTURA_NETA", cobertura_neta_media = "COBERTURA_NETA_MEDIA",
  cobertura_bruta = "COBERTURA_BRUTA", cobertura_bruta_media = "COBERTURA_BRUTA_MEDIA",
  tamano_promedio_grupo = "TAMAÑO_PROMEDIO_DE_GRUPO",
  sedes_conectadas_internet = "SEDES_CONECTADAS_A_INTERNET",
  desercion = "DESERCIÓN", desercion_transicion = "DESERCIÓN_TRANSICIÓN",
  desercion_primaria = "DESERCIÓN_PRIMARIA", desercion_secundaria = "DESERCIÓN_SECUNDARIA",
  desercion_media = "DESERCIÓN_MEDIA", ln1p_desercion_media = "ln1p_DESERCIÓN_MEDIA",
  repitencia = "REPITENCIA", repitencia_media = "REPITENCIA_MEDIA",
  # SGP y crecimiento (2012-2024)
  sgp_cop = "sgp_cop", ln_sgp_cop = "ln_sgp_cop",
  sgp_pc = "sgp_pc", ln_sgp_pc = "ln_sgp",
  crecimiento = "crecimiento")

base_final <- panel %>%
  select(all_of(nombres_finales)) %>%
  mutate(across(where(is.numeric) & !c(anio), ~ round(.x, 4))) %>%
  arrange(cod_municipio, anio)


#5 verificación ----
stopifnot(!any(duplicated(base_final[c("cod_municipio", "anio")])),
          !anyNA(base_final$municipio), !anyNA(base_final$departamento),
          all(nchar(base_final$cod_municipio) == 5),
          all(grepl("^[a-z0-9_]+$", names(base_final))),
          isTRUE(all.equal(base_final$ln_sgp_pc, log(base_final$sgp_pc), tolerance = 1e-3)))

# diccionario: qué es cada columna, de dónde viene y qué años tiene dato
diccionario <- tibble(
  variable = names(nombres_finales),
  nombre_original = unname(nombres_finales),
  bloque = case_when(
    variable %in% c("anio", "cod_municipio", "municipio", "cod_departamento", "departamento") ~ "identificador",
    variable %in% c("poblacion_total", "ln_poblacion_total", "pet", "ln_pet", "cotizantes",
                    "ln1p_cotizantes", "tasa_formal_pet", "ln1p_tasa_formal_pet") ~ "empleo formal (PILA / DANE)",
    variable %in% c("sgp_cop", "ln_sgp_cop", "sgp_pc", "ln_sgp_pc", "crecimiento") ~ "SGP y crecimiento",
    TRUE ~ "educación (MEN)"),
  fuente = case_when(
    bloque == "empleo formal (PILA / DANE)" ~ "Cotizantes: FILCO-MinTrabajo (PILA) vía TerriData-DNP; población y PET: DANE proyecciones CNPV 2018",
    bloque == "educación (MEN)" ~ "Ministerio de Educación Nacional (colombia_men_educacion_municipal.csv)",
    bloque == "SGP y crecimiento" ~ "panel_reprobacion.csv (SGP educación, DNP)",
    TRUE ~ "DIVIPOLA - DANE"),
  descripcion = c(
    "Año", "Código DIVIPOLA del municipio (texto, 5 dígitos)", "Nombre del municipio (DIVIPOLA)",
    "Código DIVIPOLA del departamento (texto, 2 dígitos)", "Nombre del departamento (DIVIPOLA)",
    "Población total proyectada (personas)", "Log de la población total",
    "Población en edad de trabajar, 15 años o más (personas)", "Log de la PET",
    "Cotizantes PILA, promedio mensual del año (personas)", "Log de 1 + cotizantes",
    "Tasa de empleo formal: cotizantes por cada 100 personas de la PET (%)", "Log de 1 + tasa de empleo formal",
    "Población de 5 a 16 años (personas)", "Log de la población de 5 a 16 años",
    "Tasa de matriculación 5-16 años (%)", "Cobertura neta total (%)", "Cobertura neta en media (%)",
    "Cobertura bruta total (%)", "Cobertura bruta en media (%)", "Tamaño promedio de grupo (estudiantes)",
    "Sedes conectadas a internet (%)", "Deserción total (%)", "Deserción en transición (%)",
    "Deserción en primaria (%)", "Deserción en secundaria (%)", "Deserción en media (%)",
    "Log de 1 + deserción en media", "Repitencia total (%)", "Repitencia en media (%)",
    "SGP total (pesos corrientes)", "Log del SGP total", "SGP por persona (pesos)",
    "Log del SGP por persona (antes ln_sgp)", "Crecimiento (%), tal como viene en panel_reprobacion"),
  transformacion = case_when(
    startsWith(variable, "ln1p_") ~ paste0("log(1 + ", sub("^ln1p_", "", variable), ")"),
    startsWith(variable, "ln_")   ~ paste0("log(", sub("^ln_", "", variable), ")"),
    variable == "tasa_formal_pet" ~ "100 * cotizantes / pet",
    TRUE ~ "")) %>%
  rowwise() %>%
  mutate(n_datos = sum(!is.na(base_final[[variable]])),
         anios = paste(range(base_final$anio[!is.na(base_final[[variable]])]), collapse = "-")) %>%
  ungroup()

# panel listo para plm
base_final_p <- pdata.frame(as.data.frame(base_final), index = c("cod_municipio", "anio"))
pdim(base_final_p)
