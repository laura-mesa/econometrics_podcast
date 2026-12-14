# =====================================================================
# build_empleo_formal_municipal.R
# Panel municipio x año de EMPLEO FORMAL en Colombia (cotizantes PILA)
#
# Salida: bases_excel_csv/colombia_empleo_formal_municipal.csv (UTF-8)
# Columnas (10): AÑO, CÓDIGO_MUNICIPIO, MUNICIPIO, CÓDIGO_DEPARTAMENTO,
#   DEPARTAMENTO, COTIZANTES, COTIZANTES_HOMBRES, COTIZANTES_MUJERES,
#   POBLACION_TOTAL, PET
# Llaves de cruce con el panel MEN: CÓDIGO_MUNICIPIO (texto, 5 dígitos)
# y AÑO. Las tasas no se guardan; se recalculan como 100*COTIZANTES/PET.
#
# Fuentes (descarga automática):
#  1. Numerador: TerriData (DNP), dimensión 16 "Mercado laboral",
#     indicador "Trabajadores cotizantes al sistema general de seguridad
#     social (promedio mensual)", fuente original FILCO - MinTrabajo
#     (PILA). TerriData solo publica 2009-2016 a nivel municipal.
#     https://terridata.dnp.gov.co/shared-assets/docs/descargas/txt/dimensiones/TerriData_Dim16.txt.zip
#  2. Denominadores y nombres DIVIPOLA: DANE, proyecciones municipales
#     por área, sexo y edad simple, base CNPV 2018 (versión post-COVID):
#     2005-2017: DCD-area-sexo-edad-proypoblacion-Mun-2005-2017_VP.xlsx
#     2018-2042: PPED-AreaSexoEdadMun-2018-2042_VP.xlsx
#     https://www.dane.gov.co/index.php/estadisticas-por-tema/demografia-y-poblacion/proyecciones-de-poblacion
#     Los xlsx son enormes (hoja de ~1 GB sin comprimir), así que se leen
#     en streaming con codeR_podcast/xlsx_stream_to_csv.py (Python 3,
#     solo librería estándar), que deja solo las filas de área "Total".
#
# Si en el futuro aparecen cotizantes municipales posteriores a 2016 con
# la misma definición, basta agregarlos a `cot` (sección 1): la población
# se toma del archivo DANE que corresponda a cada año.
#
# Uso (desde la raíz del repositorio econometrics_podcast):
#   Rscript codeR_podcast/build_empleo_formal_municipal.R
# Paquetes: data.table. Requiere python3 en el PATH.
# =====================================================================

suppressPackageStartupMessages(library(data.table))

out_csv   <- "bases_excel_csv/colombia_empleo_formal_municipal.csv"
men_csv   <- "bases_excel_csv/colombia_men_educacion_municipal.csv"
streamer  <- "codeR_podcast/xlsx_stream_to_csv.py"
cache_dir <- Sys.getenv("EMPLEO_CACHE", file.path(tempdir(), "empleo_formal_raw"))
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

url_td   <- "https://terridata.dnp.gov.co/shared-assets/docs/descargas/txt/dimensiones/TerriData_Dim16.txt.zip"
url_dane <- "https://www.dane.gov.co/files/censo2018/proyecciones-de-poblacion/Municipal/"
xls_dcd  <- "DCD-area-sexo-edad-proypoblacion-Mun-2005-2017_VP.xlsx"   # hoja: sheet1
xls_pped <- "PPED-AreaSexoEdadMun-2018-2042_VP.xlsx"                   # hoja: sheet3

get_file <- function(url, dest) {
  if (!file.exists(dest)) {
    options(timeout = 1800)
    download.file(url, dest, mode = "wb", quiet = TRUE,
                  headers = c("User-Agent" = "Mozilla/5.0"))
  }
  dest
}

# ---------------------------------------------------------------- 1. TerriData
zip_td <- get_file(url_td, file.path(cache_dir, "TerriData_Dim16.txt.zip"))
txt_td <- unzip(zip_td, exdir = cache_dir)[1]
td <- fread(txt_td, sep = "|", encoding = "UTF-8", colClasses = "character")
setnames(td, c("cod_dep", "dep", "cod_ent", "ent", "dim", "subcat", "indicador",
               "valor", "cualitativo", "anio", "mes", "fuente", "unidad"))
num_es <- function(x) as.numeric(gsub(",", ".", gsub(".", "", x, fixed = TRUE), fixed = TRUE))
td[, valor := num_es(valor)]

ind <- c(COTIZANTES         = "Trabajadores cotizantes al sistema general de seguridad social (promedio mensual)",
         COTIZANTES_HOMBRES = "Trabajadores cotizantes - Hombres",
         COTIZANTES_MUJERES = "Trabajadores cotizantes - Mujeres")
td <- td[indicador %in% ind & anio %in% as.character(2009:2016)]
td[, var := names(ind)[match(indicador, ind)]]

# San Andrés (88001) no aparece en TerriData: total depto 88 menos
# Providencia (88564). Solo el total; por sexo queda NA porque los
# subtotales por sexo del departamento no cuadran con el municipio.
sa <- dcast(td[var == "COTIZANTES" & cod_ent %in% c("88000", "88564")],
            anio ~ cod_ent, value.var = "valor", fun.aggregate = function(v) v[1])
sa <- sa[, .(cod_ent = "88001", anio, var = "COTIZANTES", valor = `88000` - `88564`)]

# solo municipios: fuera Colombia (01001) y totales departamentales (xx000)
cot <- td[!grepl("000$", cod_ent) & cod_ent != "01001", .(cod_ent, anio, var, valor)]
cot <- rbind(cot, sa)
stopifnot(!anyDuplicated(cot[, .(cod_ent, anio, var)]))
cot <- dcast(cot, cod_ent + anio ~ var, value.var = "valor")
cot[, anio := as.integer(anio)]

# ---------------------------------------------------------------- 2. DANE
stream_total <- function(xlsx, sheet) {
  out <- file.path(cache_dir, sub("\\.xlsx$", "_total.csv", basename(xlsx)))
  if (!file.exists(out)) {
    st <- system2("python3", c("-I", streamer, shQuote(xlsx), sheet, shQuote(out),
                               shQuote("ÁREA GEOGRÁFICA"), "Total"))
    if (st != 0) stop("Falló la lectura en streaming de ", xlsx)
  }
  out
}

# 2005-2017: una fila de encabezados (DP, DPNOM, DPMP, MPIO, AÑO, ..., Total_0..Total_85 y más, Total General)
f1 <- stream_total(get_file(paste0(url_dane, xls_dcd), file.path(cache_dir, xls_dcd)), "sheet1")
p1 <- fread(f1, colClasses = "character", encoding = "UTF-8")[`ÁREA GEOGRÁFICA` == "Total"]
ed1 <- grep("^Total_", names(p1), value = TRUE)
pet1 <- ed1[as.integer(sub("^Total_([0-9]+).*$", "\\1", ed1)) >= 15]
p1 <- p1[, .(cod_ent = MPIO, anio = as.integer(`AÑO`),
             POBLACION_TOTAL = as.numeric(`Total General`),
             PET = rowSums(sapply(.SD, as.numeric))), .SDcols = pet1]

# 2018-2042: dos filas de encabezado; la segunda trae "Total 15 años", ...
f2 <- stream_total(get_file(paste0(url_dane, xls_pped), file.path(cache_dir, xls_pped)), "sheet3")
hdr <- read.csv(text = readLines(f2, n = 2, encoding = "UTF-8"), header = FALSE,
                colClasses = "character", check.names = FALSE, encoding = "UTF-8")
h1 <- trimws(unlist(hdr[1, ])); h2 <- unlist(hdr[2, ])
nm <- ifelse(seq_along(h1) <= 6, h1, trimws(gsub("\\s+", " ", h2)))
p2 <- fread(f2, skip = 2, header = FALSE, colClasses = "character", encoding = "UTF-8")
setnames(p2, make.unique(nm[seq_len(ncol(p2))]))
p2 <- p2[`ÁREA GEOGRÁFICA` == "Total"]
ed2 <- grep("^Total [0-9]+ años?", names(p2), value = TRUE)
pet2 <- ed2[as.integer(sub("^Total ([0-9]+).*$", "\\1", ed2)) >= 15]
div <- unique(p2[, .(cod_ent = MPIO, MUNICIPIO = DPMP, cod_dep = DP, DEPARTAMENTO = DPNOM)])
p2 <- p2[, .(cod_ent = MPIO, anio = as.integer(`AÑO`),
             POBLACION_TOTAL = as.numeric(Total),
             PET = rowSums(sapply(.SD, as.numeric))), .SDcols = pet2]

pob <- rbind(p1[anio <= 2017], p2[anio >= 2018])
stopifnot(!anyDuplicated(pob[, .(cod_ent, anio)]), !anyDuplicated(div$cod_ent))

# ---------------------------------------------------------------- 3. Panel
panel <- merge(cot, pob, by = c("cod_ent", "anio"), all.x = TRUE)
panel <- merge(panel, div, by = "cod_ent", all.x = TRUE)   # nombres DIVIPOLA (DANE)
stopifnot(!anyNA(panel$MUNICIPIO), nchar(panel$cod_ent) == 5)

int <- function(x) as.integer(round(x))   # conteos enteros; NA se conserva
out <- panel[, .(
  `AÑO` = anio, `CÓDIGO_MUNICIPIO` = cod_ent, MUNICIPIO,
  `CÓDIGO_DEPARTAMENTO` = substr(cod_ent, 1, 2), DEPARTAMENTO,
  COTIZANTES = int(COTIZANTES),
  COTIZANTES_HOMBRES = int(COTIZANTES_HOMBRES),
  COTIZANTES_MUJERES = int(COTIZANTES_MUJERES),
  POBLACION_TOTAL = int(POBLACION_TOTAL), PET = int(PET))]
stopifnot(!anyDuplicated(out[, .(`CÓDIGO_MUNICIPIO`, `AÑO`)]))
setorder(out, `CÓDIGO_MUNICIPIO`, `AÑO`)
fwrite(out, out_csv, bom = FALSE, na = "")   # NA = celda vacía

# ---------------------------------------------------------------- 4. Chequeos
cat("Filas:", nrow(out), "\n")
print(out[, .(municipios = uniqueN(`CÓDIGO_MUNICIPIO`),
              con_cotizantes = sum(!is.na(COTIZANTES)),
              con_sexo = sum(!is.na(COTIZANTES_HOMBRES)),
              con_poblacion = sum(!is.na(POBLACION_TOTAL))), by = `AÑO`])
cat("Municipios con algún NA:\n")
print(out[!complete.cases(out), .(anios_con_NA = .N), by = .(`CÓDIGO_MUNICIPIO`, MUNICIPIO)])
if (file.exists(men_csv)) {
  men <- fread(men_csv, select = c("AÑO", "CÓDIGO_MUNICIPIO"),
               colClasses = list(character = "CÓDIGO_MUNICIPIO"))
  men <- unique(men[nchar(`CÓDIGO_MUNICIPIO`) == 5])
  comunes <- intersect(men$`AÑO`, out$`AÑO`)
  m <- merge(out[, .(`AÑO`, `CÓDIGO_MUNICIPIO`)], men, by = c("AÑO", "CÓDIGO_MUNICIPIO"))
  cat("Cruce con MEN en años", paste(range(comunes), collapse = "-"), ":", nrow(m), "de",
      nrow(men[`AÑO` %in% comunes]), "pares MEN y", nrow(out[`AÑO` %in% comunes]), "pares empleo\n")
}
