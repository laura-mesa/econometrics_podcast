-- datos_summary_empleo_formal.sql
-- Catalog entry (MariaDB) for the municipal formal-employment panel.
-- Same layout as datos_summary.sql: one row per promising panel database.
-- Load with:  mariadb -u <user> -p <database> < datos_summary_empleo_formal.sql

CREATE TABLE IF NOT EXISTS datos_summary (
  id              INT AUTO_INCREMENT PRIMARY KEY,
  nombre_base     VARCHAR(150) NOT NULL UNIQUE,
  tema            VARCHAR(500),
  unidad          VARCHAR(200),
  periodo_inicio  SMALLINT,
  periodo_fin     SMALLINT,
  n_unidades      INT,
  n_filas         INT,
  variables       TEXT,
  fuente          TEXT,
  metodologia     TEXT,
  advertencias    TEXT,
  archivo_csv     VARCHAR(300),
  actualizado     DATE
) CHARACTER SET utf8mb4 COLLATE utf8mb4_unicode_ci;

REPLACE INTO datos_summary
  (nombre_base, tema, unidad, periodo_inicio, periodo_fin, n_unidades, n_filas,
   variables, fuente, metodologia, advertencias, archivo_csv, actualizado)
VALUES (
  'colombia_empleo_formal_municipal',
  'Empleo formal en Colombia: trabajadores cotizantes al sistema de seguridad social (PILA) por municipio, con población total y PET (15+)',
  'Municipio x año (DIVIPOLA 5 dígitos)',
  2009, 2016, 1103, 8824,
  'AÑO, CÓDIGO_MUNICIPIO, MUNICIPIO, CÓDIGO_DEPARTAMENTO, DEPARTAMENTO, COTIZANTES, COTIZANTES_HOMBRES, COTIZANTES_MUJERES, POBLACION_TOTAL, PET',
  'Cotizantes: FILCO-MinTrabajo (PILA) vía TerriData-DNP, Dim16 Mercado laboral (https://terridata.dnp.gov.co). Población y PET: DANE proyecciones municipales por área, sexo y edad, base CNPV 2018 (https://www.dane.gov.co/index.php/estadisticas-por-tema/demografia-y-poblacion/proyecciones-de-poblacion)',
  'COTIZANTES = promedio anual de cotizantes mensuales PILA asignados al municipio, redondeado a entero. Solo filas municipales (sin total nacional ni totales departamentales). San Andrés 88001 = depto 88 menos Providencia. Población y PET del área Total del DANE; PET = edades 15 a 85+. Nombres DIVIPOLA del DANE. Tasa recalculable: 100*COTIZANTES/PET. Cruza con colombia_men_educacion_municipal en 2011-2016 (6.618 de 6.732 pares MEN).',
  'PILA asigna al municipio del aportante, no de residencia (tasas infladas en capitales y sedes de empresas). Outlier Agua de Dios 25001 (tasa > 450 %). Caída de nivel en 2016 (usar efectos fijos de año). Sin datos municipales comparables después de 2016 (FILCO 503, TerriData solo 2009-2016). NA en Barrancominas 94343 y en San Andrés por sexo.',
  'bases_excel_csv/colombia_empleo_formal_municipal.csv',
  '2026-12-13'
);
