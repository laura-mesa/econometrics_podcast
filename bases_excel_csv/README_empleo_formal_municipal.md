# Empleo formal municipal en Colombia (cotizantes PILA), 2009-2016

Archivo: `bases_excel_csv/colombia_empleo_formal_municipal.csv` (UTF-8, separado por comas, NA = celda vacía)
Script: `codeR_podcast/build_empleo_formal_municipal.R` (descarga las fuentes y reconstruye el CSV; usa `codeR_podcast/xlsx_stream_to_csv.py` para leer los xlsx del DANE)
Respaldo de la versión anterior (16 columnas, con tasas): `bases_excel_csv/colombia_empleo_formal_municipal_v1_backup.csv`
Catálogo SQL: `datos_summary_empleo_formal.sql`

## Resumen

| Campo | Valor |
|---|---|
| Tema | Empleo formal: trabajadores cotizantes al sistema de seguridad social (PILA) por municipio, con población total y PET |
| Unidad | Municipio (código DIVIPOLA de 5 dígitos, texto con ceros a la izquierda) |
| Periodo | 2009-2016 (8 años, anual) |
| Municipios | 1.103 por año (1.102 con cotizantes; Barrancominas sin dato) |
| Filas | 8.824, una por (CÓDIGO_MUNICIPIO, AÑO), sin duplicados; ordenadas por CÓDIGO_MUNICIPIO y AÑO |
| Cruce con el panel MEN | Años comunes 2011-2016; 6.618 de los 6.732 pares (municipio, año) del MEN cruzan (98,3 %), y los 6.618 pares de empleo de esos años cruzan todos. No cruzan las 19 áreas no municipalizadas de Amazonas, Guainía y Vaupés, que no tienen dato de cotizantes |
| Llaves | `AÑO`, `CÓDIGO_MUNICIPIO` (las mismas de `colombia_men_educacion_municipal.csv`) |

## Variables

| Columna | Tipo | Descripción |
|---|---|---|
| AÑO | entero | Año |
| CÓDIGO_MUNICIPIO | texto (5) | DIVIPOLA municipal |
| MUNICIPIO | texto | Nombre DIVIPOLA según el DANE (proyecciones CNPV 2018) |
| CÓDIGO_DEPARTAMENTO | texto (2) | DIVIPOLA departamental (= primeros 2 dígitos del municipio) |
| DEPARTAMENTO | texto | Nombre DIVIPOLA según el DANE |
| COTIZANTES | entero | Trabajadores cotizantes al sistema general de seguridad social, **promedio de los 12 meses del año**, redondeado a entero |
| COTIZANTES_HOMBRES, COTIZANTES_MUJERES | entero | Mismo indicador por sexo (no incluye "sin reporte de sexo", así que la suma puede ser menor que el total) |
| POBLACION_TOTAL | entero | Población total proyectada por el DANE (base CNPV 2018), área Total |
| PET | entero | Población de 15 años o más (suma de edades simples 15 a 85+) |

**Las tasas se quitaron del archivo.** Se recalculan así:
`TASA_FORMAL_PET = 100 * COTIZANTES / PET` (variable principal) y `TASA_FORMAL_POB = 100 * COTIZANTES / POBLACION_TOTAL`.
Las columnas eliminadas (TASA_FORMAL_POB, TASA_FORMAL_PET, TASA_FORMAL_POB_DNP, EMPRESAS_FORMALES_10MIL_HAB, OUTLIER_PET_100, FUENTE) siguen en el respaldo v1.

## Fuentes

1. **Numerador: TerriData (DNP), dimensión Mercado laboral.** Indicador "Trabajadores cotizantes al sistema general de seguridad social (promedio mensual)" y sus versiones por sexo; fuente original FILCO del Ministerio del Trabajo, con base en la Planilla Integrada de Liquidación de Aportes (PILA).
   https://terridata.dnp.gov.co (Descargas → Dimensiones → Mercado laboral)
   Archivo: https://terridata.dnp.gov.co/shared-assets/docs/descargas/txt/dimensiones/TerriData_Dim16.txt.zip (revisado el 13-dic-2026)
2. **Denominadores y nombres: DANE, proyecciones de población municipales por área, sexo y edad simple, base CNPV 2018** (versión post-COVID):
   - 2005-2017: https://www.dane.gov.co/files/censo2018/proyecciones-de-poblacion/Municipal/DCD-area-sexo-edad-proypoblacion-Mun-2005-2017_VP.xlsx
   - 2018-2042: https://www.dane.gov.co/files/censo2018/proyecciones-de-poblacion/Municipal/PPED-AreaSexoEdadMun-2018-2042_VP.xlsx
   - Página: https://www.dane.gov.co/index.php/estadisticas-por-tema/demografia-y-poblacion/proyecciones-de-poblacion

## Extensión después de 2016: no fue posible (revisado el 13-dic-2026)

No se encontró ninguna fuente pública con cotizantes PILA **por municipio** y definición comparable para 2017 en adelante, así que el panel sigue en 2009-2016. No se agregaron filas 2017+ solo con población, porque quedarían sin la variable de empleo. El script ya lee las proyecciones DANE 2018-2042 (población y PET), de modo que si aparece la serie de cotizantes basta con añadirla en la sección 1.

| Fuente | Resultado |
|---|---|
| TerriData, Dim16 Mercado laboral | Cotizantes municipales solo 2009-2016. El indicador "Porcentaje de personas ocupadas formalmente con respecto a la población total" llega a 2025, pero después de 2016 solo trae 24 entidades (total nacional y algunas capitales o departamentos) y en 2018-2020 vale 0. Además el nivel cambia (Bogotá 49 % en 2016 frente a 23-34 % en 2021-2025), así que no es la misma definición y no se empalma. "Tasa de formalidad laboral" (2018-2025, 56 entidades) viene de la GEIH y no es municipal |
| FILCO, https://filco.mintrabajo.gov.co/principales-indicadores-pila/ | HTTP 503 (también https://filco.mintrabajo.gov.co/) |
| Repositorio MinTrabajo, https://publicacionessampl.mintrabajo.gov.co/handle/123456789/616 | Conexión rechazada (ECONNREFUSED). En revisiones anteriores solo tenía reportes PILA nacionales, por subsistema y novedad, en PDF |
| UGPP, https://www.ugpp.gov.co/estadisticas | HTTP 404 |
| datos.gov.co (catálogo, búsqueda "cotizantes") | No hay un conjunto nacional de cotizantes por municipio. `sk9s-yxmi` (afiliados a pensiones) es por administradora, sin municipio. Los conjuntos BDUA del régimen contributivo de salud son por municipio pero cuentan afiliados con beneficiarios, no trabajadores. El conjunto PILA de MinSalud (`sbbt-3tx6`) cubre 2020-2021 sin detalle municipal |
| Otros | DANE RELAB: solo nacional. GEIH: informalidad solo para 23 ciudades y áreas metropolitanas. Panel CEDE (Uniandes): sin módulo de empleo |

## Metodología y limpieza

- Cotizantes = promedio anual de los cotizantes mensuales en PILA asignados al municipio, según FILCO/TerriData, redondeado a entero (cambio máximo de 0,5 frente a v1).
- Solo filas municipales: se excluyen el total nacional (01001) y los totales departamentales (xx000). No hay filas en blanco ni duplicados.
- San Andrés (88001) no aparece en TerriData: se deriva como total del departamento 88 menos Providencia (88564). Por sexo queda NA.
- Población y PET: área "Total" (cabecera más rural) de la proyección DANE del mismo año. Los valores 2009-2016 son idénticos a los de v1.
- Nombres: se reemplazaron por los nombres DIVIPOLA del DANE. Cambiaron 27 municipios (por ejemplo Cartagena → Cartagena de Indias, Cúcuta → San José de Cúcuta, San Sebastián de Mariquita → Mariquita, Piendamó → Piendamó - Tunía) y 2 departamentos (Bogotá → Bogotá, D.C.; San Andrés y Providencia → Archipiélago de San Andrés, Providencia y Santa Catalina). Para cruzar use siempre los códigos y no los nombres, porque el archivo MEN usa otra grafía.
- NA: celda vacía. Solo hay NA en Barrancominas (94343, todas las variables de cotizantes) y San Andrés (88001, solo por sexo).

## Advertencias (leer antes de estimar)

- **Asignación geográfica de PILA:** cada cotizante se asigna al municipio que aparece en la planilla, que suele ser la sede del empleador o aportante y no la residencia del trabajador. Por eso las tasas se inflan en capitales y municipios con sedes de empresas, cooperativas u operadores, y se subestiman en sus vecinos.
- **Outlier extremo:** Agua de Dios (25001) tiene entre 35.000 y 48.000 cotizantes para 10.000-11.000 habitantes (tasa sobre PET de 450 % a 581 %), casi con seguridad por un aportante grande registrado allí. Otros valores altos (tasa sobre PET > 60 % en algún año): Bucaramanga, Boyacá (Boyacá), Albania (La Guajira) y California (Santander). Conviene excluir o winsorizar estos casos y usar log(tasa) o efectos fijos.
- **Cambio de nivel en 2016:** el total nacional pasa de 9,03 millones en 2015 a 8,33 millones en 2016; puede ser una revisión de la fuente. Use efectos fijos de año.
- La tasa es una aproximación al empleo formal: no cuenta a los empleados que no cotizan por PILA (regímenes especiales del magisterio y fuerzas militares) y sí cuenta a los independientes que cotizan.
- Los municipios con PET muy pequeña tienen tasas con mucho ruido.
- El panel llega solo a 2016, así que el cruce con el MEN (2011-2024) queda limitado a 2011-2016.
