# Check for Updates in Local rsdot Cache

Inspects the local persistent cache directory used by `rsdot`, analyzes
which spatial layers have been downloaded, and compares their status and
file modification dates to assist users in knowing if local data is
current or if newer versions are available.

## Usage

``` r
rsdot_check_updates(show_all = FALSE)
```

## Arguments

- show_all:

  Logical. If `TRUE`, displays all cataloged layers including those not
  yet downloaded. If `FALSE` (default), displays only layers currently
  present in the local cache.

## Value

A `data.frame` with the update and cache status of each layer (returned
invisibly).

## Examples

``` r
# \donttest{
# Check status of downloaded datasets in local cache
rsdot_check_updates()
#> === Verificacion de Estado de Cache rsdot ===
#> Directorio local: /home/runner/.cache/R/rsdot
#> === Catalogo de Capas Espaciales SDOT (35 capas disponibles) ===
#> 
#> Se encontraron 13 capa(s) en la cache local:
#>                      capa                                     nombre
#> 1           departamentos          Limites Departamentales INEI 2023
#> 2              provincias             Limites Provinciales INEI 2023
#> 3               distritos              Limites Distritales INEI 2023
#> 4          distritos_2025      Limites Distritales Actualizados 2025
#> 5               capitales       Capitales por Jerarquia (Censo 2017)
#> 6       red_vial_nacional            Red Vial Nacional (SINAC / MTC)
#> 7  red_vial_departamental                     Red Vial Departamental
#> 8        red_vial_vecinal                   Red Vial Vecinal y Rural
#> 9      locales_educativos                Locales Educativos (MINEDU)
#> 10   servicios_educativos   Servicios Educativos por Nivel/Modalidad
#> 11      densidad_comercio Densidad de Comercio Mayorista y Minorista
#> 12        cobertura_movil Cobertura Movil por Operador (2G/3G/4G/5G)
#> 13   riesgos_no_mitigable      Riesgos: Zonas de Riesgo No Mitigable
#>    archivos_cache tamano_mb  ultima_descarga                 estado
#> 1               6      9.00 2026-12-20 22:38 EN CACHE (Actualizado)
#> 2               6     20.19 2026-12-20 22:39 EN CACHE (Actualizado)
#> 3               7     75.94 2026-12-20 22:39 EN CACHE (Actualizado)
#> 4               1     27.82 2026-12-20 22:39 EN CACHE (Actualizado)
#> 5               4      0.46 2026-12-20 22:38 EN CACHE (Actualizado)
#> 6               1      4.29 2026-12-20 22:39 EN CACHE (Actualizado)
#> 7               1     10.71 2026-12-20 22:39 EN CACHE (Actualizado)
#> 8               1    122.94 2026-12-20 22:39 EN CACHE (Actualizado)
#> 9               1      1.26 2026-12-20 22:39 EN CACHE (Actualizado)
#> 10              1      1.74 2026-12-20 22:39 EN CACHE (Actualizado)
#> 11              1      1.63 2026-12-20 22:38 EN CACHE (Actualizado)
#> 12              1      0.54 2026-12-20 22:38 EN CACHE (Actualizado)
#> 13              1      0.09 2026-12-20 22:39 EN CACHE (Actualizado)
#> 
#> Tip: Si desea forzar la descarga de datos nuevos, use el argumento force_update = TRUE
#>      o limpie la cache completa con clear_rsdot_cache().

# Check all layers in the catalog
rsdot_check_updates(show_all = TRUE)
#> === Verificacion de Estado de Cache rsdot ===
#> Directorio local: /home/runner/.cache/R/rsdot
#> === Catalogo de Capas Espaciales SDOT (35 capas disponibles) ===
#> 
#> Se encontraron 35 capa(s) en la cache local:
#>                                capa
#> 1                     departamentos
#> 2                        provincias
#> 3                         distritos
#> 4                    distritos_2025
#> 5                         capitales
#> 6                  centros_poblados
#> 7                 red_vial_nacional
#> 8            red_vial_departamental
#> 9                  red_vial_vecinal
#> 10                       aerodromos
#> 11                           ipress
#> 12               locales_educativos
#> 13             servicios_educativos
#> 14             densidad_poblacional
#> 15     centros_poblados_crecimiento
#> 16           tiempos_desplazamiento
#> 17                densidad_comercio
#> 18                densidad_mercados
#> 19              densidad_financiero
#> 20            densidad_inmobiliario
#> 21               densidad_viviendas
#> 22                         vab_ccpp
#> 23                  cobertura_movil
#> 24                cobertura_movil_c
#> 25        peligros_areas_inundacion
#> 26         peligros_puntos_criticos
#> 27         peligros_tramos_criticos
#> 28 peligros_inventario_inundaciones
#> 29          peligros_areas_mov_masa
#> 30          peligros_zonas_criticas
#> 31               riesgos_evaluacion
#> 32             riesgos_no_mitigable
#> 33               flujos_estudiantes
#> 34              flujos_trabajadores
#> 35                   catastro_rural
#>                                                 nombre archivos_cache tamano_mb
#> 1                    Limites Departamentales INEI 2023              6      9.00
#> 2                       Limites Provinciales INEI 2023              6     20.19
#> 3                        Limites Distritales INEI 2023              7     75.94
#> 4                Limites Distritales Actualizados 2025              1     27.82
#> 5                 Capitales por Jerarquia (Censo 2017)              4      0.46
#> 6           Centros Poblados y Asentamientos Dispersos              0      0.00
#> 7                      Red Vial Nacional (SINAC / MTC)              1      4.29
#> 8                               Red Vial Departamental              1     10.71
#> 9                             Red Vial Vecinal y Rural              1    122.94
#> 10                   Aerodromos y Pistas de Aterrizaje              0      0.00
#> 11          Establecimientos de Salud (IPRESS - MINSA)              0      0.00
#> 12                         Locales Educativos (MINEDU)              1      1.26
#> 13            Servicios Educativos por Nivel/Modalidad              1      1.74
#> 14        Densidad Poblacional Intercensal (2007-2017)              0      0.00
#> 15             Tasa de Crecimiento de Centros Poblados              0      0.00
#> 16               Tiempos de Desplazamiento a Capitales              0      0.00
#> 17          Densidad de Comercio Mayorista y Minorista              1      1.63
#> 18                     Densidad de Mercados de Abastos              0      0.00
#> 19       Densidad de Servicios Financieros y Bancarios              0      0.00
#> 20                  Densidad de Actividad Inmobiliaria              0      0.00
#> 21                               Densidad de Viviendas              0      0.00
#> 22                 Valor Agregado Bruto de CCPP (150m)              0      0.00
#> 23          Cobertura Movil por Operador (2G/3G/4G/5G)              1      0.54
#> 24                Cobertura y Estaciones Base por CCPP              0      0.00
#> 25          Peligros: Areas de Exposicion a Inundacion              0      0.00
#> 26           Peligros: Puntos Criticos de Inundaciones              0      0.00
#> 27           Peligros: Tramos Criticos de Inundaciones              0      0.00
#> 28      Peligros: Inventario Historico de Inundaciones              0      0.00
#> 29 Peligros: Areas de Exposicion a Movimientos en Masa              0      0.00
#> 30    Peligros: Zonas Criticas por Movimientos en Masa              0      0.00
#> 31         Riesgos: Evaluacion de Riesgos de Desastres              0      0.00
#> 32               Riesgos: Zonas de Riesgo No Mitigable              1      0.09
#> 33                  Flujos de Movilidad de Estudiantes              0      0.00
#> 34                 Flujos de Movilidad de Trabajadores              0      0.00
#> 35                              Catastro Rural MIDAGRI              0      0.00
#>     ultima_descarga                 estado
#> 1  2026-12-20 22:38 EN CACHE (Actualizado)
#> 2  2026-12-20 22:39 EN CACHE (Actualizado)
#> 3  2026-12-20 22:39 EN CACHE (Actualizado)
#> 4  2026-12-20 22:39 EN CACHE (Actualizado)
#> 5  2026-12-20 22:38 EN CACHE (Actualizado)
#> 6                 -          NO DESCARGADO
#> 7  2026-12-20 22:39 EN CACHE (Actualizado)
#> 8  2026-12-20 22:39 EN CACHE (Actualizado)
#> 9  2026-12-20 22:39 EN CACHE (Actualizado)
#> 10                -          NO DESCARGADO
#> 11                -          NO DESCARGADO
#> 12 2026-12-20 22:39 EN CACHE (Actualizado)
#> 13 2026-12-20 22:39 EN CACHE (Actualizado)
#> 14                -          NO DESCARGADO
#> 15                -          NO DESCARGADO
#> 16                -          NO DESCARGADO
#> 17 2026-12-20 22:38 EN CACHE (Actualizado)
#> 18                -          NO DESCARGADO
#> 19                -          NO DESCARGADO
#> 20                -          NO DESCARGADO
#> 21                -          NO DESCARGADO
#> 22                -          NO DESCARGADO
#> 23 2026-12-20 22:38 EN CACHE (Actualizado)
#> 24                -          NO DESCARGADO
#> 25                -          NO DESCARGADO
#> 26                -          NO DESCARGADO
#> 27                -          NO DESCARGADO
#> 28                -          NO DESCARGADO
#> 29                -          NO DESCARGADO
#> 30                -          NO DESCARGADO
#> 31                -          NO DESCARGADO
#> 32 2026-12-20 22:39 EN CACHE (Actualizado)
#> 33                -          NO DESCARGADO
#> 34                -          NO DESCARGADO
#> 35                -          NO DESCARGADO
#> 
#> Tip: Si desea forzar la descarga de datos nuevos, use el argumento force_update = TRUE
#>      o limpie la cache completa con clear_rsdot_cache().
# }
```
