# List Available Layers in GeoSDOT and rsdot

Retrieves the complete catalog of spatial layers supported by the
`rsdot` package, detailing the layer key, thematic domain, source layer
in GeoServer, geographic partitioning level, and the recommended R
access function.

## Usage

``` r
list_available_layers(domain = NULL, show_details = FALSE)
```

## Arguments

- domain:

  Character. Optional filter by thematic domain: `"limits"`,
  `"transport"`, `"services"`, `"demography"`, `"telecom"`, `"hazards"`,
  `"mobility"`, `"cadastre"`, or `NULL` (default, returns all).

- show_details:

  Logical. If `TRUE`, returns additional technical metadata such as
  GeoServer layer names and partition columns. Default is `FALSE`.

## Value

A `data.frame` containing the catalog of layers.

## Examples

``` r
# List all supported layers
list_available_layers()
#> === Catalogo de Capas Espaciales SDOT (35 capas disponibles) ===
#>                                Capa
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
#>                                            Descripcion
#> 1                    Limites Departamentales INEI 2023
#> 2                       Limites Provinciales INEI 2023
#> 3                        Limites Distritales INEI 2023
#> 4                Limites Distritales Actualizados 2025
#> 5                 Capitales por Jerarquia (Censo 2017)
#> 6           Centros Poblados y Asentamientos Dispersos
#> 7                      Red Vial Nacional (SINAC / MTC)
#> 8                               Red Vial Departamental
#> 9                             Red Vial Vecinal y Rural
#> 10                   Aerodromos y Pistas de Aterrizaje
#> 11          Establecimientos de Salud (IPRESS - MINSA)
#> 12                         Locales Educativos (MINEDU)
#> 13            Servicios Educativos por Nivel/Modalidad
#> 14        Densidad Poblacional Intercensal (2007-2017)
#> 15             Tasa de Crecimiento de Centros Poblados
#> 16               Tiempos de Desplazamiento a Capitales
#> 17          Densidad de Comercio Mayorista y Minorista
#> 18                     Densidad de Mercados de Abastos
#> 19       Densidad de Servicios Financieros y Bancarios
#> 20                  Densidad de Actividad Inmobiliaria
#> 21                               Densidad de Viviendas
#> 22                 Valor Agregado Bruto de CCPP (150m)
#> 23          Cobertura Movil por Operador (2G/3G/4G/5G)
#> 24                Cobertura y Estaciones Base por CCPP
#> 25          Peligros: Areas de Exposicion a Inundacion
#> 26           Peligros: Puntos Criticos de Inundaciones
#> 27           Peligros: Tramos Criticos de Inundaciones
#> 28      Peligros: Inventario Historico de Inundaciones
#> 29 Peligros: Areas de Exposicion a Movimientos en Masa
#> 30    Peligros: Zonas Criticas por Movimientos en Masa
#> 31         Riesgos: Evaluacion de Riesgos de Desastres
#> 32               Riesgos: Zonas de Riesgo No Mitigable
#> 33                  Flujos de Movilidad de Estudiantes
#> 34                 Flujos de Movilidad de Trabajadores
#> 35                              Catastro Rural MIDAGRI
#>                       Dominio                          Funcion_R
#> 1        Limites y Territorio                get_departamentos()
#> 2        Limites y Territorio                   get_provincias()
#> 3        Limites y Territorio                    get_distritos()
#> 4        Limites y Territorio               get_distritos_2025()
#> 5        Limites y Territorio                    get_capitales()
#> 6        Limites y Territorio             get_centros_poblados()
#> 7       Transporte y Vialidad            get_red_vial_nacional()
#> 8       Transporte y Vialidad       get_red_vial_departamental()
#> 9       Transporte y Vialidad             get_red_vial_vecinal()
#> 10      Transporte y Vialidad                   get_aerodromos()
#> 11     Infraestructura Social                       get_ipress()
#> 12     Infraestructura Social           get_locales_educativos()
#> 13     Infraestructura Social         get_servicios_educativos()
#> 14 Demografia y Accesibilidad         get_densidad_poblacional()
#> 15 Demografia y Accesibilidad get_centros_poblados_crecimiento()
#> 16 Demografia y Accesibilidad       get_tiempos_desplazamiento()
#> 17 Demografia y Accesibilidad            get_densidad_comercio()
#> 18 Demografia y Accesibilidad            get_densidad_mercados()
#> 19 Demografia y Accesibilidad          get_densidad_financiero()
#> 20 Demografia y Accesibilidad        get_densidad_inmobiliario()
#> 21 Demografia y Accesibilidad           get_densidad_viviendas()
#> 22 Demografia y Accesibilidad                     get_vab_ccpp()
#> 23         Telecomunicaciones              get_cobertura_movil()
#> 24         Telecomunicaciones            get_cobertura_movil_c()
#> 25         Peligros y Riesgos             get_areas_inundacion()
#> 26         Peligros y Riesgos              get_puntos_criticos()
#> 27         Peligros y Riesgos              get_tramos_criticos()
#> 28         Peligros y Riesgos      get_inventario_inundaciones()
#> 29         Peligros y Riesgos       get_areas_movimientos_masa()
#> 30         Peligros y Riesgos               get_zonas_criticas()
#> 31         Peligros y Riesgos           get_evaluacion_riesgos()
#> 32         Peligros y Riesgos   get_zonas_riesgos_no_mitigable()
#> 33         Movilidad y Flujos           get_flujos_estudiantes()
#> 34         Movilidad y Flujos          get_flujos_trabajadores()
#> 35       Catastro y Propiedad               get_catastro_rural()
#>             Particion
#> 1            Nacional
#> 2     Nacional / Dep.
#> 3    Nacional / Prov.
#> 4    Nacional / Prov.
#> 5     Nacional / Dep.
#> 6  Departamental (25)
#> 7     Nacional / Dep.
#> 8  Departamental (25)
#> 9  Departamental (25)
#> 10 Departamental (25)
#> 11 Departamental (25)
#> 12 Departamental (25)
#> 13 Departamental (25)
#> 14 Departamental (25)
#> 15 Departamental (25)
#> 16 Departamental (25)
#> 17    Nacional / Dep.
#> 18    Nacional / Dep.
#> 19    Nacional / Dep.
#> 20    Nacional / Dep.
#> 21    Nacional / Dep.
#> 22    Nacional / Dep.
#> 23 Departamental (25)
#> 24 Departamental (25)
#> 25 Departamental (25)
#> 26 Departamental (25)
#> 27 Departamental (25)
#> 28 Departamental (25)
#> 29 Departamental (25)
#> 30 Departamental (25)
#> 31 Departamental (25)
#> 32 Departamental (25)
#> 33  Nacional / Rangos
#> 34  Nacional / Rangos
#> 35    Nacional / Dep.

# Filter only transportation layers
list_available_layers(domain = "transport")
#> === Catalogo de Capas Espaciales SDOT (4 capas disponibles) ===
#>                      Capa                       Descripcion
#> 7       red_vial_nacional   Red Vial Nacional (SINAC / MTC)
#> 8  red_vial_departamental            Red Vial Departamental
#> 9        red_vial_vecinal          Red Vial Vecinal y Rural
#> 10             aerodromos Aerodromos y Pistas de Aterrizaje
#>                  Dominio                    Funcion_R          Particion
#> 7  Transporte y Vialidad      get_red_vial_nacional()    Nacional / Dep.
#> 8  Transporte y Vialidad get_red_vial_departamental() Departamental (25)
#> 9  Transporte y Vialidad       get_red_vial_vecinal() Departamental (25)
#> 10 Transporte y Vialidad             get_aerodromos() Departamental (25)
```
