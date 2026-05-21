# Proyecto de investigacion: CirugiaApp

Aplicacion Shiny para analizar cirugias de alta complejidad con enfoque descriptivo, geografico, demografico, de calidad de datos y modelado predictivo exploratorio.

## Archivos principales

- `app.R`: aplicacion principal actualizada.
- `app_mejorada.R`: acceso alternativo que carga `app.R`.
- `Listado_cirugia_alta_complejidad_realizadas_Enero2022-Mayo2024.csv`: base de datos local.
- `peru_departamental_simple.geojson`: mapa departamental.
- `logo.png` y `fondo.png`: recursos visuales usados por la interfaz.

## Mejoras incorporadas

- Dashboard redisenado con una paleta sobria y elegante para contexto clinico.
- Tarjetas KPI personalizadas para cirugias, pacientes, duracion promedio y duracion mediana.
- Navegacion lateral mas limpia y filtros globales mejor integrados.
- Mapa territorial enfocado solo en departamentos del Peru.
- Tooltips enriquecidos al pasar el cursor sobre el mapa: cirugias, pacientes, duracion promedio y mediana.
- Click sobre el mapa departamental para actualizar el filtro de departamento.
- Descripcion interpretativa debajo de cada grafico y tabla.
- Graficos con colores consistentes, tooltips y lectura mas clara.
- Limpieza de fechas, horas y duraciones quirurgicas.
- Soporte para cirugias que terminan despues de medianoche.
- Anonimizacion de identificadores para no exponer UUID real ni historia clinica.
- Modulo de calidad de datos con completitud de variables criticas.
- Modelo predictivo exploratorio con metricas RMSE, MAE y R2.
- Uso de rutas relativas y variable de entorno `CIRUGIA_DATA_PATH`.

## Nota sobre el mapa departamental

La aplicacion trabaja el mapa territorial solo a nivel departamental. Cuando `LUGAR_RESIDENCIA` viene con estructura `DEPARTAMENTO-PROVINCIA-DISTRITO`, la app extrae automaticamente el primer componente y lo usa como departamento para el mapa, ranking y filtros.

## Paquetes necesarios

```r
install.packages(c(
  "shiny", "shinydashboard", "dplyr", "lubridate", "ggplot2", "plotly",
  "DT", "leaflet", "sf", "stringr", "stringi", "scales", "shinycssloaders"
))
```

## Ejecucion

1. Abrir `cirugiaApp.Rproj` en RStudio.
2. Verificar que el CSV y los GeoJSON esten en la raiz del proyecto.
3. Abrir `app.R`.
4. Presionar **Run App**.

## Enfoque academico sugerido

Titulo sugerido: **Diseno e implementacion de una aplicacion web interactiva para el analisis descriptivo, geografico y predictivo de cirugias de alta complejidad.**

Objetivo general: implementar una aplicacion web interactiva que permita analizar, visualizar y explorar patrones en registros de cirugias de alta complejidad.

Tipo de estudio: investigacion aplicada, enfoque cuantitativo, diseno no experimental y alcance descriptivo-predictivo.

## Limitacion importante

El modelo predictivo es exploratorio. Para mejorar su validez se recomienda incorporar variables clinicas y operativas como edad, tipo de procedimiento, especialidad, diagnostico, sala quirurgica y condicion del paciente.
