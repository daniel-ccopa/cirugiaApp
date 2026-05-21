# ============================================================
# Aplicacion Shiny
# Analisis exploratorio, geografico y predictivo de cirugias
# de alta complejidad
# ============================================================

# -----------------------------
# 1. Librerias
# -----------------------------
paquetes <- c(
  "shiny", "shinydashboard", "dplyr", "lubridate", "ggplot2", "plotly",
  "DT", "leaflet", "sf", "stringr", "stringi", "scales", "shinycssloaders"
)

paquetes_faltantes <- paquetes[!sapply(paquetes, requireNamespace, quietly = TRUE)]
if (length(paquetes_faltantes) > 0) {
  stop(
    paste0(
      "Faltan paquetes por instalar: ",
      paste(paquetes_faltantes, collapse = ", "),
      "\nInstala con: install.packages(c('",
      paste(paquetes_faltantes, collapse = "','"),
      "'))"
    )
  )
}

lapply(paquetes, library, character.only = TRUE)

# Permite usar logo.png y fondo.png aunque esten en la raiz del proyecto.
if (dir.exists(getwd())) {
  addResourcePath("assets", getwd())
}

# -----------------------------
# 2. Configuracion
# -----------------------------
TITULO_APP <- "Analisis de Cirugias de Alta Complejidad"
SUBTITULO_APP <- "Panel interactivo para gestion, investigacion y visualizacion quirurgica"

data_path <- Sys.getenv(
  "CIRUGIA_DATA_PATH",
  unset = "Listado_cirugia_alta_complejidad_realizadas_Enero2022-Mayo2024.csv"
)

if (!file.exists(data_path)) {
  posibles_csv <- list.files(pattern = "Listado.*cirugia.*\\.csv$", ignore.case = TRUE)
  if (length(posibles_csv) > 0) {
    data_path <- posibles_csv[1]
  } else {
    stop(
      "No se encontro el archivo CSV de cirugias. ",
      "Coloca el archivo en la carpeta del proyecto o configura CIRUGIA_DATA_PATH."
    )
  }
}

geo_paths <- list(
  departamento = "peru_departamental_simple.geojson",
  provincia = "peru_provincial_simple.geojson",
  distrito = "peru_distrital_simple.geojson",
  fallback = "peru_regions.geojson"
)

paleta_app <- list(
  azul_noche = "#0f2742",
  azul = "#2563eb",
  celeste = "#38bdf8",
  verde = "#0f766e",
  coral = "#f97316",
  violeta = "#7c3aed",
  rojo = "#dc2626",
  fondo = "#f6f8fb",
  texto = "#1f2937",
  suave = "#64748b"
)

colores_categoricos <- function(n) {
  base <- c(
    paleta_app$azul,
    paleta_app$coral,
    paleta_app$verde,
    paleta_app$violeta,
    paleta_app$celeste,
    paleta_app$rojo
  )
  rep(base, length.out = n)
}

# -----------------------------
# 3. Funciones auxiliares
# -----------------------------
normalizar_texto <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  toupper(x)
}

parsear_fecha <- function(x) {
  x <- as.character(x)
  x <- stringr::str_trim(x)

  fecha_ymd <- suppressWarnings(lubridate::ymd(x))
  fecha_multi <- suppressWarnings(lubridate::parse_date_time(
    x,
    orders = c("ymd", "dmy", "mdy", "Ymd", "dmY", "mdY")
  ))

  dplyr::coalesce(as.Date(fecha_ymd), as.Date(fecha_multi))
}

procesar_hora <- function(hora) {
  hora <- as.character(hora)
  hora <- stringr::str_trim(hora)
  hora <- stringr::str_replace_all(hora, "[^0-9]", "")

  if (is.na(hora) || hora == "") return(NA_character_)

  hora <- sprintf("%04d", suppressWarnings(as.numeric(hora)))

  hh <- suppressWarnings(as.integer(substr(hora, 1, 2)))
  mm <- suppressWarnings(as.integer(substr(hora, 3, 4)))

  if (is.na(hh) || is.na(mm) || hh > 23 || mm > 59) return(NA_character_)

  paste0(sprintf("%02d", hh), ":", sprintf("%02d", mm))
}

safe_mean <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_median <- function(x) {
  if (length(x) == 0 || all(is.na(x))) return(NA_real_)
  median(x, na.rm = TRUE)
}

rmse <- function(real, predicho) sqrt(mean((real - predicho)^2, na.rm = TRUE))
mae <- function(real, predicho) mean(abs(real - predicho), na.rm = TRUE)

r2_score <- function(real, predicho) {
  ss_res <- sum((real - predicho)^2, na.rm = TRUE)
  ss_tot <- sum((real - mean(real, na.rm = TRUE))^2, na.rm = TRUE)
  if (ss_tot == 0) return(NA_real_)
  1 - ss_res / ss_tot
}

fmt_num <- function(x, accuracy = 1) {
  if (is.na(x)) return("Sin datos")
  scales::number(x, accuracy = accuracy, big.mark = ",", decimal.mark = ".")
}

fmt_pct <- function(x) {
  ifelse(
    is.na(x),
    "Sin datos",
    scales::percent(x, accuracy = 0.1, decimal.mark = ".")
  )
}

empty_plotly <- function(mensaje = "No hay datos para mostrar.") {
  plotly_empty(type = "scatter", mode = "markers") %>%
    layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(
        text = mensaje,
        x = 0.5,
        y = 0.5,
        xref = "paper",
        yref = "paper",
        showarrow = FALSE,
        font = list(size = 15, color = paleta_app$suave)
      )
    )
}

tema_grafico <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", color = paleta_app$azul_noche, size = 13),
      axis.title = element_text(color = paleta_app$texto),
      axis.text = element_text(color = paleta_app$suave),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(color = "#e5e7eb"),
      legend.title = element_blank(),
      legend.position = "bottom"
    )
}

metric_card <- function(value, label, icon_name, color = paleta_app$azul, note = NULL) {
  div(
    class = "metric-card",
    style = paste0("border-left-color:", color, ";"),
    div(
      class = "metric-icon",
      style = paste0("background:", color, "18; color:", color, ";"),
      icon(icon_name)
    ),
    div(
      class = "metric-body",
      div(class = "metric-value", value),
      div(class = "metric-label", label),
      if (!is.null(note)) div(class = "metric-note", note)
    )
  )
}

descripcion_grafico <- function(texto) {
  div(class = "chart-note", icon("circle-info"), span(texto))
}

panel_grafico <- function(titulo, output_ui, descripcion, width = 6) {
  box(
    width = width,
    title = titulo,
    status = "primary",
    solidHeader = FALSE,
    div(class = "chart-shell", output_ui, descripcion_grafico(descripcion))
  )
}

obtener_columna <- function(sf_obj, candidatos) {
  encontrados <- candidatos[candidatos %in% names(sf_obj)]
  if (length(encontrados) == 0) return(NA_character_)
  encontrados[1]
}

preparar_sf <- function(path, nivel) {
  if (!file.exists(path)) return(NULL)

  obj <- sf::st_read(path, quiet = TRUE)

  col_dep <- obtener_columna(obj, c("NOMBDEP", "NAME_1", "DEPARTAMENTO", "DEPARTAMEN", "FIRST_NOMB"))
  col_prov <- obtener_columna(obj, c("NOMBPROV", "PROVINCIA", "NAME_2"))
  col_dist <- obtener_columna(obj, c("NOMBDIST", "DISTRITO", "NAME_3"))

  obj$MAP_DEP <- if (!is.na(col_dep)) normalizar_texto(obj[[col_dep]]) else NA_character_
  obj$MAP_PROV <- if (!is.na(col_prov)) normalizar_texto(obj[[col_prov]]) else NA_character_
  obj$MAP_DIST <- if (!is.na(col_dist)) normalizar_texto(obj[[col_dist]]) else NA_character_

  obj$MAP_NIVEL <- nivel
  obj$MAP_NOMBRE <- dplyr::case_when(
    nivel == "departamento" ~ obj$MAP_DEP,
    nivel == "provincia" ~ obj$MAP_PROV,
    nivel == "distrito" ~ obj$MAP_DIST,
    TRUE ~ obj$MAP_DEP
  )

  obj
}

detectar_columna_datos <- function(datos, candidatos) {
  encontrados <- candidatos[candidatos %in% names(datos)]
  if (length(encontrados) == 0) return(NA_character_)
  encontrados[1]
}

extraer_departamento <- function(x) {
  x <- normalizar_texto(x)
  stringr::str_split_fixed(x, "-", 2)[, 1] %>%
    stringr::str_squish()
}

agrupar_para_mapa <- function(datos, nivel) {
  col_dep <- detectar_columna_datos(datos, c("DEPARTAMENTO", "REGION", "LUGAR_RESIDENCIA"))
  col_prov <- detectar_columna_datos(datos, c("PROVINCIA", "LUGAR_PROVINCIA", "PROV_RESIDENCIA"))
  col_dist <- detectar_columna_datos(datos, c("DISTRITO", "LUGAR_DISTRITO", "DIST_RESIDENCIA"))

  if (nivel == "departamento" || is.na(col_prov) && nivel == "provincia" || is.na(col_dist) && nivel == "distrito") {
    resultado <- datos %>%
      mutate(MAP_KEY = normalizar_texto(.data[[col_dep]])) %>%
      group_by(MAP_KEY) %>%
      summarise(
        TOTAL_CIRUGIAS = n(),
        PACIENTES = n_distinct(ID_ANONIMO),
        DURACION_PROMEDIO = safe_mean(DURACION_MINUTOS),
        DURACION_MEDIANA = safe_median(DURACION_MINUTOS),
        .groups = "drop"
      )
    attr(resultado, "nivel_agregado") <- "departamento"
    return(resultado)
  }

  col_nivel <- if (nivel == "provincia") col_prov else col_dist

  resultado <- datos %>%
    mutate(MAP_KEY = normalizar_texto(.data[[col_nivel]])) %>%
    group_by(MAP_KEY) %>%
    summarise(
      TOTAL_CIRUGIAS = n(),
      PACIENTES = n_distinct(ID_ANONIMO),
      DURACION_PROMEDIO = safe_mean(DURACION_MINUTOS),
      DURACION_MEDIANA = safe_median(DURACION_MINUTOS),
      .groups = "drop"
    )
  attr(resultado, "nivel_agregado") <- nivel
  resultado
}

unir_mapa <- function(sf_obj, resumen, nivel, nivel_agregado = nivel) {
  if (nivel_agregado == "departamento") {
    mapa <- sf_obj %>% left_join(resumen, by = c("MAP_DEP" = "MAP_KEY"))
  } else if (nivel_agregado == "provincia" && any(!is.na(sf_obj$MAP_PROV))) {
    mapa <- sf_obj %>% left_join(resumen, by = c("MAP_PROV" = "MAP_KEY"))
  } else if (nivel_agregado == "distrito" && any(!is.na(sf_obj$MAP_DIST))) {
    mapa <- sf_obj %>% left_join(resumen, by = c("MAP_DIST" = "MAP_KEY"))
  } else {
    mapa <- sf_obj %>% left_join(resumen, by = c("MAP_DEP" = "MAP_KEY"))
  }

  mapa %>%
    mutate(
      TOTAL_CIRUGIAS = if_else(is.na(TOTAL_CIRUGIAS), 0L, as.integer(TOTAL_CIRUGIAS)),
      PACIENTES = if_else(is.na(PACIENTES), 0L, as.integer(PACIENTES)),
      DURACION_PROMEDIO = if_else(is.na(DURACION_PROMEDIO), NA_real_, DURACION_PROMEDIO),
      DURACION_MEDIANA = if_else(is.na(DURACION_MEDIANA), NA_real_, DURACION_MEDIANA)
    )
}

# -----------------------------
# 4. Carga y limpieza de datos
# -----------------------------
datos_originales <- read.csv(
  data_path,
  encoding = "latin1",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

names(datos_originales) <- names(datos_originales) |>
  stringr::str_trim() |>
  stringi::stri_trans_general("Latin-ASCII") |>
  toupper()

columnas_requeridas <- c(
  "FECHA_OPERACION",
  "DES_HORA_INICIO_CIRUGIA",
  "DES_HORA_FIN_CIRUGIA",
  "SEXO",
  "LUGAR_RESIDENCIA"
)

faltantes <- setdiff(columnas_requeridas, names(datos_originales))
if (length(faltantes) > 0) {
  stop(
    paste0(
      "El archivo no contiene las columnas requeridas: ",
      paste(faltantes, collapse = ", ")
    )
  )
}

datos_cirugias <- datos_originales %>%
  mutate(
    FECHA_OPERACION = parsear_fecha(FECHA_OPERACION),
    SEXO = normalizar_texto(SEXO),
    LUGAR_RESIDENCIA = normalizar_texto(LUGAR_RESIDENCIA),
    DEPARTAMENTO = extraer_departamento(LUGAR_RESIDENCIA),
    HORA_INICIO_TXT = sapply(DES_HORA_INICIO_CIRUGIA, procesar_hora),
    HORA_FIN_TXT = sapply(DES_HORA_FIN_CIRUGIA, procesar_hora),
    HORA_INICIO = as.POSIXct(
      paste(FECHA_OPERACION, HORA_INICIO_TXT),
      format = "%Y-%m-%d %H:%M",
      tz = "America/Lima"
    ),
    HORA_FIN = as.POSIXct(
      paste(FECHA_OPERACION, HORA_FIN_TXT),
      format = "%Y-%m-%d %H:%M",
      tz = "America/Lima"
    ),
    HORA_FIN = if_else(
      !is.na(HORA_INICIO) & !is.na(HORA_FIN) & HORA_FIN < HORA_INICIO,
      HORA_FIN + lubridate::days(1),
      HORA_FIN
    ),
    DURACION_MINUTOS = as.numeric(difftime(HORA_FIN, HORA_INICIO, units = "mins")),
    ANIO = lubridate::year(FECHA_OPERACION),
    MES_NUM = lubridate::month(FECHA_OPERACION),
    MES = factor(lubridate::month(FECHA_OPERACION, label = TRUE, abbr = FALSE), ordered = TRUE),
    ANIO_MES = as.Date(paste0(ANIO, "-", sprintf("%02d", MES_NUM), "-01")),
    DIA_SEMANA = factor(
      lubridate::wday(FECHA_OPERACION, label = TRUE, abbr = FALSE, week_start = 1),
      ordered = TRUE
    ),
    HORA_INICIO_DECIMAL = lubridate::hour(HORA_INICIO) + lubridate::minute(HORA_INICIO) / 60
  )

if ("UUID" %in% names(datos_cirugias)) {
  datos_cirugias <- datos_cirugias %>%
    mutate(ID_ANONIMO = paste0("PAC-", sprintf("%06d", as.integer(factor(UUID)))))
} else {
  datos_cirugias <- datos_cirugias %>%
    mutate(ID_ANONIMO = paste0("PAC-", sprintf("%06d", row_number())))
}

n_original <- nrow(datos_cirugias)

datos_cirugias <- datos_cirugias %>%
  filter(
    !is.na(FECHA_OPERACION),
    !is.na(SEXO),
    SEXO != "",
    !is.na(LUGAR_RESIDENCIA),
    LUGAR_RESIDENCIA != "",
    !is.na(DEPARTAMENTO),
    DEPARTAMENTO != "",
    !is.na(HORA_INICIO),
    !is.na(HORA_FIN),
    !is.na(DURACION_MINUTOS),
    DURACION_MINUTOS > 0,
    DURACION_MINUTOS <= 720
  ) %>%
  mutate(
    SEXO = as.factor(SEXO),
    LUGAR_RESIDENCIA = as.factor(LUGAR_RESIDENCIA),
    DEPARTAMENTO = as.factor(DEPARTAMENTO)
  )

n_valido <- nrow(datos_cirugias)

# -----------------------------
# 5. Mapas locales
# -----------------------------
mapas_sf <- list(
  departamento = preparar_sf(geo_paths$departamento, "departamento")
)

if (is.null(mapas_sf$departamento) && file.exists(geo_paths$fallback)) {
  mapas_sf$departamento <- preparar_sf(geo_paths$fallback, "departamento")
}

mapas_disponibles <- names(mapas_sf)[!sapply(mapas_sf, is.null)]
if (length(mapas_disponibles) == 0) {
  mapas_disponibles <- "sin_mapa"
}

# -----------------------------
# 6. Interfaz
# -----------------------------
ui <- dashboardPage(
  skin = "blue",

  dashboardHeader(
    title = tags$span(
      class = "brand-title",
      tags$img(src = "assets/logo.png", height = "34px", class = "brand-logo"),
      "CirugiaApp"
    ),
    titleWidth = 280
  ),

  dashboardSidebar(
    width = 280,
    div(
      class = "sidebar-intro",
      div(class = "sidebar-eyebrow", "Panel clinico"),
      div(class = "sidebar-title", "Alta complejidad"),
      div(class = "sidebar-copy", "Filtros globales para explorar el comportamiento quirurgico.")
    ),
    sidebarMenu(
      id = "tabs",
      menuItem("Resumen ejecutivo", tabName = "resumen", icon = icon("chart-line")),
      menuItem("Analisis temporal", tabName = "temporal", icon = icon("calendar-days")),
      menuItem("Analisis demografico", tabName = "demografia", icon = icon("users")),
      menuItem("Mapa territorial", tabName = "geografico", icon = icon("map-location-dot")),
      menuItem("Calidad de datos", tabName = "calidad", icon = icon("clipboard-check")),
      menuItem("Modelo predictivo", tabName = "modelo", icon = icon("brain")),
      menuItem("Datos anonimizados", tabName = "tabla", icon = icon("table"))
    ),
    div(
      class = "filter-panel",
      dateRangeInput(
        "fecha",
        "Rango de fechas",
        start = min(datos_cirugias$FECHA_OPERACION, na.rm = TRUE),
        end = max(datos_cirugias$FECHA_OPERACION, na.rm = TRUE),
        min = min(datos_cirugias$FECHA_OPERACION, na.rm = TRUE),
        max = max(datos_cirugias$FECHA_OPERACION, na.rm = TRUE),
        language = "es"
      ),
      selectInput(
        "sexo",
        "Sexo del paciente",
        choices = c("Todos", sort(unique(as.character(datos_cirugias$SEXO)))),
        selected = "Todos"
      ),
      selectInput(
        "residencia",
        "Departamento de residencia",
        choices = c("Todos", sort(unique(as.character(datos_cirugias$DEPARTAMENTO)))),
        selected = "Todos"
      ),
      actionButton("actualizar", "Aplicar filtros", icon = icon("filter"), class = "btn-filter")
    )
  ),

  dashboardBody(
    tags$head(
      tags$style(HTML("
        :root {
          --navy: #0f2742;
          --navy-2: #18395f;
          --blue: #2563eb;
          --cyan: #38bdf8;
          --teal: #0f766e;
          --orange: #f97316;
          --violet: #7c3aed;
          --red: #dc2626;
          --bg: #f6f8fb;
          --text: #1f2937;
          --muted: #64748b;
          --line: #e2e8f0;
        }

        body, .wrapper {
          background: var(--bg);
          color: var(--text);
          font-family: 'Segoe UI', Roboto, Arial, sans-serif;
        }

        .main-header .logo,
        .main-header .navbar {
          background: var(--navy) !important;
          box-shadow: 0 10px 28px rgba(15, 39, 66, .18);
        }

        .main-header .logo:hover {
          background: var(--navy-2) !important;
        }

        .brand-title {
          display: flex;
          align-items: center;
          gap: 10px;
          font-weight: 800;
          letter-spacing: 0;
        }

        .brand-logo {
          object-fit: contain;
          filter: drop-shadow(0 4px 8px rgba(0,0,0,.14));
        }

        .main-sidebar {
          background: linear-gradient(180deg, #0f2742 0%, #12395a 100%) !important;
          box-shadow: 12px 0 30px rgba(15, 39, 66, .12);
        }

        .sidebar-menu > li > a {
          color: #dbeafe !important;
          border-left: 4px solid transparent;
          font-weight: 600;
        }

        .sidebar-menu > li.active > a,
        .sidebar-menu > li:hover > a {
          background: rgba(255,255,255,.12) !important;
          border-left-color: var(--cyan) !important;
          color: #ffffff !important;
        }

        .sidebar-intro {
          padding: 20px 18px 12px;
          color: #e0f2fe;
        }

        .sidebar-eyebrow {
          color: #7dd3fc;
          font-size: 11px;
          text-transform: uppercase;
          font-weight: 800;
          letter-spacing: .08em;
        }

        .sidebar-title {
          font-size: 22px;
          font-weight: 800;
          margin-top: 4px;
        }

        .sidebar-copy {
          color: #bfdbfe;
          font-size: 12px;
          line-height: 1.45;
          margin-top: 4px;
        }

        .filter-panel {
          margin: 14px;
          padding: 14px;
          background: rgba(255,255,255,.1);
          border: 1px solid rgba(255,255,255,.14);
          border-radius: 8px;
        }

        .filter-panel label {
          color: #e0f2fe;
          font-size: 12px;
          font-weight: 700;
        }

        .filter-panel .form-control,
        .filter-panel .selectize-input {
          border-radius: 6px;
          border: 1px solid rgba(255,255,255,.28);
          background: rgba(255,255,255,.95);
          min-height: 38px;
        }

        .btn-filter {
          width: 100%;
          background: var(--cyan) !important;
          border: 0 !important;
          color: #082f49 !important;
          font-weight: 800;
          border-radius: 6px;
          box-shadow: 0 12px 22px rgba(56, 189, 248, .22);
        }

        .content-wrapper,
        .right-side {
          background:
            linear-gradient(rgba(246,248,251,.94), rgba(246,248,251,.94)),
            url('assets/fondo.png');
          background-size: cover;
          background-position: center;
          background-attachment: fixed;
        }

        .content {
          padding: 22px;
        }

        .page-hero {
          background: linear-gradient(135deg, var(--navy) 0%, #17466e 58%, var(--teal) 100%);
          border-radius: 8px;
          color: #fff;
          padding: 22px 24px;
          margin-bottom: 18px;
          box-shadow: 0 18px 40px rgba(15, 39, 66, .2);
          overflow: hidden;
        }

        .page-hero h2 {
          margin: 0 0 6px;
          font-weight: 850;
          font-size: 26px;
        }

        .page-hero p {
          margin: 0;
          max-width: 900px;
          color: #dbeafe;
          line-height: 1.5;
        }

        .metric-card {
          min-height: 132px;
          background: rgba(255,255,255,.98);
          border-radius: 8px;
          border: 1px solid var(--line);
          border-left: 5px solid var(--blue);
          padding: 18px;
          margin-bottom: 18px;
          display: flex;
          gap: 16px;
          align-items: center;
          box-shadow: 0 14px 30px rgba(15, 39, 66, .08);
        }

        .metric-icon {
          width: 54px;
          height: 54px;
          border-radius: 8px;
          display: flex;
          align-items: center;
          justify-content: center;
          font-size: 24px;
        }

        .metric-value {
          font-size: 30px;
          line-height: 1.05;
          font-weight: 850;
          color: var(--navy);
        }

        .metric-label {
          color: var(--muted);
          font-weight: 700;
          margin-top: 6px;
        }

        .metric-note {
          color: #94a3b8;
          font-size: 12px;
          margin-top: 4px;
        }

        .box {
          border-radius: 8px;
          border-top: 0;
          border: 1px solid var(--line);
          box-shadow: 0 14px 30px rgba(15, 39, 66, .08);
          overflow: hidden;
        }

        .box-header {
          border-bottom: 1px solid var(--line);
          background: #ffffff;
          padding: 14px 16px;
        }

        .box-title {
          color: var(--navy);
          font-size: 16px !important;
          font-weight: 850;
        }

        .box-body {
          background: rgba(255,255,255,.98);
        }

        .chart-shell {
          min-height: 100%;
        }

        .chart-note {
          display: flex;
          gap: 8px;
          align-items: flex-start;
          color: var(--muted);
          background: #f8fafc;
          border: 1px solid var(--line);
          border-radius: 6px;
          padding: 10px 12px;
          margin-top: 12px;
          font-size: 13px;
          line-height: 1.45;
        }

        .chart-note .fa {
          color: var(--blue);
          margin-top: 2px;
        }

        .map-summary {
          display: grid;
          grid-template-columns: auto 1fr;
          gap: 14px;
          align-items: center;
          margin-bottom: 12px;
          background: linear-gradient(135deg, #ecfeff 0%, #eff6ff 100%);
          border: 1px solid #bfdbfe;
          border-radius: 8px;
          padding: 12px;
        }

        .map-pill {
          display: inline-flex;
          align-items: center;
          gap: 8px;
          color: #075985;
          background: #ffffff;
          border: 1px solid #bae6fd;
          border-radius: 6px;
          padding: 9px 12px;
          font-weight: 850;
          white-space: nowrap;
        }

        .map-help {
          color: var(--muted);
          font-size: 13px;
          line-height: 1.45;
        }

        .leaflet-container {
          border-radius: 8px;
          background: #e2e8f0;
        }

        .leaflet-tooltip.map-tooltip {
          background: rgba(15, 39, 66, .96);
          color: #fff;
          border: 0;
          border-radius: 8px;
          box-shadow: 0 12px 28px rgba(15,39,66,.25);
          padding: 10px 12px;
          font-size: 12px;
        }

        .dataTables_wrapper {
          color: var(--text);
        }

        @media (max-width: 991px) {
          .content {
            padding: 14px;
          }

          .page-hero h2 {
            font-size: 22px;
          }

          .map-summary {
            grid-template-columns: 1fr;
          }
        }
      "))
    ),

    tabItems(
      tabItem(
        tabName = "resumen",
        div(
          class = "page-hero",
          h2(TITULO_APP),
          p(SUBTITULO_APP, ". Indicadores principales, evolucion mensual y concentracion territorial de procedimientos.")
        ),
        fluidRow(
          column(3, uiOutput("card_cirugias")),
          column(3, uiOutput("card_pacientes")),
          column(3, uiOutput("card_promedio")),
          column(3, uiOutput("card_mediana"))
        ),
        fluidRow(
          panel_grafico(
            "Evolucion mensual de cirugias",
            plotlyOutput("plot_mensual", height = 360) %>% withSpinner(),
            "Muestra la demanda quirurgica por mes. Los picos ayudan a detectar periodos de mayor carga asistencial.",
            width = 8
          ),
          panel_grafico(
            "Top regiones por cirugias",
            plotlyOutput("plot_top_regiones", height = 360) %>% withSpinner(),
            "Ordena los departamentos con mayor numero de procedimientos para identificar concentracion territorial.",
            width = 4
          )
        )
      ),

      tabItem(
        tabName = "temporal",
        div(
          class = "page-hero",
          h2("Analisis temporal"),
          p("Explora el comportamiento de las cirugias por anio, dia de semana y hora de inicio.")
        ),
        fluidRow(
          panel_grafico(
            "Cirugias por anio",
            plotlyOutput("plot_anio", height = 330) %>% withSpinner(),
            "Resume el volumen anual de cirugias y facilita comparar cambios entre periodos.",
            width = 6
          ),
          panel_grafico(
            "Cirugias por dia de semana",
            plotlyOutput("plot_dia_semana", height = 330) %>% withSpinner(),
            "Permite reconocer los dias con mayor actividad quirurgica dentro de la semana operativa.",
            width = 6
          )
        ),
        fluidRow(
          panel_grafico(
            "Distribucion por hora de inicio",
            plotlyOutput("plot_hora_inicio", height = 340) %>% withSpinner(),
            "Presenta la concentracion de inicios de cirugia por hora para apoyar la planificacion de salas y turnos.",
            width = 12
          )
        )
      ),

      tabItem(
        tabName = "demografia",
        div(
          class = "page-hero",
          h2("Analisis demografico"),
          p("Compara distribuciones por sexo y duracion quirurgica para describir patrones basicos de los pacientes atendidos.")
        ),
        fluidRow(
          panel_grafico(
            "Distribucion por sexo",
            plotlyOutput("plot_sexo", height = 330) %>% withSpinner(),
            "Indica la proporcion de procedimientos segun sexo del paciente. Sirve para observar composicion de la poblacion atendida.",
            width = 6
          ),
          panel_grafico(
            "Duracion quirurgica por sexo",
            plotlyOutput("plot_duracion_sexo", height = 330) %>% withSpinner(),
            "Compara medianas, dispersion y valores extremos de duracion entre grupos.",
            width = 6
          )
        ),
        fluidRow(
          panel_grafico(
            "Distribucion de la duracion quirurgica",
            plotlyOutput("plot_duracion", height = 340) %>% withSpinner(),
            "Muestra la frecuencia de cirugias segun su duracion. Ayuda a identificar procedimientos cortos, habituales y prolongados.",
            width = 12
          )
        )
      ),

      tabItem(
        tabName = "geografico",
        div(
          class = "page-hero",
          h2("Mapa territorial"),
          p("Mapa interactivo por departamentos del Peru con informacion al pasar el cursor.")
        ),
        fluidRow(
          box(
            width = 8,
            title = "Distribucion territorial de cirugias",
            div(
              class = "map-summary",
              div(class = "map-pill", icon("map"), "Vista por departamentos"),
              div(
                class = "map-help",
                "Pasa el cursor sobre cada departamento para ver cirugias, pacientes, duracion promedio y duracion mediana."
              )
            ),
            leafletOutput("mapa_peru", height = 640) %>% withSpinner(),
            descripcion_grafico("La escala usa colores mas vivos para resaltar departamentos con mayor concentracion de cirugias. Al hacer clic se actualiza el filtro de departamento.")
          ),
          box(
            width = 4,
            title = "Ranking territorial",
            DTOutput("tabla_regiones") %>% withSpinner(),
            descripcion_grafico("Tabla ordenada de mayor a menor actividad. Complementa el mapa con cifras exactas para lectura rapida.")
          )
        )
      ),

      tabItem(
        tabName = "calidad",
        div(
          class = "page-hero",
          h2("Calidad de datos"),
          p("Auditoria simple de completitud y registros validos usados por la aplicacion.")
        ),
        fluidRow(
          column(4, uiOutput("card_original")),
          column(4, uiOutput("card_valido")),
          column(4, uiOutput("card_eliminado"))
        ),
        fluidRow(
          box(
            width = 12,
            title = "Completitud de variables principales",
            DTOutput("tabla_calidad") %>% withSpinner(),
            descripcion_grafico("Permite revisar cuantas observaciones tienen valores faltantes en variables criticas del analisis.")
          )
        )
      ),

      tabItem(
        tabName = "modelo",
        div(
          class = "page-hero",
          h2("Modelo predictivo exploratorio"),
          p("Estimacion de duracion quirurgica con variables disponibles. Los resultados son orientativos y requieren validacion clinica.")
        ),
        fluidRow(
          column(4, uiOutput("card_rmse")),
          column(4, uiOutput("card_mae")),
          column(4, uiOutput("card_r2"))
        ),
        fluidRow(
          box(
            width = 8,
            title = "Duracion real vs. duracion predicha",
            plotOutput("plot_prediccion", height = 420) %>% withSpinner(),
            descripcion_grafico("Mientras mas cerca esten los puntos de la diagonal, mejor se aproxima el modelo a la duracion real.")
          ),
          box(
            width = 4,
            title = "Metricas del modelo",
            DTOutput("tabla_metricas_modelo") %>% withSpinner(),
            descripcion_grafico("RMSE y MAE expresan error en minutos. R2 resume la proporcion de variabilidad explicada por el modelo.")
          )
        )
      ),

      tabItem(
        tabName = "tabla",
        div(
          class = "page-hero",
          h2("Datos anonimizados"),
          p("Vista tabular filtrable con identificadores anonimos para proteger informacion sensible de pacientes.")
        ),
        fluidRow(
          box(
            width = 12,
            title = "Registros filtrados",
            DTOutput("tabla_detalles") %>% withSpinner(),
            descripcion_grafico("La tabla muestra solo campos necesarios para analisis y evita exponer UUID real o historia clinica.")
          )
        ),
        fluidRow(
          column(12, downloadButton("descargar_datos", "Descargar datos anonimizados", class = "btn-filter"))
        )
      )
    )
  )
)

# -----------------------------
# 7. Servidor
# -----------------------------
server <- function(input, output, session) {

  datos_filtrados <- eventReactive(input$actualizar, {
    req(input$fecha)

    datos <- datos_cirugias %>%
      filter(
        FECHA_OPERACION >= input$fecha[1],
        FECHA_OPERACION <= input$fecha[2]
      )

    if (!is.null(input$sexo) && input$sexo != "Todos") {
      datos <- datos %>% filter(SEXO == input$sexo)
    }

    if (!is.null(input$residencia) && input$residencia != "Todos") {
      datos <- datos %>% filter(DEPARTAMENTO == input$residencia)
    }

    if (nrow(datos) == 0) {
      showNotification("No hay datos disponibles para los filtros seleccionados.", type = "warning")
    }

    datos
  }, ignoreNULL = FALSE)

  output$card_cirugias <- renderUI({
    metric_card(
      scales::comma(nrow(datos_filtrados())),
      "Total de cirugias",
      "hospital",
      paleta_app$azul,
      "Registros validos filtrados"
    )
  })

  output$card_pacientes <- renderUI({
    metric_card(
      scales::comma(n_distinct(datos_filtrados()$ID_ANONIMO)),
      "Pacientes unicos",
      "users",
      paleta_app$verde,
      "Identificacion anonimizada"
    )
  })

  output$card_promedio <- renderUI({
    metric_card(
      paste0(fmt_num(safe_mean(datos_filtrados()$DURACION_MINUTOS), 0.1), " min"),
      "Duracion promedio",
      "clock",
      paleta_app$coral,
      "Media aritmetica"
    )
  })

  output$card_mediana <- renderUI({
    metric_card(
      paste0(fmt_num(safe_median(datos_filtrados()$DURACION_MINUTOS), 0.1), " min"),
      "Duracion mediana",
      "chart-simple",
      paleta_app$violeta,
      "Valor central robusto"
    )
  })

  output$plot_mensual <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    resumen <- datos %>%
      count(ANIO_MES, name = "TOTAL_CIRUGIAS")

    p <- ggplot(resumen, aes(
      x = ANIO_MES,
      y = TOTAL_CIRUGIAS,
      text = paste0(
        "Mes: ", format(ANIO_MES, "%Y-%m"),
        "<br>Cirugias: ", TOTAL_CIRUGIAS
      )
    )) +
      geom_area(fill = paleta_app$celeste, alpha = .18) +
      geom_line(color = paleta_app$azul, linewidth = 1.2) +
      geom_point(color = paleta_app$azul_noche, fill = "#ffffff", shape = 21, size = 2.8, stroke = 1) +
      labs(x = "Mes", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p, tooltip = "text") %>% layout(hovermode = "x unified")
  })

  output$plot_top_regiones <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    resumen <- datos %>%
      count(DEPARTAMENTO, name = "TOTAL") %>%
      arrange(desc(TOTAL)) %>%
      slice_head(n = 10)

    p <- ggplot(resumen, aes(
      x = reorder(DEPARTAMENTO, TOTAL),
      y = TOTAL,
      text = paste0("Departamento: ", DEPARTAMENTO, "<br>Cirugias: ", TOTAL)
    )) +
      geom_col(fill = paleta_app$verde, width = .68) +
      coord_flip() +
      labs(x = "Departamento", y = "Cantidad") +
      tema_grafico()

    ggplotly(p, tooltip = "text")
  })

  output$plot_anio <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    resumen <- datos %>% count(ANIO, name = "TOTAL")

    p <- ggplot(resumen, aes(
      x = factor(ANIO),
      y = TOTAL,
      text = paste0("Anio: ", ANIO, "<br>Cirugias: ", TOTAL)
    )) +
      geom_col(fill = paleta_app$azul, width = .62) +
      labs(x = "Anio", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p, tooltip = "text")
  })

  output$plot_dia_semana <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    resumen <- datos %>% count(DIA_SEMANA, name = "TOTAL")

    p <- ggplot(resumen, aes(
      x = DIA_SEMANA,
      y = TOTAL,
      text = paste0("Dia: ", DIA_SEMANA, "<br>Cirugias: ", TOTAL)
    )) +
      geom_col(fill = paleta_app$teal, width = .66) +
      labs(x = "Dia de semana", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p, tooltip = "text")
  })

  output$plot_hora_inicio <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    p <- ggplot(datos, aes(x = HORA_INICIO_DECIMAL)) +
      geom_histogram(bins = 24, fill = paleta_app$coral, color = "#ffffff", alpha = .9) +
      scale_x_continuous(breaks = seq(0, 24, 2), limits = c(0, 24)) +
      labs(x = "Hora de inicio", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p)
  })

  output$plot_sexo <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    resumen <- datos %>%
      count(SEXO, name = "TOTAL") %>%
      mutate(PORCENTAJE = TOTAL / sum(TOTAL))
    colores_sexo <- setNames(colores_categoricos(nrow(resumen)), as.character(resumen$SEXO))

    p <- ggplot(resumen, aes(
      x = SEXO,
      y = TOTAL,
      fill = SEXO,
      text = paste0(
        "Sexo: ", SEXO,
        "<br>Cirugias: ", TOTAL,
        "<br>Porcentaje: ", fmt_pct(PORCENTAJE)
      )
    )) +
      geom_col(width = .58) +
      scale_fill_manual(values = colores_sexo) +
      labs(x = "Sexo", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p, tooltip = "text")
  })

  output$plot_duracion_sexo <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())
    niveles_sexo <- sort(unique(as.character(datos$SEXO)))
    colores_sexo <- setNames(colores_categoricos(length(niveles_sexo)), niveles_sexo)

    p <- ggplot(datos, aes(x = SEXO, y = DURACION_MINUTOS, fill = SEXO)) +
      geom_boxplot(outlier.alpha = .35, width = .55) +
      scale_fill_manual(values = colores_sexo) +
      labs(x = "Sexo", y = "Duracion en minutos") +
      tema_grafico()

    ggplotly(p)
  })

  output$plot_duracion <- renderPlotly({
    datos <- datos_filtrados()
    if (nrow(datos) == 0) return(empty_plotly())

    p <- ggplot(datos, aes(x = DURACION_MINUTOS)) +
      geom_histogram(bins = 35, fill = paleta_app$violeta, color = "#ffffff", alpha = .88) +
      labs(x = "Duracion en minutos", y = "Cantidad de cirugias") +
      tema_grafico()

    ggplotly(p)
  })

  output$mapa_peru <- renderLeaflet({
    nivel_mapa <- "departamento"
    datos <- datos_filtrados()
    validate(need(nrow(datos) > 0, "No hay datos para mostrar."))
    validate(need(nivel_mapa %in% names(mapas_sf), "No se encontro un mapa departamental valido."))

    mapa_base <- mapas_sf[[nivel_mapa]]
    validate(need(!is.null(mapa_base), "No se encontro un mapa departamental valido."))

    resumen <- agrupar_para_mapa(datos, nivel_mapa)
    nivel_agregado <- attr(resumen, "nivel_agregado")
    mapa_datos <- unir_mapa(mapa_base, resumen, nivel_mapa, nivel_agregado)

    pal <- leaflet::colorNumeric(
      palette = c("#fff7ad", "#fed976", "#fb923c", "#ef4444", "#b91c1c", "#581c87"),
      domain = mapa_datos$TOTAL_CIRUGIAS,
      na.color = "transparent"
    )

    etiqueta <- paste0(
      "<strong>", mapa_datos$MAP_NOMBRE, "</strong>",
      ifelse(!is.na(mapa_datos$MAP_DEP) & mapa_datos$MAP_DEP != mapa_datos$MAP_NOMBRE,
             paste0("<br>Departamento: ", mapa_datos$MAP_DEP), ""),
      "<br>Cirugias: ", scales::comma(mapa_datos$TOTAL_CIRUGIAS),
      "<br>Pacientes: ", scales::comma(mapa_datos$PACIENTES),
      "<br>Duracion promedio: ", ifelse(is.na(mapa_datos$DURACION_PROMEDIO), "Sin datos", paste0(round(mapa_datos$DURACION_PROMEDIO, 1), " min")),
      "<br>Duracion mediana: ", ifelse(is.na(mapa_datos$DURACION_MEDIANA), "Sin datos", paste0(round(mapa_datos$DURACION_MEDIANA, 1), " min"))
    )

    leaflet(mapa_datos, options = leafletOptions(zoomControl = TRUE, minZoom = 4)) %>%
      addProviderTiles(providers$CartoDB.Voyager) %>%
      setView(lng = -75, lat = -9.8, zoom = 5) %>%
      addPolygons(
        fillColor = ~pal(TOTAL_CIRUGIAS),
        weight = 1.15,
        color = "#f8fafc",
        opacity = 1,
        fillOpacity = .88,
        label = lapply(etiqueta, htmltools::HTML),
        labelOptions = labelOptions(
          className = "map-tooltip",
          direction = "auto",
          textsize = "13px"
        ),
        highlightOptions = highlightOptions(
          color = "#22d3ee",
          weight = 3,
          bringToFront = TRUE
        ),
        layerId = ~MAP_DEP
      ) %>%
      addLegend(
        pal = pal,
        values = ~TOTAL_CIRUGIAS,
        title = "Total de cirugias",
        position = "bottomright",
        opacity = .9
      )
  })

  observeEvent(input$mapa_peru_shape_click, {
    click <- input$mapa_peru_shape_click
    if (!is.null(click$id)) {
      regiones <- sort(unique(as.character(datos_cirugias$DEPARTAMENTO)))
      if (click$id %in% regiones) {
        updateSelectInput(session, "residencia", selected = click$id)
      }
    }
  })

  output$tabla_regiones <- renderDT({
    datos <- datos_filtrados()
    validate(need(nrow(datos) > 0, "No hay datos para mostrar."))

    tabla <- datos %>%
      count(DEPARTAMENTO, name = "TOTAL_CIRUGIAS") %>%
      arrange(desc(TOTAL_CIRUGIAS))

    datatable(
      tabla,
      rownames = FALSE,
      options = list(pageLength = 12, dom = "tip", scrollX = TRUE),
      colnames = c("Departamento", "Cirugias")
    )
  })

  output$card_original <- renderUI({
    metric_card(scales::comma(n_original), "Registros originales", "database", paleta_app$azul)
  })

  output$card_valido <- renderUI({
    metric_card(scales::comma(n_valido), "Registros validos", "circle-check", paleta_app$verde)
  })

  output$card_eliminado <- renderUI({
    metric_card(scales::comma(n_original - n_valido), "Registros excluidos", "triangle-exclamation", paleta_app$rojo)
  })

  output$tabla_calidad <- renderDT({
    columnas_auditar <- intersect(
      c("FECHA_OPERACION", "DES_HORA_INICIO_CIRUGIA", "DES_HORA_FIN_CIRUGIA", "SEXO", "LUGAR_RESIDENCIA", "DURACION_MINUTOS"),
      names(datos_originales)
    )

    calidad_original <- datos_originales %>%
      summarise(across(
        all_of(columnas_auditar),
        ~ sum(is.na(.) | . == ""),
        .names = "faltantes_{.col}"
      ))

    tabla <- data.frame(
      VARIABLE = columnas_auditar,
      FALTANTES = as.numeric(calidad_original[1, paste0("faltantes_", columnas_auditar)]),
      TOTAL_REGISTROS = nrow(datos_originales)
    ) %>%
      mutate(
        PORCENTAJE_FALTANTE = round(100 * FALTANTES / TOTAL_REGISTROS, 2),
        COMPLETITUD = round(100 - PORCENTAJE_FALTANTE, 2)
      )

    datatable(
      tabla,
      rownames = FALSE,
      options = list(pageLength = 10, dom = "tip", scrollX = TRUE),
      colnames = c("Variable", "Faltantes", "Total", "% faltante", "% completitud")
    )
  })

  modelo_resultado <- reactive({
    datos <- datos_filtrados()

    validate(need(nrow(datos) >= 30, "Se requieren al menos 30 registros filtrados para entrenar el modelo."))

    datos_modelo <- datos %>%
      mutate(
        REGION_MODELO = as.character(DEPARTAMENTO),
        REGION_MODELO = if_else(REGION_MODELO %in% names(which(table(REGION_MODELO) >= 5)), REGION_MODELO, "OTRAS")
      ) %>%
      select(DURACION_MINUTOS, SEXO, REGION_MODELO, MES_NUM, HORA_INICIO_DECIMAL) %>%
      filter(complete.cases(.)) %>%
      mutate(
        SEXO = as.factor(SEXO),
        REGION_MODELO = as.factor(REGION_MODELO)
      )

    validate(need(nrow(datos_modelo) >= 30, "No hay suficientes registros completos para entrenar el modelo."))

    set.seed(123)
    idx <- sample(seq_len(nrow(datos_modelo)), size = floor(.8 * nrow(datos_modelo)))
    entrenamiento <- datos_modelo[idx, ]
    prueba <- datos_modelo[-idx, ]

    modelo <- lm(
      DURACION_MINUTOS ~ SEXO + REGION_MODELO + MES_NUM + HORA_INICIO_DECIMAL,
      data = entrenamiento
    )

    pred <- predict(modelo, newdata = prueba)

    list(
      modelo = modelo,
      prueba = prueba,
      pred = as.numeric(pred),
      metricas = data.frame(
        METRICA = c("RMSE", "MAE", "R2"),
        VALOR = c(
          rmse(prueba$DURACION_MINUTOS, pred),
          mae(prueba$DURACION_MINUTOS, pred),
          r2_score(prueba$DURACION_MINUTOS, pred)
        )
      )
    )
  })

  output$card_rmse <- renderUI({
    res <- modelo_resultado()
    metric_card(
      fmt_num(res$metricas$VALOR[res$metricas$METRICA == "RMSE"], .01),
      "RMSE",
      "ruler",
      paleta_app$coral,
      "Error cuadratico medio"
    )
  })

  output$card_mae <- renderUI({
    res <- modelo_resultado()
    metric_card(
      fmt_num(res$metricas$VALOR[res$metricas$METRICA == "MAE"], .01),
      "MAE",
      "chart-line",
      paleta_app$azul,
      "Error absoluto medio"
    )
  })

  output$card_r2 <- renderUI({
    res <- modelo_resultado()
    metric_card(
      fmt_num(res$metricas$VALOR[res$metricas$METRICA == "R2"], .001),
      "R2",
      "percent",
      paleta_app$verde,
      "Ajuste exploratorio"
    )
  })

  output$plot_prediccion <- renderPlot({
    res <- modelo_resultado()

    plot(
      res$prueba$DURACION_MINUTOS,
      res$pred,
      xlab = "Duracion real en minutos",
      ylab = "Duracion predicha en minutos",
      main = "Comparacion de duracion real vs. predicha",
      pch = 16,
      col = scales::alpha(paleta_app$azul, .68)
    )
    grid(col = "#e5e7eb")
    abline(a = 0, b = 1, lwd = 2, col = paleta_app$coral)
  })

  output$tabla_metricas_modelo <- renderDT({
    res <- modelo_resultado()
    datatable(
      res$metricas %>% mutate(VALOR = round(VALOR, 3)),
      rownames = FALSE,
      options = list(dom = "t"),
      colnames = c("Metrica", "Valor")
    )
  })

  output$tabla_detalles <- renderDT({
    datos <- datos_filtrados()
    validate(need(nrow(datos) > 0, "No hay datos para mostrar."))

    columnas_tabla <- intersect(
      c(
        "ID_ANONIMO", "SEXO", "FECHA_OPERACION", "HORA_INICIO_TXT", "HORA_FIN_TXT",
        "DURACION_MINUTOS", "DEPARTAMENTO", "LUGAR_RESIDENCIA", "ANIO", "MES", "DIA_SEMANA"
      ),
      names(datos)
    )

    datos %>%
      select(all_of(columnas_tabla)) %>%
      datatable(
        rownames = FALSE,
        filter = "top",
        options = list(pageLength = 10, autoWidth = TRUE, scrollX = TRUE),
        colnames = c(
          "ID anonimo", "Sexo", "Fecha", "Hora inicio", "Hora fin",
          "Duracion min", "Departamento", "Residencia original", "Anio", "Mes", "Dia"
        )[seq_along(columnas_tabla)]
      )
  })

  output$descargar_datos <- downloadHandler(
    filename = function() {
      paste0("datos_cirugias_anonimizados_", Sys.Date(), ".csv")
    },
    content = function(file) {
      datos <- datos_filtrados()

      columnas_exportar <- intersect(
        c(
          "ID_ANONIMO", "SEXO", "FECHA_OPERACION", "HORA_INICIO_TXT", "HORA_FIN_TXT",
          "DURACION_MINUTOS", "DEPARTAMENTO", "LUGAR_RESIDENCIA", "ANIO", "MES_NUM", "MES", "DIA_SEMANA"
        ),
        names(datos)
      )

      write.csv(
        datos %>% select(all_of(columnas_exportar)),
        file,
        row.names = FALSE,
        fileEncoding = "UTF-8"
      )
    }
  )
}

shinyApp(ui = ui, server = server)
