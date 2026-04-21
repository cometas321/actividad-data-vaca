# =============================================================================
# DASHBOARD GANADERO - Establo Sausalito
# Versión 3.0 - Columnas reales verificadas
# =============================================================================
# Columnas verificadas:
#  produccion.csv        : ID_Vaca, Grupo, Estatus, DIM, Leche_AM, Leche_Total,
#                          Leche_Anterior, Variacion, CCS
#  mastitis.csv          : ID_Vaca, Edad, Lact_N, Lact_Dias, Leche_24h,
#                          Dias_Enferma, Fecha_Evento, Comentario_1, Comentario_2
#  ordenio.csv           : ID_Vaca, Grupo, Fecha_Sig_Rev, Evento, Comentario
#  inseminadas.csv       : ID_Vaca, Localidad, Lact_N, Fecha_Parto, Estatus,
#                          Fecha_Insem, Toro, Cant_Insem, Dias_Insem,
#                          Dias_Abiertos, Prod_Promedio
#  prenez.csv            : ID_Vaca, Estatus, Grupo, Lact_N, Dias_Lact,
#                          Servicios, Fecha_Ult_Insem, Dias_Ult_Insem, IEP
#  vacas_gestantes.csv   : ID_Vaca, Localidad, Lact_N, Fecha_Parto_Ant, DIM,
#                          Estatus, Dias_Gestacion, Servicios, Dias_Abiertos,
#                          Prod_Promedio
#  vacas_para_secar.csv  : ID_Vaca, Grupo, Estatus, DIM, Dias_al_Secado,
#                          Dias_al_Parto, Prod_Actual, Fecha_Secado_Rec,
#                          Fecha_Parto_Est
#  vacas_problema.csv    : ID_Vaca, Estatus, Grupo, DIM, Fecha_Ult_Parto,
#                          Comentarios, Prod_24h, Nro_Inseminaciones,
#                          Fecha_Ult_Insem
#  vacas_secas.csv       : ID_Vaca, Grupo, Estatus, Fecha_Secado, Dias_Seca,
#                          Lact_N, Dias_Lact_Ant, Fecha_Ult_Insem, Toro,
#                          Fecha_Parto_Est, Intervalo_Parto
#  proximas_parto.csv    : ID_Vaca, Grupo, Nombre, Lact_N, DIM,
#                          Fecha_Parto_Est, Dias_Faltan, Estatus
#  vaquillas_general.csv : ID_Vaca, Grupo, Fecha_Nac, Edad_Meses,
#                          Categoria, Toro_Padre
#  vaquillas_parto.csv   : ID_Vaca, Grupo, Nombre, Estatus, Edad_1ra_Ins,
#                          Fecha_Insem, Toro, Fecha_Parto_Est, Dias_Faltan,
#                          Edad_Est_Parto
#  vaquillas_preniez.csv : ID_Vaca, Reg, Estatus, Grupo, Edad_1ra_Ins,
#                          Nro_Inseminaciones, Fecha_Ult_Insem,
#                          Dias_desde_Insem, Edad_Meses_Act
# =============================================================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
library(readr)
library(scales)
library(tidyr)
library(shinyWidgets)

# =============================================================================
# CARGA DE DATOS
# =============================================================================

DATA_DIR <- "output/"

safe_read <- function(file) {
  path <- file.path(DATA_DIR, file)
  if (!file.exists(path)) {
    warning(sprintf("Archivo no encontrado: %s", path))
    return(tibble())
  }
  tryCatch(
    read_csv(path, show_col_types = FALSE),
    error = function(e) { warning(e$message); tibble() }
  )
}

produccion   <- safe_read("produccion.csv")
mastitis     <- safe_read("mastitis.csv")
ordenio      <- safe_read("ordenio.csv")
inseminadas  <- safe_read("inseminadas.csv")
prenez       <- safe_read("prenez.csv")
gestantes    <- safe_read("vacas_gestantes.csv")
para_secar   <- safe_read("vacas_para_secar.csv")
problema     <- safe_read("vacas_problema.csv")
secas        <- safe_read("vacas_secas.csv")
prox_parto   <- safe_read("proximas_parto.csv")
vaquillas    <- safe_read("vaquillas_general.csv")
vaq_parto    <- safe_read("vaquillas_parto.csv")
vaq_preniez  <- safe_read("vaquillas_preniez.csv")

# =============================================================================
# COLORES GLOBALES
# =============================================================================

COL <- list(
  naranja  = "#FF8C00",
  azul     = "#1976D2",
  verde    = "#2ECC71",
  rojo     = "#EF5350",
  morado   = "#AB47BC",
  celeste  = "#42A5F5",
  amarillo = "#FFA726",
  oscuro   = "#1a237e"
)

STATUS_COLORS <- c(
  "Preñada"    = "#FF8C00",
  "Inseminada" = "#AB47BC",
  "Vacía"      = "#4DB8FF",
  "Alta"       = "#42A5F5",
  "Descarte"   = "#EF5350",
  "Aborto"     = "#EF5350",
  "Otro"       = "#9E9E9E"
)

# =============================================================================
# HELPERS
# =============================================================================

cat_estatus <- function(x) {
  case_when(
    grepl("Pre[nñ]|Gest|PRENA", x, ignore.case = TRUE) ~ "Preñada",
    grepl("Insem|INS",          x, ignore.case = TRUE) ~ "Inseminada",
    grepl("Vaci[ao]|VACIA",     x, ignore.case = TRUE) ~ "Vacía",
    grepl("Alta|ALTA",          x, ignore.case = TRUE) ~ "Alta",
    grepl("Matar|DESC",         x, ignore.case = TRUE) ~ "Descarte",
    grepl("Abort",              x, ignore.case = TRUE) ~ "Aborto",
    TRUE                                               ~ "Otro"
  )
}

make_pie <- function(labels, values, colors = NULL, hole = 0.45) {
  req_df <- data.frame(l = labels, v = values, stringsAsFactors = FALSE) %>%
    filter(!is.na(l), !is.na(v), v > 0)
  if (nrow(req_df) == 0) return(empty_plot())
  
  pal_def <- c("#FF8C00","#4DB8FF","#2ECC71","#AB47BC","#EF5350",
               "#42A5F5","#FFA726","#1976D2","#E53935","#FF9800")
  if (is.null(colors) || length(colors) < nrow(req_df)) {
    colors <- pal_def[seq_len(nrow(req_df))]
  }
  
  plot_ly(
    labels = req_df$l, values = req_df$v,
    type   = "pie", hole = hole,
    marker = list(colors = colors[seq_len(nrow(req_df))],
                  line   = list(color = "#ffffff", width = 2)),
    textinfo     = "label+percent",
    textposition = "outside",
    textfont     = list(size = 11),
    hoverinfo    = "label+value+percent",
    sort         = FALSE
  ) %>%
    layout(
      showlegend = TRUE,
      legend     = list(orientation = "h", x = 0, y = -0.12,
                        font = list(size = 10)),
      margin     = list(t = 20, b = 50, l = 5, r = 5)
    ) %>%
    config(displayModeBar = FALSE)
}

empty_plot <- function(msg = "Sin datos disponibles") {
  plot_ly(type = "scatter", mode = "markers",
          x = list(0), y = list(0),
          marker = list(opacity = 0)) %>%
    layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(list(
        text = msg, x = 0.5, y = 0.5,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 14, color = "#aaa")
      ))
    ) %>%
    config(displayModeBar = FALSE)
}

safe_mean <- function(x, d = 1)
  if (length(x[!is.na(x)]) == 0) NA_real_ else round(mean(x, na.rm = TRUE), d)
safe_max  <- function(x, d = 1)
  if (length(x[!is.na(x)]) == 0) NA_real_ else round(max(x,  na.rm = TRUE), d)
safe_min  <- function(x, d = 1)
  if (length(x[!is.na(x)]) == 0) NA_real_ else round(min(x,  na.rm = TRUE), d)
fmt <- function(x, d = 1, suf = "")
  if (is.na(x)) "N/A" else paste0(round(x, d), suf)

vbox_num <- function(n, lbl, icon_name, color)
  valueBox(n, lbl, icon = icon(icon_name), color = color)

grupos_disp <- if (nrow(produccion) > 0)
  sort(unique(as.character(produccion$Grupo))) else character(0)

# =============================================================================
# UI
# =============================================================================

ui <- dashboardPage(
  skin = "blue",
  
  dashboardHeader(
    title      = "Establo Sausalito",
    titleWidth = 260,
    tags$li(class = "dropdown",
            tags$span(
              style = "color:white; padding:15px; line-height:50px;",
              icon("calendar-alt"), textOutput("fecha_hdr", inline = TRUE)
            ))
  ),
  
  dashboardSidebar(
    width = 265,
    sidebarMenu(id = "menu",
                menuItem("Resumen General",      tabName = "resumen",       icon = icon("chart-pie")),
                menuItem("Produccion de Leche",  tabName = "produccion",    icon = icon("tint")),
                menuItem("Mastitis / CCS",       tabName = "mastitis",      icon = icon("vial")),
                menuItem("Estado Reproductivo",  tabName = "reproduccion",  icon = icon("venus-mars")),
                menuItem("Vacas para Secar",     tabName = "secar",         icon = icon("hand-paper")),
                menuItem("Vacas Secas",          tabName = "tab_secas",     icon = icon("moon")),
                menuItem("Proximas al Parto",    tabName = "parto",         icon = icon("baby")),
                menuItem("Vacas Problema",       tabName = "tab_problema",  icon = icon("exclamation-triangle")),
                menuItem("Vaquillas",            tabName = "tab_vaquillas", icon = icon("seedling")),
                menuItem("Tablas de Datos",      tabName = "tablas",        icon = icon("table"))
    ),
    
    hr(style = "border-color:#444; margin:10px 0;"),
    div(style = "padding:0 15px;",
        tags$b("FILTROS GLOBALES", style = "color:#ccc; font-size:12px;"),
        br(), br(),
        
        pickerInput("filtro_grupo", "Grupos:",
                    choices  = grupos_disp,
                    selected = grupos_disp,
                    multiple = TRUE,
                    options  = pickerOptions(
                      actionsBox = TRUE, liveSearch = TRUE,
                      selectedTextFormat = "count > 2",
                      countSelectedText  = "{0} grupos",
                      selectAllText = "Todos", deselectAllText = "Ninguno"
                    )
        ),
        
        sliderInput("filtro_dim", "Dias en lactacion (DIM):",
                    min   = 0,
                    max   = if (nrow(produccion) > 0) max(produccion$DIM, na.rm = TRUE) else 500,
                    value = c(0, if (nrow(produccion) > 0) max(produccion$DIM, na.rm = TRUE) else 500),
                    step  = 10
        ),
        
        br(),
        actionButton("reset_filtros", icon = icon("undo"),
                     label = " Resetear filtros",
                     style = paste0("width:100%; background:", COL$naranja,
                                    "; color:white; border:none; border-radius:5px;"))
    )
  ),
  
  dashboardBody(
    tags$head(tags$style(HTML(sprintf("
      .content-wrapper { background: #f4f6fa; }
      .small-box { border-radius:8px; transition:transform .2s; }
      .small-box:hover { transform:translateY(-3px);
                         box-shadow:0 6px 16px rgba(0,0,0,.18); }
      .box { border-radius:8px; box-shadow:0 2px 8px rgba(0,0,0,.07); }
      .skin-blue .main-header .logo,
      .skin-blue .main-header .logo:hover { background:%s; font-weight:bold; }
      .skin-blue .main-header .navbar { background:%s; }
      .skin-blue .main-sidebar { background:#1a1a2e; }
      .skin-blue .sidebar a { color:#ccc; }
      h2.tab-title { color:%s; margin-top:0;
                     border-bottom:2px solid %s; padding-bottom:6px; }
      .kpi-big { background:white; border-radius:10px; padding:18px 10px;
                 text-align:center; box-shadow:0 2px 8px rgba(0,0,0,.06);
                 transition:transform .2s; }
      .kpi-big:hover { transform:translateY(-2px);
                       box-shadow:0 5px 14px rgba(0,0,0,.12); }
      .kpi-big .val { font-size:40px; font-weight:bold; color:%s; }
      .kpi-big .lbl { font-size:11px; color:#888; text-transform:uppercase;
                      letter-spacing:1px; }
      .kpi-sm { background:white; border-radius:8px; padding:12px;
                text-align:center; box-shadow:0 2px 6px rgba(0,0,0,.06); }
      .kpi-sm .val { font-size:28px; font-weight:bold; color:%s; }
      .kpi-sm .lbl { font-size:11px; color:#888; text-transform:uppercase; }
      .info-lbl { font-size:12px; color:#555; margin-top:6px; padding:7px 10px;
                  background:#f0f4ff; border-left:3px solid %s;
                  border-radius:4px; }
    ",
                                      COL$oscuro, COL$azul, COL$oscuro, COL$oscuro,
                                      COL$naranja, COL$azul, COL$azul)))),
    
    tabItems(
      
      # -------------------------------------------------------
      tabItem("resumen",
              h2("Resumen General del Hato", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_total_hato",   width = 3),
                valueBoxOutput("vb_en_ordeno",    width = 3),
                valueBoxOutput("vb_secas_hd",     width = 3),
                valueBoxOutput("vb_vaquillas_hd", width = 3)
              ),
              fluidRow(
                box("Prenadas vs No Prenadas", width = 4, solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_prenadas", height = "260px"),
                    div(class = "info-lbl", textOutput("txt_prenadas"))),
                box("Ordeno vs Secas", width = 4, solidHeader = TRUE, status = "success",
                    plotlyOutput("pie_ordeno_seca", height = "260px"),
                    div(class = "info-lbl", textOutput("txt_ordeno_seca"))),
                box("Adultas vs Recria", width = 4, solidHeader = TRUE, status = "info",
                    plotlyOutput("pie_adultas_recria", height = "260px"),
                    div(class = "info-lbl", textOutput("txt_adultas")))
              ),
              fluidRow(
                box("Status Reproductivo (ordeno)", width = 4,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("pie_estatus_prod", height = "260px")),
                box("Lactaciones (Gestantes)", width = 4,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_lact_dist", height = "260px")),
                box("Status Vacas Secas", width = 4,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("pie_secas_status", height = "260px"))
              ),
              fluidRow(
                column(4, div(class = "kpi-big",
                              div(class = "val", textOutput("kpi_leche_prom")),
                              div(class = "lbl", "Leche Prom. 24h (kg)"))),
                column(4, div(class = "kpi-big",
                              div(class = "val", style = "color:#1a237e;",
                                  textOutput("kpi_leche_total")),
                              div(class = "lbl", "Leche Total del Dia (kg)"))),
                column(4,
                       fluidRow(
                         column(6, div(class = "kpi-sm",
                                       div(class = "val", textOutput("kpi_prenadas")),
                                       div(class = "lbl", "Prenadas"))),
                         column(6, div(class = "kpi-sm",
                                       div(class = "val", textOutput("kpi_inseminadas")),
                                       div(class = "lbl", "Inseminadas")))
                       ), br(),
                       fluidRow(
                         column(6, div(class = "kpi-sm",
                                       div(class = "val", textOutput("kpi_para_secar")),
                                       div(class = "lbl", "Para Secar"))),
                         column(6, div(class = "kpi-sm",
                                       div(class = "val", style = "color:#EF5350;",
                                           textOutput("kpi_problema")),
                                       div(class = "lbl", "Problema")))
                       )
                )
              )
      ),
      
      # -------------------------------------------------------
      tabItem("produccion",
              h2("Produccion de Leche", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_prod_prom",  width = 3),
                valueBoxOutput("vb_prod_max",   width = 3),
                valueBoxOutput("vb_prod_min",   width = 3),
                valueBoxOutput("vb_prod_total", width = 3)
              ),
              fluidRow(
                box("Distribucion Leche Total (kg/24h)", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("hist_leche", height = "330px")),
                box("Produccion Promedio por Grupo", width = 6,
                    solidHeader = TRUE, status = "success",
                    plotlyOutput("bar_prod_grupo", height = "330px"))
              ),
              fluidRow(
                box("Leche Total vs DIM (Curva Lactacion)", width = 6,
                    solidHeader = TRUE, status = "info",
                    plotlyOutput("scatter_leche_dim", height = "330px")),
                box("Top 20 Vacas por Produccion", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_top20", height = "330px"))
              ),
              fluidRow(
                box("Variacion Diaria por Grupo (kg)", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("box_variacion", height = "300px")),
                box("Vacas Subiendo vs Bajando por Grupo", width = 6,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("bar_variacion_pos_neg", height = "300px"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("mastitis",
              h2("Mastitis y Calidad de Leche (CCS)", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_mastitis",   width = 3),
                valueBoxOutput("vb_ccs_prom",     width = 3),
                valueBoxOutput("vb_ccs_alto",     width = 3),
                valueBoxOutput("vb_dias_enferma", width = 3)
              ),
              fluidRow(
                box("CCS (x1000) - Distribucion", width = 6,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("hist_ccs", height = "320px")),
                box("CCS Promedio por Grupo", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_ccs_grupo", height = "320px"))
              ),
              fluidRow(
                box("Mastitis - Dias Enfermedad", width = 6,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("hist_dias_enferma", height = "300px")),
                box("Mastitis: Leche 24h vs Dias Enferma", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("scatter_mast", height = "300px"))
              ),
              fluidRow(
                box("Tabla: Vacas con Mastitis", width = 12,
                    solidHeader = TRUE, DTOutput("dt_mastitis"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("reproduccion",
              h2("Estado Reproductivo", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_tasa_prenez", width = 3),
                valueBoxOutput("vb_n_gestantes", width = 3),
                valueBoxOutput("vb_n_insem_tab", width = 3),
                valueBoxOutput("vb_dias_abiert", width = 3)
              ),
              fluidRow(
                box("Status Reproductivo (ordeno)", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_reprod_full", height = "320px")),
                box("N Inseminaciones por Vaca", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_cant_insem", height = "320px"))
              ),
              fluidRow(
                box("Dias Abiertos por Localidad (Gestantes)", width = 6,
                    solidHeader = TRUE, status = "info",
                    plotlyOutput("box_dias_ab_gest", height = "300px")),
                box("Dias Gestacion vs Lactacion", width = 6,
                    solidHeader = TRUE, status = "success",
                    plotlyOutput("scatter_gest_lact", height = "300px"))
              ),
              fluidRow(
                box("Test de Prenez - Estatus", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_prenez_test", height = "280px")),
                box("Test de Prenez - Servicios", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_prenez_serv", height = "280px"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("secar",
              h2("Vacas para Secar", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_secar",         width = 4),
                valueBoxOutput("vb_secar_prod_prom", width = 4),
                valueBoxOutput("vb_secar_dias_prom", width = 4)
              ),
              fluidRow(
                box("Produccion Actual de Vacas para Secar", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("hist_secar_prod", height = "320px")),
                box("Dias al Secado (Top 30 mas urgentes)", width = 6,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("bar_secar_dias", height = "320px"))
              ),
              fluidRow(
                box("Tabla: Vacas para Secar", width = 12,
                    solidHeader = TRUE, DTOutput("dt_secar"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("tab_secas",
              h2("Vacas Secas", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_secas",         width = 4),
                valueBoxOutput("vb_secas_dias_prom", width = 4),
                valueBoxOutput("vb_secas_lact_prom", width = 4)
              ),
              fluidRow(
                box("Status de Vacas Secas", width = 4,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_secas_tab", height = "280px")),
                box("Dias Secada por Vaca", width = 8,
                    solidHeader = TRUE, status = "info",
                    plotlyOutput("bar_dias_seca", height = "280px"))
              ),
              fluidRow(
                box("Tabla: Vacas Secas", width = 12,
                    solidHeader = TRUE, DTOutput("dt_secas"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("parto",
              h2("Proximas al Parto", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_prox",         width = 4),
                valueBoxOutput("vb_prox_dias_prom", width = 4),
                valueBoxOutput("vb_prox_inminente", width = 4)
              ),
              fluidRow(
                box("Dias Faltantes para Parto", width = 12,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("bar_prox_parto", height = "370px"))
              ),
              fluidRow(
                box("Status", width = 4,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("pie_prox_estatus", height = "260px")),
                box("Tabla: Proximas al Parto", width = 8,
                    solidHeader = TRUE, DTOutput("dt_parto"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("tab_problema",
              h2("Vacas Problema", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_prob",    width = 4),
                valueBoxOutput("vb_prob_desc", width = 4),
                valueBoxOutput("vb_prob_abort",width = 4)
              ),
              fluidRow(
                box("Status de Vacas Problema", width = 5,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("pie_prob", height = "290px")),
                box("Produccion 24h por Vaca Problema", width = 7,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_prob_prod", height = "290px"))
              ),
              fluidRow(
                box("Tabla: Vacas Problema", width = 12,
                    solidHeader = TRUE, DTOutput("dt_problema"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("tab_vaquillas",
              h2("Vaquillas / Recria", class = "tab-title"),
              fluidRow(
                valueBoxOutput("vb_n_vaqs",      width = 3),
                valueBoxOutput("vb_vaq_edad",    width = 3),
                valueBoxOutput("vb_vaq_parto",   width = 3),
                valueBoxOutput("vb_vaq_preniez", width = 3)
              ),
              fluidRow(
                box("Distribucion de Edad (meses)", width = 6,
                    solidHeader = TRUE, status = "success",
                    plotlyOutput("hist_vaq_edad", height = "290px")),
                box("Categorias de Vaquillas", width = 6,
                    solidHeader = TRUE, status = "primary",
                    plotlyOutput("pie_vaq_categ", height = "290px"))
              ),
              fluidRow(
                box("Vaquillas para Parto - Dias Faltantes", width = 6,
                    solidHeader = TRUE, status = "danger",
                    plotlyOutput("bar_vaq_parto_dias", height = "290px")),
                box("Vaquillas en Prenez - N Inseminaciones", width = 6,
                    solidHeader = TRUE, status = "warning",
                    plotlyOutput("bar_vaq_insem", height = "290px"))
              ),
              fluidRow(
                box("Tabla: Vaquillas General", width = 12,
                    solidHeader = TRUE, DTOutput("dt_vaquillas"))
              )
      ),
      
      # -------------------------------------------------------
      tabItem("tablas",
              h2("Explorador de Datos", class = "tab-title"),
              fluidRow(
                box("Dataset", width = 12, solidHeader = TRUE, status = "primary",
                    fluidRow(
                      column(8,
                             selectInput("sel_tabla", "Seleccionar tabla:",
                                         choices = c(
                                           "Produccion"         = "produccion",
                                           "Mastitis"           = "mastitis",
                                           "Ordenio"            = "ordenio",
                                           "Inseminadas"        = "inseminadas",
                                           "Test de Prenez"     = "prenez",
                                           "Vacas Gestantes"    = "gestantes",
                                           "Vacas para Secar"   = "para_secar",
                                           "Vacas Secas"        = "secas",
                                           "Vacas Problema"     = "problema",
                                           "Proximas al Parto"  = "prox_parto",
                                           "Vaquillas General"  = "vaquillas",
                                           "Vaquillas al Parto" = "vaq_parto",
                                           "Vaquillas Prenez"   = "vaq_preniez"
                                         ), width = "100%")),
                      column(4, br(),
                             downloadButton("dl_csv", "Descargar CSV",
                                            style = "width:100%; background:#1976D2; color:white; border:none;"))
                    ))
              ),
              fluidRow(
                box("Datos", width = 12, solidHeader = TRUE, status = "primary",
                    DTOutput("dt_general"))
              )
      )
    )
  )
)

# =============================================================================
# SERVER
# =============================================================================

server <- function(input, output, session) {
  
  output$fecha_hdr <- renderText(format(Sys.Date(), "%d / %m / %Y"))
  
  observeEvent(input$reset_filtros, {
    updatePickerInput(session, "filtro_grupo", selected = grupos_disp)
    if (nrow(produccion) > 0)
      updateSliderInput(session, "filtro_dim",
                        value = c(0, max(produccion$DIM, na.rm = TRUE)))
  })
  
  # --- Reactivos ---
  prod_f <- reactive({
    df  <- produccion
    if (nrow(df) == 0) return(df)
    grp <- input$filtro_grupo
    if (!is.null(grp) && length(grp) > 0)
      df <- df %>% filter(as.character(Grupo) %in% grp)
    else return(df[0, ])
    dr <- input$filtro_dim
    if (!is.null(dr))
      df <- df %>% filter(DIM >= dr[1], DIM <= dr[2])
    df
  })
  
  est_prod <- reactive({
    df <- prod_f()
    if (nrow(df) == 0) return(df)
    df %>% mutate(cat_est = cat_estatus(Estatus))
  })
  
  # ==========================================================================
  # RESUMEN
  # ==========================================================================
  output$vb_total_hato <- renderValueBox({
    tot <- nrow(prod_f()) + nrow(secas) + nrow(vaquillas) +
      nrow(vaq_parto) + nrow(vaq_preniez)
    vbox_num(tot, "Total Hato (estimado)", "warehouse", "purple")
  })
  output$vb_en_ordeno    <- renderValueBox(vbox_num(nrow(prod_f()),   "Vacas en Ordeno", "cow",      "green"))
  output$vb_secas_hd     <- renderValueBox(vbox_num(nrow(secas),      "Vacas Secas",     "moon",     "orange"))
  output$vb_vaquillas_hd <- renderValueBox(
    vbox_num(nrow(vaquillas) + nrow(vaq_parto) + nrow(vaq_preniez),
             "Total Vaquillas", "seedling", "blue"))
  
  output$pie_prenadas <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    d <- df %>% mutate(cat = ifelse(cat_estatus(Estatus) == "Preñada", "PRENADA", "NO PRENADA")) %>% count(cat)
    make_pie(d$cat, d$n, c(COL$naranja, COL$celeste))
  })
  output$txt_prenadas <- renderText({
    df <- prod_f(); if (nrow(df) == 0) return("Sin datos.")
    n_p <- sum(cat_estatus(df$Estatus) == "Preñada")
    sprintf("De %d vacas en ordeno, %d prenadas (%.1f%%).", nrow(df), n_p, 100*n_p/nrow(df))
  })
  
  output$pie_ordeno_seca <- renderPlotly({
    n_o <- nrow(prod_f()); n_s <- nrow(secas)
    if (n_o + n_s == 0) return(empty_plot())
    make_pie(c("ORDENO","SECAS"), c(n_o, n_s), c(COL$verde, COL$amarillo))
  })
  output$txt_ordeno_seca <- renderText({
    n_o <- nrow(prod_f()); n_s <- nrow(secas); tot <- n_o + n_s
    if (tot == 0) return("Sin datos.")
    sprintf("%d vacas adultas: %d ordeno (%.0f%%), %d secas (%.0f%%).",
            tot, n_o, 100*n_o/tot, n_s, 100*n_s/tot)
  })
  
  output$pie_adultas_recria <- renderPlotly({
    n_ad <- nrow(prod_f()) + nrow(secas)
    n_re <- nrow(vaquillas) + nrow(vaq_parto) + nrow(vaq_preniez)
    if (n_ad + n_re == 0) return(empty_plot())
    make_pie(c("VACAS ADULTAS","RECRIA"), c(n_ad, n_re), c(COL$azul, COL$celeste))
  })
  output$txt_adultas <- renderText({
    n_ad <- nrow(prod_f()) + nrow(secas)
    n_re <- nrow(vaquillas) + nrow(vaq_parto) + nrow(vaq_preniez)
    tot  <- n_ad + n_re; if (tot == 0) return("Sin datos.")
    sprintf("Hato: %d animales. Adultas: %d (%.0f%%), Recria: %d (%.0f%%).",
            tot, n_ad, 100*n_ad/tot, n_re, 100*n_re/tot)
  })
  
  output$pie_estatus_prod <- renderPlotly({
    df <- est_prod(); if (nrow(df) == 0) return(empty_plot())
    d  <- df %>% count(cat_est)
    cs <- STATUS_COLORS[d$cat_est]; cs[is.na(cs)] <- "#9E9E9E"
    make_pie(d$cat_est, d$n, unname(cs))
  })
  
  output$pie_lact_dist <- renderPlotly({
    if (nrow(gestantes) == 0) return(empty_plot())
    d <- gestantes %>%
      mutate(cat_l = case_when(Lact_N == 1 ~ "LC 1", Lact_N == 2 ~ "LC 2", TRUE ~ "LC 3+")) %>%
      count(cat_l)
    make_pie(d$cat_l, d$n, c(COL$azul, COL$rojo, COL$amarillo))
  })
  
  output$pie_secas_status <- renderPlotly({
    if (nrow(secas) == 0) return(empty_plot())
    d <- secas %>%
      mutate(cat_s = case_when(
        grepl("Pre[nñ]|Gest", Estatus, ignore.case = TRUE) ~ "Seca Prenada",
        grepl("Insem",        Estatus, ignore.case = TRUE) ~ "Seca Insem",
        TRUE                                               ~ "Seca Vacia"
      )) %>% count(cat_s)
    make_pie(d$cat_s, d$n, c(COL$naranja, COL$morado, COL$celeste))
  })
  
  output$kpi_leche_prom  <- renderText(fmt(safe_mean(prod_f()$Leche_Total), 1))
  output$kpi_leche_total <- renderText(fmt(sum(prod_f()$Leche_Total, na.rm = TRUE), 0))
  output$kpi_prenadas    <- renderText({
    df <- est_prod(); if (nrow(df) == 0) return("0")
    as.character(sum(df$cat_est == "Preñada"))
  })
  output$kpi_inseminadas <- renderText(as.character(nrow(inseminadas)))
  output$kpi_para_secar  <- renderText(as.character(nrow(para_secar)))
  output$kpi_problema    <- renderText(as.character(nrow(problema)))
  
  # ==========================================================================
  # PRODUCCION
  # ==========================================================================
  output$vb_prod_prom  <- renderValueBox(valueBox(fmt(safe_mean(prod_f()$Leche_Total, 1), 1, " kg"), "Prom. Leche 24h",   icon("tint"),       color = "blue"))
  output$vb_prod_max   <- renderValueBox(valueBox(fmt(safe_max (prod_f()$Leche_Total, 1), 1, " kg"), "Max. Leche 24h",    icon("arrow-up"),   color = "green"))
  output$vb_prod_min   <- renderValueBox(valueBox(fmt(safe_min (prod_f()$Leche_Total, 1), 1, " kg"), "Min. Leche 24h",    icon("arrow-down"), color = "red"))
  output$vb_prod_total <- renderValueBox(valueBox(fmt(sum(prod_f()$Leche_Total, na.rm = TRUE), 0, " kg"), "Total Leche del Dia", icon("database"),   color = "purple"))
  
  output$hist_leche <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    plot_ly(df, x = ~Leche_Total, type = "histogram", nbinsx = 22,
            marker = list(color = COL$celeste, line = list(color = COL$azul, width = 1))) %>%
      layout(xaxis = list(title = "Leche Total 24h (kg)"), yaxis = list(title = "N Vacas")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_prod_grupo <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    d <- df %>% group_by(Grupo) %>%
      summarise(prom = round(mean(Leche_Total, na.rm = TRUE), 1), n = n(), .groups = "drop") %>%
      arrange(desc(prom))
    plot_ly(d, x = ~reorder(factor(Grupo), -prom), y = ~prom, type = "bar",
            text = ~paste0(prom, " kg (n=", n, ")"), textposition = "outside",
            marker = list(color = COL$verde, line = list(color = "#2E7D32", width = 1))) %>%
      layout(xaxis = list(title = "Grupo"), yaxis = list(title = "Leche Prom. (kg)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$scatter_leche_dim <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    plot_ly(df, x = ~DIM, y = ~Leche_Total,
            type = "scatter", mode = "markers",
            color = ~factor(Grupo),
            text  = ~paste0("Vaca: ", ID_Vaca, "<br>Grupo: ", Grupo,
                            "<br>DIM: ", DIM, "<br>Leche: ", Leche_Total, " kg"),
            hoverinfo = "text",
            marker = list(size = 8, opacity = 0.7, line = list(color = "white", width = 0.5))) %>%
      layout(xaxis = list(title = "Dias en Leche (DIM)"),
             yaxis = list(title = "Leche Total 24h (kg)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_top20 <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    d <- df %>% arrange(desc(Leche_Total)) %>% head(20)
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Leche_Total), y = ~Leche_Total,
            type = "bar", text = ~paste0(Leche_Total, " kg"), textposition = "outside",
            marker = list(color = COL$naranja, line = list(color = "#E65100", width = 1))) %>%
      layout(xaxis = list(title = "Vaca"), yaxis = list(title = "Leche 24h (kg)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$box_variacion <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    plot_ly(df, x = ~factor(Grupo), y = ~Variacion, type = "box", color = ~factor(Grupo)) %>%
      layout(xaxis = list(title = "Grupo"), yaxis = list(title = "Variacion (kg)"),
             showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_variacion_pos_neg <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    d <- df %>% mutate(dir = ifelse(Variacion >= 0, "Sube", "Baja")) %>%
      group_by(Grupo, dir) %>% summarise(n = n(), .groups = "drop")
    plot_ly(d, x = ~factor(Grupo), y = ~n, color = ~dir, type = "bar",
            colors = c("Sube" = COL$verde, "Baja" = COL$rojo)) %>%
      layout(barmode = "group",
             xaxis = list(title = "Grupo"), yaxis = list(title = "N Vacas")) %>%
      config(displayModeBar = FALSE)
  })
  
  # ==========================================================================
  # MASTITIS / CCS
  # ==========================================================================
  output$vb_n_mastitis   <- renderValueBox(vbox_num(nrow(mastitis), "Vacas en Mastitis", "vial", "red"))
  output$vb_ccs_prom     <- renderValueBox(valueBox(fmt(safe_mean(prod_f()$CCS, 0), 0), "CCS Prom. (x1000)", icon("flask"),    color = "orange"))
  output$vb_ccs_alto     <- renderValueBox({
    n <- if (nrow(prod_f()) > 0) sum(prod_f()$CCS > 200, na.rm = TRUE) else 0
    vbox_num(n, "CCS > 200 (alerta)", "exclamation-triangle", "red")
  })
  output$vb_dias_enferma <- renderValueBox(valueBox(fmt(safe_mean(mastitis$Dias_Enferma, 1), 1, " dias"), "Dias Enferma Prom.", icon("clock"), color = "purple"))
  
  output$hist_ccs <- renderPlotly({
    df <- prod_f()
    if (nrow(df) == 0 || all(is.na(df$CCS))) return(empty_plot())
    plot_ly(df, x = ~CCS, type = "histogram", nbinsx = 20,
            marker = list(color = COL$rojo, line = list(color = "#B71C1C", width = 1))) %>%
      layout(xaxis = list(title = "CCS (x1000)"), yaxis = list(title = "N Vacas"),
             shapes = list(list(type = "line", x0 = 200, x1 = 200, y0 = 0, y1 = 1,
                                yref = "paper", line = list(color = "orange", dash = "dash", width = 2))),
             annotations = list(list(x = 210, y = 0.95, xref = "x", yref = "paper",
                                     text = "Umbral 200", showarrow = FALSE,
                                     font = list(color = "orange", size = 11)))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_ccs_grupo <- renderPlotly({
    df <- prod_f(); if (nrow(df) == 0) return(empty_plot())
    d <- df %>% group_by(Grupo) %>%
      summarise(ccs_prom = round(mean(CCS, na.rm = TRUE), 0), n = n(), .groups = "drop") %>%
      arrange(desc(ccs_prom))
    plot_ly(d, x = ~reorder(factor(Grupo), -ccs_prom), y = ~ccs_prom, type = "bar",
            text = ~paste0(ccs_prom, " (n=", n, ")"), textposition = "outside",
            marker = list(color = ifelse(d$ccs_prom > 200, COL$rojo, COL$amarillo),
                          line  = list(color = "white", width = 1))) %>%
      layout(xaxis = list(title = "Grupo"), yaxis = list(title = "CCS Prom. (x1000)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$hist_dias_enferma <- renderPlotly({
    if (nrow(mastitis) == 0) return(empty_plot())
    plot_ly(mastitis, x = ~Dias_Enferma, type = "histogram", nbinsx = 15,
            marker = list(color = COL$rojo, line = list(color = "#B71C1C", width = 1))) %>%
      layout(xaxis = list(title = "Dias Enferma"), yaxis = list(title = "Frecuencia")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$scatter_mast <- renderPlotly({
    if (nrow(mastitis) == 0) return(empty_plot())
    plot_ly(mastitis, x = ~Dias_Enferma, y = ~Leche_24h,
            type = "scatter", mode = "markers", color = ~factor(Lact_N),
            text  = ~paste0("Vaca: ", ID_Vaca, "<br>Lact: ", Lact_N,
                            "<br>Dias enferma: ", Dias_Enferma,
                            "<br>Leche 24h: ", Leche_24h),
            hoverinfo = "text", marker = list(size = 9, opacity = 0.75)) %>%
      layout(xaxis = list(title = "Dias Enferma"), yaxis = list(title = "Leche 24h (kg)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_mastitis <- renderDT(datatable(mastitis, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # REPRODUCCION
  # ==========================================================================
  output$vb_tasa_prenez <- renderValueBox({
    df <- est_prod()
    if (nrow(df) == 0) return(vbox_num("N/A", "Tasa de Prenez", "heartbeat", "green"))
    n_p <- sum(df$cat_est == "Preñada")
    valueBox(paste0(round(100*n_p/nrow(df), 1), "%"), "Tasa Prenez (ordeno)",
             icon("heartbeat"), color = "green")
  })
  output$vb_n_gestantes <- renderValueBox(vbox_num(nrow(gestantes),  "Vacas Gestantes", "baby",     "blue"))
  output$vb_n_insem_tab <- renderValueBox(vbox_num(nrow(inseminadas),"Inseminadas",     "syringe",  "purple"))
  output$vb_dias_abiert <- renderValueBox(valueBox(fmt(safe_mean(gestantes$Dias_Abiertos, 0), 0, " dias"),
                                                   "Dias Abiertos Prom.", icon("calendar"), color = "orange"))
  
  output$pie_reprod_full <- renderPlotly({
    df <- est_prod(); if (nrow(df) == 0) return(empty_plot())
    d  <- df %>% count(cat_est)
    cs <- STATUS_COLORS[d$cat_est]; cs[is.na(cs)] <- "#9E9E9E"
    make_pie(d$cat_est, d$n, unname(cs))
  })
  
  output$bar_cant_insem <- renderPlotly({
    if (nrow(inseminadas) == 0) return(empty_plot())
    d <- inseminadas %>% count(Cant_Insem) %>% arrange(Cant_Insem)
    plot_ly(d, x = ~factor(Cant_Insem), y = ~n, type = "bar",
            text = ~n, textposition = "outside",
            marker = list(color = COL$morado, line = list(color = "#4A148C", width = 1))) %>%
      layout(xaxis = list(title = "N Inseminaciones"), yaxis = list(title = "N Vacas")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$box_dias_ab_gest <- renderPlotly({
    if (nrow(gestantes) == 0) return(empty_plot())
    plot_ly(gestantes, x = ~factor(Localidad), y = ~Dias_Abiertos,
            type = "box", color = ~factor(Localidad)) %>%
      layout(xaxis = list(title = "Localidad"), yaxis = list(title = "Dias Abiertos"),
             showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })
  
  output$scatter_gest_lact <- renderPlotly({
    if (nrow(gestantes) == 0) return(empty_plot())
    plot_ly(gestantes, x = ~Lact_N, y = ~Dias_Gestacion,
            type = "scatter", mode = "markers", color = ~factor(Lact_N),
            text  = ~paste0("Vaca: ", ID_Vaca, "<br>Lact: ", Lact_N,
                            "<br>Dias Gest: ", Dias_Gestacion,
                            "<br>Dias Abiertos: ", Dias_Abiertos),
            hoverinfo = "text", marker = list(size = 9, opacity = 0.75)) %>%
      layout(xaxis = list(title = "N Lactacion"), yaxis = list(title = "Dias de Gestacion"),
             showlegend = FALSE) %>%
      config(displayModeBar = FALSE)
  })
  
  output$pie_prenez_test <- renderPlotly({
    if (nrow(prenez) == 0) return(empty_plot())
    d <- prenez %>% count(Estatus)
    make_pie(d$Estatus, d$n)
  })
  
  output$bar_prenez_serv <- renderPlotly({
    if (nrow(prenez) == 0) return(empty_plot())
    d <- prenez %>% count(Servicios) %>% arrange(Servicios)
    plot_ly(d, x = ~factor(Servicios), y = ~n, type = "bar",
            text = ~n, textposition = "outside",
            marker = list(color = COL$celeste, line = list(color = COL$azul, width = 1))) %>%
      layout(xaxis = list(title = "N Servicios"), yaxis = list(title = "N Vacas")) %>%
      config(displayModeBar = FALSE)
  })
  
  # ==========================================================================
  # VACAS PARA SECAR
  # ==========================================================================
  output$vb_n_secar         <- renderValueBox(vbox_num(nrow(para_secar), "Para Secar", "hand-paper", "orange"))
  output$vb_secar_prod_prom <- renderValueBox(valueBox(fmt(safe_mean(para_secar$Prod_Actual, 1), 1, " kg"), "Prod. Prom. Actual",   icon("tint"),     color = "blue"))
  output$vb_secar_dias_prom <- renderValueBox(valueBox(fmt(safe_mean(para_secar$Dias_al_Secado, 0), 0, " dias"), "Dias al Secado Prom.", icon("calendar"), color = "purple"))
  
  output$hist_secar_prod <- renderPlotly({
    if (nrow(para_secar) == 0) return(empty_plot())
    plot_ly(para_secar, x = ~Prod_Actual, type = "histogram", nbinsx = 15,
            marker = list(color = COL$amarillo, line = list(color = "#E65100", width = 1))) %>%
      layout(xaxis = list(title = "Prod. Actual (kg)"), yaxis = list(title = "Frecuencia")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_secar_dias <- renderPlotly({
    if (nrow(para_secar) == 0) return(empty_plot())
    d <- para_secar %>% arrange(Dias_al_Secado) %>% head(30)
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Dias_al_Secado), y = ~Dias_al_Secado,
            type = "bar", text = ~Dias_al_Secado, textposition = "outside",
            marker = list(color = ifelse(d$Dias_al_Secado <= 0, COL$rojo, COL$verde),
                          line  = list(color = "white", width = 1))) %>%
      layout(xaxis = list(title = "Vaca"), yaxis = list(title = "Dias al Secado")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_secar <- renderDT(datatable(para_secar, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # VACAS SECAS
  # ==========================================================================
  output$vb_n_secas         <- renderValueBox(vbox_num(nrow(secas), "Vacas Secas", "moon", "orange"))
  output$vb_secas_dias_prom <- renderValueBox(valueBox(fmt(safe_mean(secas$Dias_Seca, 0), 0, " dias"), "Dias Secada Prom.", icon("clock"),    color = "blue"))
  output$vb_secas_lact_prom <- renderValueBox(valueBox(fmt(safe_mean(secas$Lact_N,   1), 1),           "Lactacion Prom.",  icon("list-ol"), color = "green"))
  
  output$pie_secas_tab <- renderPlotly({
    if (nrow(secas) == 0) return(empty_plot())
    d <- secas %>%
      mutate(cat_s = case_when(
        grepl("Pre[nñ]|Gest", Estatus, ignore.case = TRUE) ~ "Seca Prenada",
        grepl("Insem",        Estatus, ignore.case = TRUE) ~ "Seca Insem",
        TRUE                                               ~ "Seca Vacia"
      )) %>% count(cat_s)
    make_pie(d$cat_s, d$n, c(COL$naranja, COL$morado, COL$celeste))
  })
  
  output$bar_dias_seca <- renderPlotly({
    if (nrow(secas) == 0) return(empty_plot())
    d <- secas %>% arrange(Dias_Seca)
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Dias_Seca), y = ~Dias_Seca,
            type = "bar", text = ~Dias_Seca, textposition = "outside",
            marker = list(color = COL$naranja, line = list(color = "#E65100", width = 1))) %>%
      layout(xaxis = list(title = "Vaca"), yaxis = list(title = "Dias Secada")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_secas <- renderDT(datatable(secas, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # PROXIMAS AL PARTO
  # ==========================================================================
  output$vb_n_prox         <- renderValueBox(vbox_num(nrow(prox_parto), "Proximas al Parto", "baby", "red"))
  output$vb_prox_dias_prom <- renderValueBox(valueBox(fmt(safe_mean(prox_parto$Dias_Faltan, 0), 0, " dias"), "Dias Faltantes Prom.", icon("hourglass"), color = "blue"))
  output$vb_prox_inminente <- renderValueBox({
    n <- if (nrow(prox_parto) > 0) sum(prox_parto$Dias_Faltan <= 7, na.rm = TRUE) else 0
    vbox_num(n, "Parto en <= 7 dias", "exclamation", "red")
  })
  
  output$bar_prox_parto <- renderPlotly({
    if (nrow(prox_parto) == 0) return(empty_plot())
    d <- prox_parto %>% arrange(Dias_Faltan)
    etiq <- paste0(d$Dias_Faltan, " dias | ",
                   ifelse(is.na(d$Nombre) | d$Nombre == "", "", paste0(d$Nombre, " | ")),
                   d$Fecha_Parto_Est)
    cols <- case_when(
      d$Dias_Faltan <= 0  ~ "#B71C1C",
      d$Dias_Faltan <= 7  ~ COL$rojo,
      d$Dias_Faltan <= 21 ~ COL$amarillo,
      TRUE                ~ COL$verde
    )
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Dias_Faltan), y = ~Dias_Faltan,
            type = "bar", text = etiq, textposition = "outside",
            marker = list(color = cols, line = list(color = "white", width = 1))) %>%
      layout(xaxis = list(title = "Vaca"), yaxis = list(title = "Dias Faltantes"),
             annotations = list(list(
               text = "Rojo oscuro = vencido  |  Rojo = <=7d  |  Amarillo = <=21d  |  Verde = >21d",
               x = 0.5, y = 1.06, xref = "paper", yref = "paper",
               showarrow = FALSE, font = list(size = 11)
             ))) %>%
      config(displayModeBar = FALSE)
  })
  
  output$pie_prox_estatus <- renderPlotly({
    if (nrow(prox_parto) == 0) return(empty_plot())
    d <- prox_parto %>% count(Estatus)
    make_pie(d$Estatus, d$n)
  })
  
  output$dt_parto <- renderDT(datatable(prox_parto, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # VACAS PROBLEMA
  # ==========================================================================
  output$vb_n_prob    <- renderValueBox(vbox_num(nrow(problema), "Vacas Problema", "exclamation-triangle", "red"))
  output$vb_prob_desc <- renderValueBox({
    n <- if (nrow(problema) > 0) sum(grepl("Matar|DESC", problema$Estatus, ignore.case = TRUE)) else 0
    vbox_num(n, "Para Descarte", "skull", "red")
  })
  output$vb_prob_abort <- renderValueBox({
    n <- if (nrow(problema) > 0) sum(grepl("Abort", problema$Estatus, ignore.case = TRUE)) else 0
    vbox_num(n, "Abortos", "heart-broken", "orange")
  })
  
  output$pie_prob <- renderPlotly({
    if (nrow(problema) == 0) return(empty_plot())
    d <- problema %>% count(Estatus)
    make_pie(d$Estatus, d$n)
  })
  
  output$bar_prob_prod <- renderPlotly({
    if (nrow(problema) == 0) return(empty_plot())
    d <- problema %>% arrange(desc(Prod_24h))
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Prod_24h), y = ~Prod_24h,
            type = "bar", color = ~Estatus,
            text  = ~paste0(Prod_24h, " kg\n", Comentarios), hoverinfo = "text",
            textposition = "none") %>%
      layout(xaxis = list(title = "Vaca"), yaxis = list(title = "Produccion 24h (kg)")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_problema <- renderDT(datatable(problema, options = list(pageLength = 20, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # VAQUILLAS
  # ==========================================================================
  output$vb_n_vaqs      <- renderValueBox(vbox_num(nrow(vaquillas) + nrow(vaq_parto) + nrow(vaq_preniez), "Total Vaquillas", "seedling", "green"))
  output$vb_vaq_edad    <- renderValueBox(valueBox(fmt(safe_mean(vaquillas$Edad_Meses, 1), 1, " m"), "Edad Prom. (meses)", icon("calendar"), color = "blue"))
  output$vb_vaq_parto   <- renderValueBox(vbox_num(nrow(vaq_parto),   "Proximas al Parto", "baby",   "orange"))
  output$vb_vaq_preniez <- renderValueBox(vbox_num(nrow(vaq_preniez), "En Seg. Prenez",    "venus",  "purple"))
  
  output$hist_vaq_edad <- renderPlotly({
    if (nrow(vaquillas) == 0) return(empty_plot())
    plot_ly(vaquillas, x = ~Edad_Meses, type = "histogram", nbinsx = 12,
            marker = list(color = COL$verde, line = list(color = "#2E7D32", width = 1))) %>%
      layout(xaxis = list(title = "Edad (meses)"), yaxis = list(title = "N Vaquillas")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$pie_vaq_categ <- renderPlotly({
    if (nrow(vaquillas) == 0) return(empty_plot())
    d <- vaquillas %>% count(Categoria)
    make_pie(d$Categoria, d$n)
  })
  
  output$bar_vaq_parto_dias <- renderPlotly({
    if (nrow(vaq_parto) == 0) return(empty_plot())
    d <- vaq_parto %>% arrange(Dias_Faltan)
    plot_ly(d, x = ~reorder(factor(ID_Vaca), Dias_Faltan), y = ~Dias_Faltan,
            type = "bar", text = ~paste0(Dias_Faltan, " dias"), textposition = "outside",
            marker = list(color = ifelse(d$Dias_Faltan <= 0, COL$rojo, COL$celeste),
                          line  = list(color = "white", width = 1))) %>%
      layout(xaxis = list(title = "Vaquilla"), yaxis = list(title = "Dias Faltantes")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$bar_vaq_insem <- renderPlotly({
    if (nrow(vaq_preniez) == 0) return(empty_plot())
    d <- vaq_preniez %>% count(Nro_Inseminaciones) %>% arrange(Nro_Inseminaciones)
    plot_ly(d, x = ~factor(Nro_Inseminaciones), y = ~n, type = "bar",
            text = ~n, textposition = "outside",
            marker = list(color = COL$morado, line = list(color = "#4A148C", width = 1))) %>%
      layout(xaxis = list(title = "N Inseminaciones"), yaxis = list(title = "N Vaquillas")) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_vaquillas <- renderDT(datatable(vaquillas, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE))
  
  # ==========================================================================
  # TABLAS
  # ==========================================================================
  df_sel <- reactive({
    switch(input$sel_tabla,
           "produccion"  = produccion,
           "mastitis"    = mastitis,
           "ordenio"     = ordenio,
           "inseminadas" = inseminadas,
           "prenez"      = prenez,
           "gestantes"   = gestantes,
           "para_secar"  = para_secar,
           "secas"       = secas,
           "problema"    = problema,
           "prox_parto"  = prox_parto,
           "vaquillas"   = vaquillas,
           "vaq_parto"   = vaq_parto,
           "vaq_preniez" = vaq_preniez,
           tibble()
    )
  })
  
  output$dt_general <- renderDT(
    datatable(df_sel(),
              options = list(pageLength = 20, scrollX = TRUE, dom = "Bfrtip"),
              rownames = FALSE, filter = "top"))
  
  output$dl_csv <- downloadHandler(
    filename = function() paste0(input$sel_tabla, "_", format(Sys.Date(), "%Y%m%d"), ".csv"),
    content  = function(file) write_csv(df_sel(), file)
  )
}

# =============================================================================
shinyApp(ui, server)