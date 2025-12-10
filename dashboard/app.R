# app. -------------------------------------------------------------
library(shiny)
library(bs4Dash)
library(DT)
library(tibble)

# Decirle a Shiny que sirva los archivos de la carpeta "www" bajo la ruta "/img"
addResourcePath("img", "www")

#=====================================================
# 1. Tablas (tibbles) con los resultados del trabajo
#=====================================================

# Tabla: resumen_periodos (Tabla resumen-periodos del LaTeX)
resumen_periodos <- tibble(
  Periodo                      = c("2010-2014", "2015-2019", "2020-2024"),
  `Países totales`             = c(216, 216, 216),
  `Con ≥1 indicador núcleo`    = c(214, 214, 214),
  `Con núcleo completo`        = c(183, 182, 157),
  `Proporción núcleo completo` = c(0.8472, 0.8426, 0.7269)
)

# Tabla: salud_ingreso_periodo (Tabla salud-ingreso-periodo)
salud_ingreso <- tibble(
  Periodo = c(
    rep("2010-2014", 4),
    rep("2015-2019", 4),
    rep("2020-2024", 4)
  ),
  `Grupo de ingreso` = rep(
    c("Bajo ingreso", "Ingreso medio-bajo",
      "Ingreso medio-alto", "Alto ingreso"),
    times = 3
  ),
  Países = c(26, 51, 54, 85,
             26, 51, 54, 85,
             26, 51, 54, 85),
  `Mortalidad <5 (por 1 000)` = c(
    87.7, 51.1, 22.4, 7.9,
    79.4, 43.0, 19.5, 7.0,
    68.4, 37.4, 17.6, 6.3
  ),
  `Esperanza de vida (años)` = c(
    59.8, 65.5, 71.8, 78.4,
    61.1, 67.2, 72.9, 79.1,
    62.8, 67.8, 72.6, 79.0
  ),
  `Vacunación DPT (%)` = c(
    77.1, 85.3, 91.0, 95.3,
    77.4, 84.6, 89.6, 95.2,
    75.6, 81.9, 86.6, 94.2
  ),
  `Saneamiento básico (%)` = c(
    28.9, 54.8, 84.4, 95.6,
    33.1, 60.2, 86.9, 95.7,
    35.6, 65.0, 88.5, 96.3
  ),
  `Agua potable segura (%)` = c(
    18.4, 42.3, 65.6, 95.7,
    20.6, 46.4, 67.4, 95.7,
    22.2, 48.6, 66.5, 96.1
  )
)

# Tabla: desarrollo_ingreso_periodo (Tabla desarrollo-ingreso-periodo)
desarrollo_ingreso <- tibble(
  Periodo = c(
    rep("2010-2014", 4),
    rep("2015-2019", 4),
    rep("2020-2024", 4)
  ),
  `Grupo de ingreso` = rep(
    c("Bajo ingreso", "Ingreso medio-bajo",
      "Ingreso medio-alto", "Alto ingreso"),
    times = 3
  ),
  Países = c(26, 51, 54, 85,
             26, 51, 54, 85,
             26, 51, 54, 85),
  `Años esperados de escolaridad` = c(
    8.8, 11.3, 14.0, 15.6,
    9.2, 11.4, 14.6, 16.5,
    NA,  NA,   NA,   NA
  ),
  `Médicos por 1 000 hab.` = c(
    0.09, 0.83, 2.47, 3.18,
    0.11, 0.82, 2.34, 3.46,
    0.11, 0.22, 2.00, 3.58
  ),
  `Gasto salud (% PIB)` = c(
    5.7, 5.2, 6.2, 7.4,
    6.3, 5.1, 6.6, 7.7,
    6.8, 5.6, 7.1, 8.5
  ),
  `Gasto salud per cápita (USD)` = c(
    40,  120,  399, 2829,
    39,  126,  435, 2857,
    42,  140,  496, 3434
  ),
  `Uso de Internet (%)` = c(
    5.1, 16.8, 34.5, 70.3,
    12.8, 32.9, 55.7, 82.2,
    21.1, 52.7, 76.1, 90.5
  )
)

# Tabla: perfiles_medias (Tabla perfiles-medias)
perfiles_medias <- tibble(
  Perfil = c(
    "Perfil 1: desarrollo muy bajo",
    "Perfil 2: desarrollo medio-bajo",
    "Perfil 3: desarrollo medio-alto",
    "Perfil 4: desarrollo muy alto"
  ),
  n = c(82, 117, 240, 83),
  `Mortalidad <5 (por 1 000)` = c(86.8, 39.5, 13.1, 3.8),
  `Esperanza de vida (años)`  = c(59.5, 66.8, 75.0, 82.1),
  `Vacunación DPT (%)`        = c(71.3, 85.3, 93.5, 95.0),
  `Saneamiento básico (%)`    = c(28.1, 61.4, 92.4, 99.0),
  `Gasto salud (% PIB)`       = c(5.5, 5.5, 6.5, 9.4),
  `Gasto salud per cápita (USD)` = c(  62.8,  158.6,  719.5, 5181.4),
  `Uso de Internet (%)`       = c(14.1, 30.0, 64.6, 88.7),
  `PIB per cápita (USD)`      = c(1493.5, 2851.4, 12111.6, 60639.3)
)

# Tabla: perfiles_ingreso (Tabla perfiles-ingreso)
perfiles_ingreso <- tibble(
  Perfil = c(
    "Perfil 1: desarrollo muy bajo",
    "Perfil 2: desarrollo medio-bajo",
    "Perfil 3: desarrollo medio-alto",
    "Perfil 4: desarrollo muy alto"
  ),
  `Bajo ingreso (%)`       = c(54, 13,  0,   0),
  `Ingreso medio-bajo (%)` = c(43, 60, 16,   0),
  `Ingreso medio-alto (%)` = c( 4, 26, 47,   0),
  `Alto ingreso (%)`       = c( 0,  1, 38, 100)
)

# Tabla: r2_modelos (igual que en el texto)
r2_modelos <- tibble(
  Modelo = c(
    "Variables originales",
    "Componentes principales (CP1, CP2)"
  ),
  R2          = c(0.798, 0.907),
  R2_ajustado = c(0.796, 0.907)
)

#=====================================================
# 2. UI: bs4DashPage con header, sidebar y body
#=====================================================

# UI ####
ui <- bs4DashPage(
  title = "Parcial 3 EDM - Dashboard",
  
  header = bs4DashNavbar(
    skin   = "dark",
    status = "primary",
    border = TRUE,
    title  = span(
      "Parcial 3 EDM",
      style = "font-weight:600; letter-spacing:0.03em; color:#FFFFFF;"
    )
  ),
  
  sidebar = bs4DashSidebar(
    skin       = "dark",
    status     = "primary",
    title      = "Navegación",
    brandColor = "primary",
    elevation  = 3,
    bs4SidebarMenu(
      id = "sidebar",
      bs4SidebarMenuItem("Introducción", tabName = "intro", icon = icon("home")),
      bs4SidebarMenuItem("Objetivo 1",  tabName = "obj1",  icon = icon("database")),
      bs4SidebarMenuItem("Objetivo 2",  tabName = "obj2",  icon = icon("chart-line")),
      bs4SidebarMenuItem("Objetivo 3",  tabName = "obj3",  icon = icon("project-diagram")),
      bs4SidebarMenuItem("Objetivo 4",  tabName = "obj4",  icon = icon("layer-group")),
      bs4SidebarMenuItem("Objetivo 5",  tabName = "obj5",  icon = icon("users")),
      bs4SidebarMenuItem("Objetivo 6",  tabName = "obj6",  icon = icon("calendar-alt")),
      bs4SidebarMenuItem("Objetivo 7",  tabName = "obj7",  icon = icon("chart-bar"))
    )
  ),
  
  body = bs4DashBody(
    tags$head(
      tags$style(HTML("
        body {
          background: #020617;
        }
        .content-wrapper,
        .content-wrapper > .content {
          background: radial-gradient(circle at top left, #0b1633 0, #020617 45%, #00010b 100%);
          color: #e5e7eb;
        }
        .main-header.navbar {
          box-shadow: 0 10px 24px rgba(0,0,0,0.45);
        }
        .main-sidebar {
          background: linear-gradient(180deg, #020617, #020b2a);
        }
        .brand-link {
          background: #020617 !important;
        }
        .sidebar .nav-link {
          font-size: 0.9rem;
        }
        .sidebar-dark-primary .nav-sidebar > .nav-item > .nav-link.active {
          background: linear-gradient(90deg,#0d47a1,#3b82f6);
          color: #f9fafb;
          box-shadow: 0 10px 20px rgba(15,23,42,0.7);
        }
        .card {
          background: rgba(15,23,42,0.96);
          border-radius: 16px;
          border: 1px solid rgba(148,163,184,0.20);
          box-shadow: 0 20px 40px rgba(15,23,42,0.9);
        }
        .card-header {
          border-bottom: 1px solid rgba(148,163,184,0.25);
        }
        h2, h3 {
          font-weight: 600;
          color: #FFFFFF;
        }
        p, .small {
          color: #cbd5f5;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button {
          background: transparent;
          border: none !important;
          color: #93c5fd !important;
        }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current {
          background: #1d4ed8 !important;
          border-radius: 999px !important;
          color: #f9fafb !important;
        }
        .dataTables_wrapper .dataTables_length label,
        .dataTables_wrapper .dataTables_filter label {
          color: #e5e7eb;
        }
        table.dataTable tbody tr {
          background-color: rgba(15,23,42,0.95);
        }
        table.dataTable tbody td {
          color: #cbd5f5;
        }
        table.dataTable thead th {
          color: #f9fafb;
        }
        /* Centrar todas las imágenes dentro de las tarjetas */
        .card img {
          display: block;
          margin-left: auto;
          margin-right: auto;
        }
      "))
    ),
    
    bs4TabItems(
      bs4TabItem(
        tabName = "intro",
        bs4Card(
          title = "Introducción",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Este dashboard resume los resultados del análisis multivariado de indicadores de salud infantil y desarrollo extraídos de los World Development Indicators (2010–2024)."),
          p("Usa el menú lateral para navegar por los objetivos del estudio. En cada pestaña encontrarás las figuras clave y tablas-resumen listas para exponer.")
        )
      ),
      
      bs4TabItem(
        tabName = "obj1",
        bs4Card(
          title = "Objetivo 1: Construcción de la base quinquenal",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se construyó una base país–periodo (2010–2014, 2015–2019, 2020–2024), excluyendo agregados regionales y clasificando los países por grupo de ingreso y continente."),
          p("La siguiente tabla resume la cobertura de los indicadores núcleo en cada periodo:"),
          br(),
          DTOutput("tab_resumen_periodos")
        )
      ),
      
      bs4TabItem(
        tabName = "obj2",
        bs4Card(
          title = "Objetivo 2: Gradientes por ingreso",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se describieron los gradientes de mortalidad infantil, esperanza de vida, vacunación y WASH entre grupos de ingreso y periodos."),
          fluidRow(
            column(
              width = 6,
              tags$img(
                src   = "img/fig_mort_men5_ingreso_periodo.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Figura: Distribución de la mortalidad <5 años por ingreso y periodo.")
            ),
            column(
              width = 6,
              tags$img(
                src   = "img/fig_espvida_ingreso_periodo.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Figura: Distribución de la esperanza de vida por ingreso y periodo.")
            )
          ),
          br(),
          h3("Promedios de salud y prevención"),
          DTOutput("tab_salud_ingreso"),
          br(),
          h3("Indicadores de desarrollo (educativo, sanitario, económico y tecnológico)"),
          DTOutput("tab_desarrollo_ingreso")
        )
      ),
      
      bs4TabItem(
        tabName = "obj3",
        bs4Card(
          title = "Objetivo 3: Relaciones bivariadas",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se analizaron las correlaciones entre mortalidad infantil, esperanza de vida y los indicadores de prevención y desarrollo."),
          fluidRow(column(width = 1),
            column(
              width = 10,
              tags$img(
                src   = "img/fig_disp_mort_espvida_ingreso_periodo.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Mortalidad <5 vs esperanza de vida, coloreado por grupo de ingreso."), column(width = 2)
            ),column(width = 1),column(width = 1),
            column(
              width = 10,
              tags$img(
                src   = "img/fig_disp_wash_ingreso_periodo.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Saneamiento básico vs acceso a agua potable segura (componente WASH).")
            )
          ),
          br(),
          h3("Resumen de correlaciones clave"),
          tags$ul(
            tags$li("Mortalidad infantil vs esperanza de vida: correlación negativa muy fuerte (|ρ| ≈ 0,9)."),
            tags$li("Mortalidad infantil vs vacunación DPT: correlación negativa importante (|ρ| ≈ 0,7)."),
            tags$li("Mortalidad infantil vs saneamiento: correlación negativa fuerte (|ρ| ≈ 0,8)."),
            tags$li("Saneamiento vs agua potable segura: correlación positiva alta (ρ ≈ 0,8).")
          )
        )
      ),
      
      bs4TabItem(
        tabName = "obj4",
        bs4Card(
          title = "Objetivo 4: Análisis de componentes principales (PCA)",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se aplicó un PCA sobre ocho indicadores núcleo para sintetizar el desarrollo sanitario, preventivo, económico y tecnológico."),
          fluidRow(
            column(
              width = 6,
              tags$img(
                src   = "img/fig_pca_var_cum.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Proporción de varianza explicada acumulada por las componentes.")
            ),
            column(
              width = 6,
              tags$img(
                src   = "img/fig_pca_scree.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Gráfico de sedimentación (autovalores, criterio de Kaiser).")
            )
          ),
          br(),
          fluidRow(column(width = 3),
            column(
              width = 6,
              tags$img(
                src   = "img/fig_pca_var.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Círculo de correlaciones (CP1–CP2).")
            ),column(width = 3), column(width = 1),
            column(
              width = 10,
              tags$img(
                src   = "img/fig_pca_ind_ingreso.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Mapa factorial de países por grupo de ingreso en el plano CP1–CP2.")
            )
          ),
          br(),
          p("Interpretación rápida:"),
          tags$ul(
            tags$li("CP1: eje principal de desarrollo sanitario y económico (alta esperanza de vida, baja mortalidad infantil, mayor saneamiento, gasto en salud, PIB e Internet)."),
            tags$li("CP2: eje de esfuerzo relativo en salud, contraponiendo gasto en salud como % del PIB frente a niveles absolutos de PIB y gasto per cápita.")
          )
        )
      ),
      
      bs4TabItem(
        tabName = "obj5",
        bs4Card(
          title = "Objetivo 5: Perfiles de desarrollo",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se clasificaron las combinaciones país–periodo en perfiles de desarrollo sanitario y preventivo a partir de las componentes principales."),
          tags$img(
            src   = "img/fig_pca_ind_perfil.png",
            width = "100%",
            style = "border-radius:12px; margin-bottom:1rem;"
          ),
          h3("Promedios por perfil"),
          DTOutput("tab_perfiles_medias"),
          br(),
          h3("Distribución de grupos de ingreso dentro de cada perfil"),
          DTOutput("tab_perfiles_ingreso")
        )
      ),
      
      bs4TabItem(
        tabName = "obj6",
        bs4Card(
          title = "Objetivo 6: Cambios en 2020–2024 frente a periodos previos",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se compararon los quinquenios 2010–2014, 2015–2019 y 2020–2024, con foco en mortalidad infantil y vacunación DPT."),
          fluidRow(
            column(
              width = 6,
              tags$img(
                src   = "img/fig_tend_mort_ingreso.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Evolución de la mortalidad <5 años por grupo de ingreso.")
            ),
            column(
              width = 6,
              tags$img(
                src   = "img/fig_tend_dpt_ingreso.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Evolución de la cobertura de vacunación DPT por grupo de ingreso.")
            )
          ),
          br(),
          p("En todos los niveles de ingreso, la mortalidad infantil sigue disminuyendo, aunque la velocidad de mejora se desacelera en 2020–2024."),
          p("La vacunación DPT presenta un leve retroceso posterior a la pandemia, mientras que los componentes de WASH y la conectividad continúan mejorando.")
        )
      ),
      
      bs4TabItem(
        tabName = "obj7",
        bs4Card(
          title = "Objetivo 7: Modelos lineales múltiples",
          width = 12,
          status = "primary",
          solidHeader = TRUE,
          p("Se comparó un modelo lineal múltiple con variables originales y un modelo que usa solo las componentes CP1 y CP2."),
          h3("Comparación de R² y R² ajustado"),
          DTOutput("tab_r2"),
          br(),
          fluidRow(
            column(
              width = 6,
              tags$img(
                src   = "img/fig_lm_mort_orig_fit.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Modelo con variables originales: mortalidad observada vs ajustada.")
            ),
            column(
              width = 6,
              tags$img(
                src   = "img/fig_lm_mort_pca_fit.png",
                width = "100%",
                style = "border-radius:12px;"
              ),
              tags$small("Modelo con CP1–CP2: mortalidad observada vs ajustada.")
            )
          ),
          br(),
          p("El modelo con variables originales explica cerca del 80% de la variabilidad de la mortalidad infantil."),
          p("Al utilizar únicamente CP1 y CP2, el R² sube a 0,91, reduciendo la variabilidad no explicada de ~20% a ~9% y obteniendo un modelo más parsimonioso.")
        )
      )
    )
  )
)

#=====================================================
# 3. SERVER: renderDT para cada tabla
#=====================================================

server <- function(input, output, session) {
  
  output$tab_resumen_periodos <- renderDT({
    datatable(
      resumen_periodos,
      rownames = FALSE,
      options = list(pageLength = 5)
    )
  })
  
  output$tab_salud_ingreso <- renderDT({
    datatable(
      salud_ingreso,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  output$tab_desarrollo_ingreso <- renderDT({
    datatable(
      desarrollo_ingreso,
      rownames = FALSE,
      options = list(pageLength = 10, scrollX = TRUE)
    )
  })
  
  output$tab_perfiles_medias <- renderDT({
    datatable(
      perfiles_medias,
      rownames = FALSE,
      options = list(pageLength = 5, scrollX = TRUE)
    )
  })
  
  output$tab_perfiles_ingreso <- renderDT({
    datatable(
      perfiles_ingreso,
      rownames = FALSE,
      options = list(pageLength = 5)
    )
  })
  
  output$tab_r2 <- renderDT({
    datatable(
      r2_modelos,
      rownames = FALSE,
      options = list(dom = "t")
    )
  })
}

# Lanzar app ---------------------------------------------------------
shinyApp(ui, server)


