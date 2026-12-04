# DermAppVisual.DSNeuralRNAS - App Shiny operativa para despliegue v0.2.6.1
# Alcance: exploratorio computacional no clinico.
# Carpeta limpia para shinyapps.io: no requiere base de imagenes DERM12345.

options(shiny.maxRequestSize = 25 * 1024^2)

library(shiny)

# Carga local de funciones del proyecto sin depender de instalar el paquete.
r_dir <- file.path(getwd(), "R")
if (!dir.exists(r_dir)) {
  r_dir <- file.path(dirname(getwd()), "R")
}
r_files <- list.files(r_dir, pattern = "^[0-9].*\\.R$", full.names = TRUE)
r_files <- sort(r_files)
for (f in r_files) {
  source(f, local = FALSE, encoding = "UTF-8")
}

ruta_base_defecto <- "modelos/modelo_dermappvisual_base_completa_png128_v021.rds"
ruta_operativo_defecto <- "modelos/modelo_dermappvisual_operativo_desbalance_v024.rds"

css_dermapp <- "
:root {
  --azul-profundo: #14304a;
  --azul-texto: #193957;
  --azul-medio: #2f6f9f;
  --azul-suave: #dceef8;
  --celeste: #eaf6fb;
  --verde-pastel: #dff3ea;
  --verde-borde: #88c9a1;
  --rojo-pastel: #fae1e5;
  --rojo-borde: #e9a1aa;
  --ambar-pastel: #fff4d9;
  --ambar-borde: #e6b45f;
  --gris-fondo: #f6f8fb;
  --gris-card: #ffffff;
  --gris-borde: #d8e2ec;
  --gris-suave: #eef3f7;
  --texto: #182434;
  --texto-sec: #526173;
}
* { box-sizing: border-box; }
body {
  background: var(--gris-fondo);
  color: var(--texto);
  font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
  line-height: 1.42;
}
.container-fluid { max-width: 1440px; }
.app-header {
  background: linear-gradient(135deg, #14304a 0%, #2f6f9f 58%, #9bd3e8 100%);
  color: white;
  padding: 24px 28px;
  border-radius: 20px;
  margin: 16px 0 18px 0;
  box-shadow: 0 10px 28px rgba(20,48,74,0.20);
}
.app-header h2 { margin: 0; font-weight: 800; letter-spacing: 0.2px; }
.app-header p { margin: 8px 0 0 0; font-size: 15px; opacity: 0.96; }
.scope-box {
  padding: 13px 15px;
  background: var(--ambar-pastel);
  border-left: 6px solid var(--ambar-borde);
  border-radius: 14px;
  margin-bottom: 16px;
  color: #273142;
}
.sidebar-panel, .well {
  background: white !important;
  border: 1px solid var(--gris-borde) !important;
  border-radius: 18px !important;
  box-shadow: 0 5px 18px rgba(20,48,74,0.07);
}
.sidebar-panel h4 { color: var(--azul-profundo); font-weight: 800; }
.nav-tabs > li > a { color: var(--azul-profundo); font-weight: 700; border-radius: 12px 12px 0 0; }
.nav-tabs > li.active > a,
.nav-tabs > li.active > a:hover,
.nav-tabs > li.active > a:focus {
  color: var(--azul-profundo);
  border-top: 4px solid var(--azul-medio);
  background: white;
}
.btn-primary, .btn-default.action-button {
  border-radius: 11px;
  font-weight: 700;
  white-space: normal;
}
#cargar { background: var(--azul-medio); color: white; border-color: var(--azul-medio); }
#evaluar { background: #2f8f6b; color: white; border-color: #2f8f6b; width: 100%; margin-top: 6px; }
#diagnosticar { background: #f7fbff; color: var(--azul-profundo); border-color: var(--gris-borde); }
.card-soft {
  background: var(--gris-card);
  border: 1px solid var(--gris-borde);
  border-radius: 18px;
  padding: 16px;
  margin-bottom: 14px;
  box-shadow: 0 5px 18px rgba(20,48,74,0.06);
  overflow-wrap: anywhere;
}
.card-blue { border-left: 7px solid #8ecae6; }
.card-green { border-left: 7px solid var(--verde-borde); }
.card-red { border-left: 7px solid var(--rojo-borde); }
.card-title { color: var(--azul-profundo); font-weight: 800; font-size: 18px; margin-bottom: 10px; }
.table-wrap { width: 100%; overflow-x: auto; }
table {
  background: white;
  color: var(--texto);
  width: 100%;
  max-width: 100%;
  table-layout: auto;
  border-collapse: collapse;
}
th {
  color: var(--azul-profundo);
  background: #edf6fb;
  font-weight: 800;
}
td, th {
  padding: 7px 9px !important;
  border-color: #e4edf4 !important;
  vertical-align: top !important;
  overflow-wrap: anywhere;
  word-break: break-word;
}
pre {
  background: #f8fbfd;
  border: 1px solid var(--gris-borde);
  color: #17202a;
  border-radius: 14px;
  white-space: pre-wrap;
  word-break: break-word;
  overflow-x: auto;
  max-width: 100%;
}
.form-control { border-radius: 10px; }
.small-note { color: var(--texto-sec); font-size: 12px; }
.decision-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(170px, 1fr));
  gap: 12px;
  margin-bottom: 12px;
}
.metric-card {
  border: 1px solid var(--gris-borde);
  border-radius: 16px;
  padding: 13px 14px;
  background: #ffffff;
  min-height: 84px;
  box-shadow: 0 3px 12px rgba(20,48,74,0.05);
}
.metric-card .label {
  display: block;
  color: var(--texto-sec);
  font-size: 12px;
  font-weight: 800;
  text-transform: uppercase;
  letter-spacing: .03em;
  margin-bottom: 5px;
}
.metric-card .value {
  display: block;
  color: var(--azul-texto);
  font-size: 22px;
  font-weight: 850;
  overflow-wrap: anywhere;
}
.metric-card .value-small { font-size: 15px; line-height: 1.28; font-weight: 750; }
.badge-decision {
  display: inline-block;
  padding: 7px 11px;
  border-radius: 999px;
  font-weight: 850;
  font-size: 14px;
  overflow-wrap: anywhere;
}
.badge-ok { background: var(--verde-pastel); color: #155b3c; border: 1px solid var(--verde-borde); }
.badge-review { background: var(--rojo-pastel); color: #7b2630; border: 1px solid var(--rojo-borde); }
.badge-neutral { background: var(--azul-suave); color: var(--azul-profundo); border: 1px solid #9bcce5; }
.decision-note {
  background: var(--celeste);
  border: 1px solid #b8dceb;
  border-left: 6px solid var(--azul-medio);
  border-radius: 16px;
  padding: 12px 14px;
  color: var(--texto);
  margin: 8px 0 12px 0;
  overflow-wrap: anywhere;
}
.vertical-table table { table-layout: fixed; }
.vertical-table td:first-child { width: 35%; color: var(--azul-profundo); font-weight: 800; }
.vertical-table td:last-child { width: 65%; color: var(--texto); }
.image-box img { border-radius: 16px; border: 1px solid var(--gris-borde); box-shadow: 0 6px 18px rgba(20,48,74,0.12); }
"


ui <- fluidPage(
  tags$head(tags$style(HTML(css_dermapp))),
  div(
    class = "app-header",
    h2("DermAppVisual.DSNeuralRNAS"),
    p("Modelo operativo de coherencia visual multirrepresentacional sobre PNG 128 x 128")
  ),
  div(
    class = "scope-box",
    strong("Alcance: "),
    "revisión computacional exploratoria. No constituye diagnóstico clínico ni reemplaza evaluación médica especializada."
  ),
  sidebarLayout(
    sidebarPanel(
      class = "sidebar-panel",
      h4("Modelos RDS"),
      p(class = "small-note", "Puede usar las rutas por defecto o subir directamente los archivos .rds."),
      textInput("ruta_base", "Ruta modelo base completa v0.2.1", value = ruta_base_defecto),
      fileInput("modelo_base_rds", "O subir modelo base .rds", accept = c(".rds")),
      textInput("ruta_operativo", "Ruta modelo operativo v0.2.4", value = ruta_operativo_defecto),
      fileInput("modelo_operativo_rds", "O subir modelo operativo .rds", accept = c(".rds")),
      selectInput(
        "perfil",
        "Perfil operativo para imagen subida",
        choices = c("auto", "balanceado", "sensible", "estricto"),
        selected = "auto"
      ),
      fluidRow(
        column(6, actionButton("diagnosticar", "Revisar rutas")),
        column(6, actionButton("cargar", "Cargar modelos"))
      ),
      hr(),
      h4("Revisión individual"),
      fileInput("archivo", "Subir imagen PNG, JPG o JPEG", accept = c(".png", ".jpg", ".jpeg")),
      checkboxInput("conservar", "Conservar aspecto al convertir a PNG 128x128", value = TRUE),
      actionButton("evaluar", "Revisar imagen"),
      hr(),
      p(class = "small-note", "La imagen se convierte internamente a PNG 128x128 antes de extraer rasgos visuales.")
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Carga y test operativo",
          br(),
          div(class = "card-soft card-blue", div(class = "card-title", "Estado de carga"), verbatimTextOutput("estado_modelo")),
          div(class = "card-soft", div(class = "card-title", "Diagnóstico de rutas"), tableOutput("tabla_rutas")),
          div(class = "card-soft card-green", div(class = "card-title", "Resumen test operativo"), tableOutput("tabla_resumen_test")),
          fluidRow(
            column(4, div(class = "card-soft", div(class = "card-title", "Matriz global"), tableOutput("matriz_global"))),
            column(4, div(class = "card-soft card-green", div(class = "card-title", "Decisión aceptada"), tableOutput("matriz_aceptadas"))),
            column(4, div(class = "card-soft card-red", div(class = "card-title", "Frontera revisión"), tableOutput("matriz_frontera")))
          )
        ),
        tabPanel(
          "Revisar imagen",
          br(),
          fluidRow(
            column(4, div(class = "card-soft card-blue image-box", div(class = "card-title", "PNG operativo 128x128"), imageOutput("imagen_png128"))),
            column(8, div(class = "card-soft card-green", div(class = "card-title", "Decisión computacional"), uiOutput("decision_cards")))
          ),
          div(class = "card-soft vertical-table", div(class = "card-title", "Detalle de decisión"), tableOutput("tabla_decision_vertical")),
          div(class = "card-soft", div(class = "card-title", "Evidencia por familias visuales"), div(class = "table-wrap", tableOutput("tabla_familias"))),
          div(class = "card-soft", div(class = "card-title", "Reporte de revisión individual"), verbatimTextOutput("reporte_imagen"))
        ),
        tabPanel(
          "Reporte técnico del modelo",
          br(),
          div(class = "card-soft card-blue", div(class = "card-title", "Reporte operativo v0.2.4"), verbatimTextOutput("reporte_modelo"))
        )
      )
    )
  )
)

server <- function(input, output, session) {
  objetos <- reactiveVal(NULL)
  ultima_revision <- reactiveVal(NULL)
  diagnostico_rutas <- reactiveVal(NULL)

  ruta_base_actual <- reactive({
    if (!is.null(input$modelo_base_rds$datapath) && nzchar(input$modelo_base_rds$datapath)) {
      input$modelo_base_rds$datapath
    } else {
      input$ruta_base
    }
  })

  ruta_operativa_actual <- reactive({
    if (!is.null(input$modelo_operativo_rds$datapath) && nzchar(input$modelo_operativo_rds$datapath)) {
      input$modelo_operativo_rds$datapath
    } else {
      input$ruta_operativo
    }
  })

  observeEvent(input$diagnosticar, {
    diagnostico_rutas(diagnosticar_rutas_modelos_app(ruta_base_actual(), ruta_operativa_actual()))
  })

  observeEvent(input$cargar, {
    tryCatch({
      diagnostico_rutas(diagnosticar_rutas_modelos_app(ruta_base_actual(), ruta_operativa_actual()))
      obj <- cargar_modelos_dermappvisual_app(ruta_base_actual(), ruta_operativa_actual())
      objetos(obj)
      showNotification("Modelos cargados correctamente.", type = "message", duration = 5)
    }, error = function(e) {
      objetos(NULL)
      showNotification(paste("No se pudieron cargar los modelos:", conditionMessage(e)), type = "error", duration = 10)
    })
  }, ignoreInit = TRUE)

  output$tabla_rutas <- renderTable({
    d <- diagnostico_rutas()
    if (is.null(d)) {
      diagnosticar_rutas_modelos_app(ruta_base_actual(), ruta_operativa_actual())
    } else d
  }, sanitize.text.function = identity)

  output$estado_modelo <- renderPrint({
    obj <- objetos()
    if (is.null(obj)) {
      cat("Modelos no cargados. Use 'Revisar rutas' y luego 'Cargar modelos'.\n")
      cat("Directorio actual de la App:", getwd(), "\n")
      return(invisible(NULL))
    }
    cat("Modelo base resuelto:", obj$ruta_modelo_base, "\n")
    cat("Modelo operativo resuelto:", obj$ruta_modelo_operativo, "\n")
    cat("Fecha de carga:", as.character(obj$fecha_carga), "\n")
    op <- obj$operativo
    if (!is.null(op$objeto_operativo)) op <- op$objeto_operativo
    if (!is.null(op$perfil_operativo)) cat("Perfil operativo consolidado:", op$perfil_operativo, "\n")
    if (!is.null(op$politica_operativa)) {
      cat("\nPolítica operativa:\n")
      print(op$politica_operativa)
    }
  })

  resumen_test <- reactive({
    obj <- objetos()
    req(obj)
    decision <- extraer_decision_operativa_app(obj$operativo)
    resumir_test_operativo_app(decision)
  })

  output$tabla_resumen_test <- renderTable({ resumen_test()$resumen }, digits = 4)
  output$matriz_global <- renderTable({ resumen_test()$matriz_global }, rownames = TRUE)
  output$matriz_aceptadas <- renderTable({ resumen_test()$matriz_aceptadas }, rownames = TRUE)
  output$matriz_frontera <- renderTable({ resumen_test()$matriz_frontera }, rownames = TRUE)

  observeEvent(input$evaluar, {
    obj <- objetos()
    if (is.null(obj)) {
      showNotification("Primero cargue los modelos RDS.", type = "warning")
      return()
    }
    if (is.null(input$archivo$datapath)) {
      showNotification("Suba una imagen PNG, JPG o JPEG.", type = "warning")
      return()
    }
    tryCatch({
      res <- predecir_imagen_usuario_dermappvisual(
        ruta_imagen = input$archivo$datapath,
        objetos_modelo = obj,
        salida_dir = "outputs_app",
        perfil_desbalance = input$perfil,
        conservar_aspecto = input$conservar
      )
      ultima_revision(res)
      showNotification("Imagen revisada. Se generó PNG 128x128 y reporte.", type = "message", duration = 5)
    }, error = function(e) {
      showNotification(paste("Error al revisar imagen:", conditionMessage(e)), type = "error", duration = 10)
    })
  })

  output$imagen_png128 <- renderImage({
    res <- ultima_revision()
    req(res)
    list(src = res$preparacion$ruta_png128, contentType = "image/png", width = 256, height = 256, alt = "Imagen PNG 128x128")
  }, deleteFile = FALSE)

  output$decision_cards <- renderUI({
    res <- ultima_revision()
    req(res)
    d <- resumen_decision_tarjetas_app(res$decision_final)
    zona_class <- if (identical(d$zona_decision, "decision_aceptada")) "badge-ok" else if (identical(d$zona_decision, "frontera_revision")) "badge-review" else "badge-neutral"
    clase_class <- if (identical(d$clase_predicha, "malignant")) "badge-review" else if (identical(d$clase_predicha, "benign")) "badge-ok" else "badge-neutral"
    tags$div(
      tags$div(
        class = "decision-grid",
        tags$div(class = "metric-card", tags$span(class = "label", "Clase predicha"), tags$span(class = paste("badge-decision", clase_class), d$clase_predicha)),
        tags$div(class = "metric-card", tags$span(class = "label", "Zona"), tags$span(class = paste("badge-decision", zona_class), d$zona_decision)),
        tags$div(class = "metric-card", tags$span(class = "label", "Probabilidad dominante"), tags$span(class = "value", d$prob_max)),
        tags$div(class = "metric-card", tags$span(class = "label", "Margen"), tags$span(class = "value", d$margen)),
        tags$div(class = "metric-card", tags$span(class = "label", "Coherencia benign"), tags$span(class = "value", d$coherencia_benign)),
        tags$div(class = "metric-card", tags$span(class = "label", "Coherencia malignant"), tags$span(class = "value", d$coherencia_malignant)),
        tags$div(class = "metric-card", tags$span(class = "label", "Acuerdo visual"), tags$span(class = "value", d$acuerdo_representaciones)),
        tags$div(class = "metric-card", tags$span(class = "label", "Familia dominante"), tags$span(class = "value value-small", d$familia_dominante))
      ),
      tags$div(class = "decision-note", tags$strong("Motivo: "), d$motivo_decision),
      tags$div(class = "decision-note", tags$strong("Control operativo: "), d$control_desbalance_malignant, " | Perfil: ", d$perfil_desbalance_app, " | Subtipo: ", d$subtipo_coherencia_visual)
    )
  })

  output$tabla_decision_vertical <- renderTable({
    res <- ultima_revision()
    req(res)
    tabla_decision_vertical_app(res$decision_final)
  }, digits = 4)

  output$tabla_familias <- renderTable({
    res <- ultima_revision()
    req(res)
    d <- res$decision_final
    familias <- c("color", "forma", "borde", "textura", "contraste")
    data.frame(
      familia = familias,
      clase = vapply(familias, function(f) as.character(d[[paste0("clase_", f)]][1]), character(1)),
      prob_benign = vapply(familias, function(f) round(as.numeric(d[[paste0("prob_benign_", f)]][1]), 4), numeric(1)),
      prob_malignant = vapply(familias, function(f) round(as.numeric(d[[paste0("prob_malignant_", f)]][1]), 4), numeric(1)),
      margen = vapply(familias, function(f) round(as.numeric(d[[paste0("margen_", f)]][1]), 4), numeric(1)),
      stringsAsFactors = FALSE
    )
  }, digits = 4)

  output$reporte_imagen <- renderText({
    res <- ultima_revision()
    req(res)
    paste(readLines(res$ruta_reporte, warn = FALSE), collapse = "\n")
  })

  output$reporte_modelo <- renderText({
    rutas <- c(
      "reportes/reporte_operativo_desbalance_v024.md",
      "www/reporte_operativo_desbalance_v024.md",
      "outputs_base_completa/reportes/reporte_operativo_desbalance_v024.md",
      file.path("..", "outputs_base_completa", "reportes", "reporte_operativo_desbalance_v024.md")
    )
    rutas <- rutas[file.exists(rutas)]
    if (length(rutas) == 0) {
      return(paste(
        "# Reporte operativo v0.2.4",
        "",
        "Modelo operativo DermAppVisual.DSNeuralRNAS sobre base PNG128 completa.",
        "",
        "- Train: 9812 imagenes.",
        "- Test: 2467 imagenes.",
        "- Politica operativa: desbalance gradual balanceado.",
        "- Decision aceptada test: 1565.",
        "- Frontera revision test: 902.",
        "- Accuracy en decisiones aceptadas: 0.9131.",
        "- Falsos positivos malignant aceptados: 112.",
        "",
        "Alcance: revision computacional exploratoria; no diagnostico clinico.",
        sep = "\n"
      ))
    }
    paste(readLines(rutas[1], warn = FALSE), collapse = "\n")
  })
}

shinyApp(ui, server)
