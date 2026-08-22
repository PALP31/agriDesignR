# ==============================================================================
# agriDesignR: Interactive Web Dashboard & Decision Engine
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(agriDesignR)

# Modern Academic Theme using bslib
app_theme <- bs_theme(
  version = 5,
  bootswatch = "flatly",
  primary = "#2d6a4f",
  secondary = "#52b788",
  success = "#2ecc71",
  info = "#4dadf7",
  warning = "#f39c12",
  danger = "#e74c3c",
  base_font = font_google("Inter"),
  heading_font = font_google("Inter")
)

ui <- page_navbar(
  title = "🌱 agriDesignR | Decision & Mixed Models Engine",
  theme = app_theme,
  fillable = FALSE,
  
  # --- TAB 1: PRE-EXPERIMENTAL PLANNING ---
  nav_panel(
    title = "🌾 1. Planificación Pre-Ensayo",
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        h5("⚙️ Parámetros del Ensayo"),
        selectInput(
          "plan_setting", "Entorno Físico:",
          choices = c("Invernadero (Greenhouse)" = "greenhouse", "Campo (Field)" = "field", "Cámara de Cultivo (Growth Chamber)" = "growth_chamber")
        ),
        selectInput(
          "plan_n_factors", "Número de Factores:",
          choices = c("1 Factor" = 1, "2 Factores (Factorial 2-Vías / Split-Plot)" = 2, "3 Factores (Factorial 3-Vías / Split-Split-Plot)" = 3),
          selected = 2
        ),
        textInput("plan_f1_name", "Nombre Factor 1:", value = "Temperatura"),
        textInput("plan_f1_levels", "Niveles Factor 1 (separados por coma):", value = "22C, 36C"),
        
        conditionalPanel(
          condition = "input.plan_n_factors >= 2",
          textInput("plan_f2_name", "Nombre Factor 2:", value = "Genotipo"),
          textInput("plan_f2_levels", "Niveles Factor 2 (separados por coma):", value = "G1, G2, G3, G4, G5"),
          checkboxInput("plan_is_split", "Restricción física (Split-Plot: Factor 1 en mesas/túneles)", value = TRUE)
        ),
        
        conditionalPanel(
          condition = "input.plan_n_factors == 3",
          textInput("plan_f3_name", "Nombre Factor 3:", value = "Riego"),
          textInput("plan_f3_levels", "Niveles Factor 3 (separados por coma):", value = "Optimo, Sequia"),
          checkboxInput("plan_is_splitsplit", "Split-Split-Plot (Factor 1 mesa, Factor 2 franja, Factor 3 maceta)", value = FALSE)
        ),
        
        selectInput(
          "plan_gradient", "Gradientes Espaciales:",
          choices = c("Entre Mesas de Invernadero" = "table_to_table", "Unidireccional (Luz/Ventilación)" = "unidirectional", "Homogéneo (Sin gradiente)" = "none")
        ),
        numericInput("plan_reps", "Número de Bloques / Mesas / Réplicas:", value = 4, min = 2, max = 20),
        numericInput("plan_seed", "Semilla Aleatoria (Reproducibilidad):", value = 42),
        actionButton("btn_generate_plan", "🚀 Generar Plan & Croquis", class = "btn-primary w-100 mt-2")
      ),
      
      # Main panel content
      card(
        card_header(h5("📋 Recomendación de Diseño & Justificación Fisiológica")),
        verbatimTextOutput("txt_plan_recommendation")
      ),
      card(
        card_header(h5("🗺️ Mapa Espacial y Croquis 2D de Siembra")),
        plotOutput("plot_plan_layout", height = "360px"),
        downloadButton("btn_download_planting_csv", "📥 Descargar Plantilla CSV para fenotipar en Invernadero/Campo", class = "btn-success mt-2")
      )
    )
  ),
  
  # --- TAB 2: POST-HARVEST ANALYSIS ---
  nav_panel(
    title = "📊 2. Análisis y Modelos Mixtos",
    layout_sidebar(
      sidebar = sidebar(
        width = 340,
        h5("📂 Carga de Datos"),
        radioButtons(
          "data_source", "Origen de Datos:",
          choices = c("Cargar mi archivo CSV" = "upload", "Usar dataset de ejemplo" = "example"),
          selected = "example"
        ),
        conditionalPanel(
          condition = "input.data_source == 'example'",
          selectInput(
            "example_dataset", "Dataset Agronómico:",
            choices = c(
              "Trigo Duro Split-Plot (wheat_splitplot)" = "wheat_splitplot",
              "Maíz Factorial 3-Vías (maize_3way_factorial)" = "maize_3way_factorial",
              "Tomate DBCA Fertilización (tomato_rcbd)" = "tomato_rcbd"
            )
          )
        ),
        conditionalPanel(
          condition = "input.data_source == 'upload'",
          fileInput("user_csv", "Seleccionar archivo CSV:", accept = c(".csv", ".txt"))
        ),
        hr(),
        h5("🎯 Variables del Modelo"),
        selectInput("var_response", "Variable Respuesta (Y):", choices = NULL),
        selectizeInput("var_treatment", "Factores de Tratamiento:", choices = NULL, multiple = TRUE),
        selectInput("var_block", "Factor de Bloqueo / Mesa (opcional):", choices = c("Ninguno" = ""), selected = ""),
        selectInput("var_mainplot", "Factor Parcela Principal (Split-Plot):", choices = c("Ninguno" = ""), selected = ""),
        selectInput("var_subplot", "Factor Subparcela (Split-Plot):", choices = c("Ninguno" = ""), selected = ""),
        selectInput("posthoc_method", "Método de Comparaciones Post-Hoc:", choices = c("Tukey HSD" = "tukey", "Fisher's LSD" = "lsd", "Duncan" = "duncan", "Scheffé" = "scheffe", "Dunn (No Paramétrico)" = "dunn")),
        actionButton("btn_fit_model", "⚡ Ajustar Modelo & Auditar", class = "btn-success w-100 mt-2")
      ),
      
      card(
        card_header(h5("🩺 Auditoría de Supuestos & Semáforo de Salud Estadística")),
        verbatimTextOutput("txt_model_health")
      ),
      card(
        card_header(h5("📑 Tabla ANOVA Tipo III (Pruebas F & Significancia)")),
        verbatimTextOutput("txt_anova_table")
      ),
      card(
        card_header(h5("🔤 Medias Ajustadas y Grupos de Significancia (Letras CLD)")),
        verbatimTextOutput("txt_posthoc_means")
      )
    )
  ),
  
  # --- TAB 3: REMEDIES & AUTOMATED SOLUTIONS ---
  nav_panel(
    title = "💊 3. Remedios Automáticos",
    card(
      card_header(h5("🛠️ Solución Automática ante Violaciones de Supuestos")),
      p("Si el modelo presenta heterocedasticidad o falta de normalidad, este módulo evalúa transformaciones Box-Cox (λ óptimo), ponderación de varianzas por grupo (varIdent) y modelos lineales generalizados mixtos (GLMM)."),
      actionButton("btn_run_remedy", "🔄 Evaluar & Aplicar Remedio Óptimo", class = "btn-primary mb-3"),
      verbatimTextOutput("txt_remedy_summary")
    ),
    card(
      card_header(h5("📊 Gráficos Diagnósticos del Modelo Remediado")),
      plotOutput("plot_remedy_diagnostics", height = "360px")
    )
  ),
  
  # --- TAB 4: PUBLICATION PLOTS & RANKING ---
  nav_panel(
    title = "📈 4. Gráficos de Publicación & Ranking",
    layout_sidebar(
      sidebar = sidebar(
        width = 300,
        h5("🎨 Estilo de la Figura"),
        selectInput("plot_type", "Tipo de Gráfico:", choices = c("Barras con Letras" = "bar", "Puntos con Letras" = "point")),
        selectInput("plot_error", "Barras de Error:", choices = c("Error Estándar (SE)" = "se", "Intervalo de Confianza 95% (CI)" = "ci")),
        selectInput("plot_palette", "Paleta Académica:", choices = c("Forest Green" = "forest", "Okabe-Ito (Accesible)" = "okabe_ito", "Academic Dark" = "academic_dark", "Escala de Grises" = "grayscale")),
        downloadButton("btn_download_plot_pdf", "📥 Descargar Figura PDF (Vectorial)", class = "btn-primary w-100 mt-3"),
        downloadButton("btn_download_plot_png", "📥 Descargar Figura PNG (300 DPI)", class = "btn-secondary w-100 mt-2")
      ),
      
      card(
        card_header(h5("🏆 Ranking Biológico de Tratamientos y Tamaños de Efecto (Cohen's d)")),
        verbatimTextOutput("txt_ranking_table")
      ),
      card(
        card_header(h5("🌟 Figura Científica Lista para Publicación (Estilo Nature / Crop Science)")),
        plotOutput("plot_publication_fig", height = "420px")
      )
    )
  ),
  
  # --- TAB 5: SCIENTIFIC REPORT ---
  nav_panel(
    title = "📄 5. Informe Científico Completo",
    card(
      card_header(h5("📝 Informe Narrativo Doctoral en Formato Markdown")),
      p("Informe sintetizado automáticamente con estructura de manuscrito científico, incluyendo topología, supuestos, ANOVA, efectos simples, ranking y eficiencia relativa."),
      downloadButton("btn_download_report_md", "📥 Descargar Informe Completo (.md)", class = "btn-success mb-3"),
      verbatimTextOutput("txt_full_report")
    )
  )
)

server <- function(input, output, session) {
  
  # --- Reactive Values ---
  plan_obj <- reactiveVal(NULL)
  layout_obj <- reactiveVal(NULL)
  raw_data <- reactiveVal(NULL)
  fit_obj <- reactiveVal(NULL)
  remedy_obj <- reactiveVal(NULL)
  ranking_obj <- reactiveVal(NULL)
  report_obj <- reactiveVal(NULL)
  current_plot <- reactiveVal(NULL)
  
  # --- 1. Planification Logic ---
  observeEvent(input$btn_generate_plan, {
    f1_lvls <- trimws(strsplit(input$plan_f1_levels, ",")[[1]])
    trts <- list()
    trts[[input$plan_f1_name]] <- f1_lvls
    
    wp <- NULL
    sp <- NULL
    ssp <- NULL
    
    if (input$plan_n_factors >= 2) {
      f2_lvls <- trimws(strsplit(input$plan_f2_levels, ",")[[1]])
      trts[[input$plan_f2_name]] <- f2_lvls
      if (isTRUE(input$plan_is_split)) {
        wp <- input$plan_f1_name
        sp <- input$plan_f2_name
      }
    }
    
    if (input$plan_n_factors == 3) {
      f3_lvls <- trimws(strsplit(input$plan_f3_levels, ",")[[1]])
      trts[[input$plan_f3_name]] <- f3_lvls
      if (isTRUE(input$plan_is_splitsplit)) {
        wp <- input$plan_f1_name
        sp <- input$plan_f2_name
        ssp <- input$plan_f3_name
      }
    }
    
    p <- plan_experiment(
      setting = input$plan_setting,
      treatments = trts,
      whole_plot_factor = wp,
      sub_plot_factor = sp,
      sub_sub_plot_factor = ssp,
      spatial_gradients = input$plan_gradient
    )
    plan_obj(p)
    
    # Generate layout
    des_type <- if (!is.null(ssp)) {
      "Split-Split-Plot"
    } else if (!is.null(wp)) {
      "Split-Plot"
    } else if (input$plan_gradient != "none") {
      "RCBD"
    } else {
      "CRD"
    }
    
    lay <- generate_layout(
      design = des_type,
      treatments = trts,
      replications = input$plan_reps,
      seed = input$plan_seed
    )
    layout_obj(lay)
  }, ignoreNULL = FALSE)
  
  output$txt_plan_recommendation <- renderPrint({
    req(plan_obj())
    print(plan_obj())
  })
  
  output$plot_plan_layout <- renderPlot({
    req(layout_obj())
    plot(layout_obj())
  })
  
  output$btn_download_planting_csv <- downloadHandler(
    filename = function() {
      paste0("plan_siembra_", Sys.Date(), ".csv")
    },
    content = function(file) {
      req(layout_obj())
      utils::write.csv(layout_obj()$layout_table, file, row.names = FALSE)
    }
  )
  
  # --- 2. Post-Harvest Data Loading Logic ---
  observe({
    if (input$data_source == "example") {
      ds_name <- input$example_dataset
      df <- switch(
        ds_name,
        "wheat_splitplot" = agriDesignR::wheat_splitplot,
        "maize_3way_factorial" = agriDesignR::maize_3way_factorial,
        "tomato_rcbd" = agriDesignR::tomato_rcbd
      )
      raw_data(df)
    } else {
      req(input$user_csv)
      df <- utils::read.csv(input$user_csv$datapath, stringsAsFactors = FALSE)
      raw_data(df)
    }
  })
  
  observeEvent(raw_data(), {
    req(raw_data())
    cols <- names(raw_data())
    num_cols <- cols[sapply(raw_data(), is.numeric)]
    cat_cols <- setdiff(cols, num_cols)
    
    updateSelectInput(session, "var_response", choices = num_cols, selected = num_cols[1])
    updateSelectizeInput(session, "var_treatment", choices = cols, selected = cat_cols[1:min(2, length(cat_cols))])
    updateSelectInput(session, "var_block", choices = c("Ninguno" = "", cols), selected = if ("block" %in% cols) "block" else "")
    updateSelectInput(session, "var_mainplot", choices = c("Ninguno" = "", cols), selected = "")
    updateSelectInput(session, "var_subplot", choices = c("Ninguno" = "", cols), selected = "")
  })
  
  observeEvent(input$btn_fit_model, {
    req(raw_data(), input$var_response)
    df <- raw_data()
    
    blk <- if (nzchar(input$var_block)) input$var_block else NULL
    mp <- if (nzchar(input$var_mainplot)) input$var_mainplot else NULL
    sp <- if (nzchar(input$var_subplot)) input$var_subplot else NULL
    trts <- if (length(input$var_treatment) > 0) input$var_treatment else NULL
    
    fit <- tryCatch({
      fit_experiment(
        data = df,
        response = input$var_response,
        treatment = trts,
        block = blk,
        main_plot = mp,
        sub_plot = sp
      )
    }, error = function(e) {
      showNotification(paste0("Error ajustando modelo: ", e$message), type = "error")
      NULL
    })
    
    req(fit)
    fit_obj(fit)
    
    rnk <- tryCatch(agri_ranking(fit), error = function(e) NULL)
    ranking_obj(rnk)
    
    rep <- tryCatch(experiment_report(fit), error = function(e) NULL)
    report_obj(rep)
  })
  
  output$txt_model_health <- renderPrint({
    req(fit_obj())
    cat("======================================================================\n")
    cat("  DIAGNÓSTICO DE SUPUESTOS Y SALUD ESTADÍSTICA DEL MODELO\n")
    cat("======================================================================\n\n")
    cat("  • Estado Global  : ", fit_obj()$assumptions$overall_status, "\n")
    cat("  • Normalidad     : [", fit_obj()$assumptions$normality$status, "] ", fit_obj()$assumptions$normality$interpretation, "\n")
    cat("  • Homocedasticidad: [", fit_obj()$assumptions$homoscedasticity$status, "] ", fit_obj()$assumptions$homoscedasticity$interpretation, "\n")
    cat("  • Singularidad   : ", if (fit_obj()$assumptions$singularity$is_singular) "[!] Singularidad detectada en varianzas aleatorias" else "[✓] Sin singularidad de frontera", "\n\n")
  })
  
  output$txt_anova_table <- renderPrint({
    req(fit_obj())
    print(fit_obj()$anova_table)
  })
  
  output$txt_posthoc_means <- renderPrint({
    req(fit_obj())
    post <- tryCatch(agri_posthoc(fit_obj(), method = input$posthoc_method), error = function(e) NULL)
    if (!is.null(post)) print(post) else cat("No se pudieron calcular comparaciones múltiples.")
  })
  
  # --- 3. Remedies Logic ---
  observeEvent(input$btn_run_remedy, {
    req(fit_obj())
    rem <- tryCatch(remedy(fit_obj(), method = "auto"), error = function(e) NULL)
    remedy_obj(rem)
  })
  
  output$txt_remedy_summary <- renderPrint({
    req(remedy_obj())
    print(remedy_obj())
  })
  
  output$plot_remedy_diagnostics <- renderPlot({
    req(remedy_obj())
    plot(remedy_obj())
  })
  
  # --- 4. Publication Plot & Ranking Logic ---
  output$txt_ranking_table <- renderPrint({
    req(ranking_obj())
    print(ranking_obj())
  })
  
  output$plot_publication_fig <- renderPlot({
    req(fit_obj())
    p <- plot_publication(
      fit_obj(),
      type = input$plot_type,
      error_bar = input$plot_error,
      palette = input$plot_palette
    )
    current_plot(p)
    p
  })
  
  output$btn_download_plot_pdf <- downloadHandler(
    filename = function() paste0("figura_publicacion_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(current_plot())
      ggplot2::ggsave(file, plot = current_plot(), width = 8, height = 5, device = "pdf")
    }
  )
  
  output$btn_download_plot_png <- downloadHandler(
    filename = function() paste0("figura_publicacion_", Sys.Date(), ".png"),
    content = function(file) {
      req(current_plot())
      ggplot2::ggsave(file, plot = current_plot(), width = 8, height = 5, dpi = 300, device = "png")
    }
  )
  
  # --- 5. Scientific Report Logic ---
  output$txt_full_report <- renderPrint({
    req(report_obj())
    cat(report_obj()$report_text)
  })
  
  output$btn_download_report_md <- downloadHandler(
    filename = function() paste0("informe_cientifico_", Sys.Date(), ".md"),
    content = function(file) {
      req(report_obj())
      writeLines(report_obj()$report_text, file)
    }
  )
}

shinyApp(ui = ui, server = server)
