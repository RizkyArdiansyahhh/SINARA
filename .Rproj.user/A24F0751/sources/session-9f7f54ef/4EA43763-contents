library(shiny)
library(ggplot2)
library(readr)
library(bslib)
library(car)
library(psych)
library(lubridate)
library(DT)
library(dplyr)
library(leaflet)
library(sf)

geo_data <- sf::st_read("www/das_kampar_hilir.geojson", quiet = TRUE)
geo_data$KDPKAB <- as.character(geo_data$KDPKAB)

ui <- fluidPage(
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    primary = "#023e8a"
  ),
  
  tags$style("
    html, body {
  margin: 0 !important;
  padding: 0 !important;
}

.container-fluid {
  padding-left: 0 !important;
  padding-right: 0 !important;
}

    .nav-tabs { position: sticky; top: 0; z-index: 1000; background-color: white; }
    .scroll-box { max-height: 300px; overflow-y: auto; padding-right: 10px; }
     table.shiny-table {
    border-collapse: collapse;
    width: 100%;
     }
     .tab-pane {
  padding: 20px;
     }
#main_tab {
  background-color: #f8f9fa;
  padding: 12px;
  border-radius: 10px;
  border: 1px solid #e9ecef;
}
.nav-tabs .nav-link {
  border: none !important;
  color: #6c757d;
}
.nav-tabs .nav-link:hover {
  color: #023e8a !important;
  border-color: transparent !important;
}

.nav-tabs .nav-link.active {
  border: none !important;
  border-bottom: 3px solid #023e8a !important;
  color: #023e8a !important;
  font-weight: bold;
}

.nav-tabs {
  border-bottom: 1px solid #dee2e6;
}
     .header-blue {
    background-color: #023e8a !important;
    color: white !important;
    font-weight: bold;
    border-bottom: none !important;
  }
     
   table.shiny-table th, table.shiny-table td {
    border: 1px solid #dee2e6 !important;
    padding: 6px 12px !important;
  }
  table.shiny-table thead tr {
    background-color: #f8f9fa;
  }
  table.dataTable {
  border-collapse: collapse !important;
  }
/* Pagination button */
.dataTables_wrapper .dataTables_paginate .paginate_button {
  border-radius: 6px !important;
  margin: 2px;
  border: none !important;
}

/* Active page */
.dataTables_wrapper .dataTables_paginate .paginate_button.current {
  background: #48cae4 !important;
  color: white !important;
}

/* Hover */
.dataTables_wrapper .dataTables_paginate .paginate_button:hover {
  background: #48cae4 !important;
  color: white !important;
  border: none !important;
}

/* Prev & Next */
.dataTables_wrapper .dataTables_paginate .paginate_button.previous,
.dataTables_wrapper .dataTables_paginate .paginate_button.next {
  color: #48cae4 !important;
  background: transparent !important;
}


table.dataTable thead {
  background-color: #023e8a;
  color: white;
}

table.dataTable tbody tr:hover {
  background-color: #e8f4ff !important;
}
    .model-toggle-item {
    display: flex;
    justify-content: space-between;
    align-items: center;
    padding: 10px 14px;
    margin-bottom: 8px;
    border-radius: 8px;
    cursor: pointer;
    background-color: #e9ecef;
    color: #6c757d;
    font-weight: 500;
    transition: all 0.2s;
    border: 2px solid transparent;
  }
  .model-toggle-item.selected {
    background-color: #e8f4ff;
    color: #0d6efd;
    border-color: #0d6efd;
  }
  .toggle-check {
    font-size: 16px;
    opacity: 0;
    transition: opacity 0.2s;
  }
  .model-toggle-item span {
    pointer-events: none;
  }
  .model-toggle-item.selected .toggle-check {
    opacity: 1;
  }
  .sidebar-fixed {
  position: sticky;
  top: 80px; /* tinggi navbar/header kamu */
  height: calc(100vh - 80px);
  overflow-y: auto;
  }
.app-header {
  display: flex;
  justify-content: space-between;
  align-items: center;
  padding: 10px 20px;
  border-bottom: 1px solid #e9ecef;
  background: white;
  position: sticky;
  top: 0;
  z-index: 999;
}

.app-title {
  font-size: 20px;
  font-weight: bold;
  color: #023e8a;
}

.app-logo {
  display: flex;
  gap: 10px;
  align-items: center;
}

.app-logo img {
  height: 35px;
}

  "),
  
  div(
    class = "app-header",
    
    div(class = "app-title", "SINARA"),
    
    div(class = "app-logo",
        tags$img(src = "unri.png"),
        tags$img(src = "brin.png")
    )
  ),
  
  tabsetPanel(id = "main_tab",
              
              tabPanel(
                "Upload",
                
                div(
                  style = "padding: 20px;",
                  
                  fluidRow(
                    
                    # ===== KIRI (UPLOAD kecil) =====
                    column(
                      width = 3,
                      
                      div(
                        style = "
            background: #f8f9fa;
            padding: 15px;
            border-radius: 10px;
            border: 1px solid #e9ecef;
          ",
                        
                        h5("Upload CSV", style = "color:#023e8a; font-weight:bold;"),
                        
                        fileInput(
                          "file",
                          NULL,
                          accept = ".csv"
                        )
                      )
                    ),
                    
                    # ===== KANAN (SUMMARY besar) =====
                    column(
                      width = 9,
                      
                      div(
                        style = "
            background: white;
            padding: 15px;
            border-radius: 10px;
            border: 1px solid #e9ecef;
          ",
                        
                        h5("Data Summary", style = "color:#023e8a; font-weight:bold;"),
                        
                        DTOutput("preview")
                      )
                    )
                  )
                )
              ),
              
              tabPanel(
                "Eksplorasi",
               tabsetPanel(
                          tabPanel("Eksplorasi Data", 
                                   sidebarLayout(
                                     
                                     # ================= SIDEBAR =================
                                     sidebarPanel(
                                       width = 3,
                                       class = "sidebar-fixed",
                                       selectInput(
                                         "hist_var",
                                         "Histogram Variable",
                                         choices = NULL
                                       ),
                                       
                                       # 🔹 DATA CONTROL
                                       card(
                                         card_header("Data Selection"),
                                         
                                         div(
                                           class = "scroll-box",
                                           
                                           radioButtons(
                                             "y",
                                             "Dependent Variable (Y)",
                                             choices = c("Upload data dulu" = "")
                                           ),
                                           
                                           checkboxGroupInput(
                                             "x",
                                             "Independent Variables (X)",
                                             choices = c("Upload data dulu" = "")
                                           )
                                         )
                                       ),
                                       
                                       br(),
                                       
                                       # 🔹 VISUAL CONTROL (READY FOR EXPANSION)
                                       card(
                                         card_header("Visualization Options"),
                                         
                                         checkboxGroupInput(
                                           "viz",
                                           "Select",
                                           choices = list(
                                             "Scatter Plot" = "scatter",
                                             "Histogram" = "hist",
                                             "Boxplot" = "box",
                                             "Summary Table" = "summary"
                                           ),
                                           selected = c("scatter", "hist", "box", "summary")
                                         )
                                       )
                                     ),
                                     
                                     # ================= MAIN CONTENT =================
                                     mainPanel(
                                       width = 9,
                                       style = "padding:20px;",
                                       
                                       # 🔹 KPI CARDS
                                       fluidRow(
                                         column(
                                           4,
                                           card(card_header("Jumlah Data", class = "header-blue"),
                                                textOutput("n_data"))
                                         ),
                                         column(
                                           4,
                                           card(card_header("Mean Y", class = "header-blue"),
                                                textOutput("mean_y"))
                                         ),
                                         column(
                                           4,
                                           card(card_header("Max Y", class = "header-blue"),
                                                textOutput("max_y"))
                                         )
                                       ),
                                       
                                       br(),
                                       fluidRow(
                                         column(
                                           7,
                                           card(
                                             card_header(
                                               div(
                                                 style = "display:flex; justify-content:space-between; align-items:center;",
                                                 span("Histogram"),
                                                 actionButton("btn_hist_var", "⚙", class = "btn-sm btn-light")
                                               ),
                                               class = "header-blue"
                                             ),
                                             plotOutput("hist")
                                           ),
                                         ),
                                         column(
                                           5,
                                           conditionalPanel(
                                             condition = "input.viz.indexOf('box') > -1",
                                             card(
                                               card_header(
                                                 div(
                                                   style = "display:flex; justify-content:space-between; align-items:center;",
                                                   span("Boxplot"),
                                                   actionButton("btn_box_var", "⚙", class = "btn-sm btn-light")
                                                 ),
                                                 class = "header-blue"
                                               ),
                                               plotOutput("box")
                                             ),
                                             
                                           ),
                                         )
                                       ),
                                       
                                       # 🔹 SCATTER 
                                       conditionalPanel(
                                         condition = "input.viz.indexOf('scatter') > -1",
                                         
                                         card(
                                           card_header(
                                             "Scatter Plot", class = "header-blue"
                                           ),
                                           plotOutput("scatter", height = "350px")
                                         ),
                                         
                                         br()
                                       ),
                                       
                                       
                                       
                                       card(
                                         card_header("Trend Musiman Variabel", class= "header-blue"),
                                         plotOutput("trend", height = "300px")
                                       ),
                                       
                                       
                                       
                                       
                                       # 🔹 SUMMARY
                                       conditionalPanel(
                                         condition = "input.viz.indexOf('summary') > -1",
                                         card(
                                           card_header("Summary", class= "header-blue"),
                                           tableOutput("summary")
                                         )
                                       )
                                     )
                                   ),
                                   ),
                          tabPanel("Peta Sebaran",
                                   br(),
                                   fluidRow(
                                     column(4,
                                            div(
                                              style = "position: sticky; top: 60px;",
                                              card(
                                                card_header("Pengaturan Peta",  class = "header-blue"),
                                                selectInput(
                                                  "map_var",
                                                  "Pilih Variabel Map",
                                                  choices = NULL
                                                ),
                                                sliderInput("map_tahun", "Pilih Tahun",
                                                            min   = 2016,
                                                            max   = 2024,
                                                            value = 2016,
                                                            step  = 1,
                                                            sep   = ""),
                                                br(),
                                                card(
                                                  card_header("Legenda",  class = "header-blue"),
                                                  tableOutput("map_table")
                                                )
                                              )
                                            )
                                     ),
                                     column(8,
                                            card(
                                              card_header("Sebaran Spasial WSD", class = "header-blue"),
                                              leafletOutput("peta", height = "500px"),
                                              card(
                                                card_header("📈 Tren Kasus Kabupaten",  class = "header-blue"),
                                                textOutput("selected_kab_text"),
                                                plotOutput("plot_kabupaten", height = "300px")
                                              )
                                            )
                                     )
                                   )
                          )
                           ),
              
              ),
              
              tabPanel("Preperation",
                       tabsetPanel(
                         tabPanel("Multikolinearitas",
                                  br(),
                                  fluidRow(
                                    column(6, card(card_header("Diagram Korelasi", class = "header-blue"), plotOutput("corr_plot", height = "400px"))),
                                    column(6, card(card_header("Tabel VIF", class = "header-blue"), tableOutput("vif_table")))
                                  ),
                                  br(),
                                  card(card_header("Kesimpulan", class = "header-blue"), verbatimTextOutput("vif_conclusion"))
                         ),
                         tabPanel("CCF & Lag",
                                  br(),
                                  fluidRow(
                                    column(5,
                                           div(
                                             style = "position: sticky; top: 60px;",  # ← sticky
                                             card(card_header("Pengaturan Lag", class = "header-blue"),
                                                  sliderInput("max_lag", "Max Lag", min = 1, max = 20, value = 5)),
                                             br(),
                                             card(card_header("Hasil CCF", class = "header-blue"), tableOutput("ccf_table"))
                                           )
                                    ),
                                    column(7,
                                           card(
                                             card_header("Plot CCF", class = "header-blue"),
                                             uiOutput("ccf_plot_ui")
                                           )
                                    )
                                  )
                         )
                       )
              ),
              
              tabPanel("Modeling",
                       br(),
                       fluidRow(
                         
                         # ===== KIRI: KONTROL (STICKY) =====
                         column(4,
                                div(
                                  style = "position: sticky; top: 60px;",
                                  card(
                                    card_header("Pengaturan Model", class = "header-blue"),
                                    
                                    # Custom toggle cards
                                    tags$div(
                                      id = "model_toggles",
                                      
                                      tags$div(
                                        class = "model-toggle-item selected",
                                        `data-model` = "Poisson",  # ← pakai data attribute
                                        tags$span("Poisson"),
                                        tags$span(class = "toggle-check", "✓")
                                      ),
                                      
                                      tags$div(
                                        class = "model-toggle-item",
                                        `data-model` = "Negative Binomial",
                                        tags$span("Negative Binomial"),
                                        tags$span(class = "toggle-check", "✓")
                                      ),
                                      
                                      tags$div(
                                        class = "model-toggle-item",
                                        `data-model` = "Generalized Poisson",
                                        tags$span("Generalized Poisson"),
                                        tags$span(class = "toggle-check", "✓")
                                      )
                                    ),
                                    
                                    
                                    br(),
                                    actionButton("run_model", "Run Model", class = "btn-primary w-100")
                                  )
                                )
                         ),
                         
                         # ===== KANAN: HASIL =====
                         column(8,
                                
                                uiOutput("model_results_ui"),
                                
                                br(),
                                
                                card(
                                  card_header("Uji Simultan (Likelihood Ratio Test)", class = "header-blue"),
                                  tableOutput("simultan_test")
                                )
                         )
                       )
              ),
              
              # ✅ Sekarang di dalam tabsetPanel
              tabPanel("Evaluation",
                       br(),
                       fluidRow(
                         
                         # ===== KIRI =====
                         column(5,
                                card(
                                  card_header("Perbandingan Model", class = "header-blue"),
                                  tableOutput("comparison")
                                ),
                                br(),
                                card(
                                  card_header("Uji Overdispersi", class = "header-blue"),
                                  tableOutput("overdisp")
                                )
                         ),
                         
                         # ===== KANAN =====
                         column(7,
                                card(
                                  card_header("Grafik Perbandingan AIC & BIC", class = "header-blue"),
                                  plotOutput("comparison_plot", height = "400px")
                                )
                         )
                       ),
                       
                       br(),
                       
                       # ===== BAWAH: KEPUTUSAN =====
                       card(
                         card_header("Kesimpulan Model Terbaik", class = "header-blue"),
                         uiOutput("best_model_conclusion")
                       )
              ),
              
              tabPanel("Interpretation",
                       br(),
                       
                       # ===== MODEL TERBAIK =====
                       fluidRow(
                         column(
                           6,
                           div(style = "display:flex; flex-direction:column; height:100%;",
                               card(
                                 card_header("Model Terbaik", class = "header-blue"),
                                 uiOutput("best_model_info")
                               )
                           )
                         ),
                         
                         column(
                           6,
                           div(style = "display:flex; flex-direction:column; height:100%;",
                               card(
                                 card_header("Persamaan Model", class = "header-blue"),
                                 uiOutput("model_equation")
                               )
                           )
                         )
                       ),

br(),
                       
                       # ===== TABEL KOEFISIEN =====
                       card(
                         card_header("Tabel Koefisien", class = "header-blue"),
                         tableOutput("interp_table")
                       ),
                       
                       br(),
                       
                       # ===== KESIMPULAN =====
                       card(
                         card_header("Kesimpulan", class = "header-blue"),
                         uiOutput("interp_conclusion")
                       )
              )
  ),
  tags$script(HTML("
  var selectedModels = ['Poisson'];
  
  $(document).on('click', '.model-toggle-item', function() {
    var name = $(this).data('model');
    var idx = selectedModels.indexOf(name);
    if (idx > -1) {
      selectedModels.splice(idx, 1);
      $(this).removeClass('selected');
    } else {
      selectedModels.push(name);
      $(this).addClass('selected');
    }
    Shiny.setInputValue('model_type', selectedModels, {priority: 'event'});
  });
  
  $(document).on('shiny:connected', function() {
    Shiny.setInputValue('model_type', selectedModels, {priority: 'event'});
  });
")),
)

server <- function(input, output, session) {
  
  data <- reactive({
    req(input$file)
    read_csv(input$file$datapath)
  })
  
  observe({
    req(data())
    
    num_cols <- names(data())[sapply(data(), is.numeric)]
    
    updateSelectInput(session, "hist_var", choices = num_cols)
  })
  
  observeEvent(data(), {
    df <- data()
    num_cols <- names(df)[sapply(df, is.numeric)]
    
    updateRadioButtons(session, "y",
                       choices = num_cols,
                       selected = num_cols[1])
    
    updateCheckboxGroupInput(session, "x",
                             choices = num_cols,
                             selected = num_cols[-1])
    
    updateSelectInput(session, "hist_var",
                      choices = num_cols,
                      selected = num_cols[1])
  })
  
  
  output$hist <- renderPlot({
    req(input$hist_var)
    hist(data()[[input$hist_var]],
         main = "",
         col = "#48cae4",
         border = "white")
    title(main = paste("Histogram of", input$hist_var), adj = 0)
  })
  
  
  observe({
    req(data())
    
    num_cols <- names(data())[sapply(data(), is.numeric)]
    num_cols <- setdiff(num_cols, c("Tahun", "KDPKAB"))
    
    updateSelectInput(session, "map_var", choices = num_cols)
  })
  
  
  #BOX PLOT
  observeEvent(input$btn_box_var, {
    req(data())
    
    df <- data()
    num_cols <- names(df)[sapply(df, is.numeric)]
    
    showModal(modalDialog(
      title = "Pilih Variabel Boxplot",
      
      selectInput(
        "box_var_modal",
        "Variabel:",
        choices = num_cols,
        selected = num_cols[1]
      ),
      
      easyClose = TRUE,
      footer = tagList(
        modalButton("Tutup"),
        actionButton("apply_box", "Pilih")
      )
    ))
  })
  observeEvent(input$apply_box, {
    updateSelectInput(session, "box_var", selected = input$box_var_modal)
    removeModal()
  })
  box_var <- reactiveVal()
  observe({
    req(data())
    df <- data()
    num_cols <- names(df)[sapply(df, is.numeric)]
    box_var(num_cols[1])
  })
  observeEvent(input$apply_box, {
    box_var(input$box_var_modal)
    removeModal()
  })
  output$box <- renderPlot({
    req(data(), box_var())
    
    df <- data()
    
    ggplot(df, aes(y = .data[[box_var()]])) +
      geom_boxplot(
        fill = "#48cae4",
        color = "black",
        width = 0.3,
        outlier.color = "red"
      ) +
      theme_minimal() +
      labs(
        title = paste("Boxplot:", box_var()),
        y = box_var(),
        x = NULL
      )
  })
  
  output$preview <- DT::renderDT({
    req(data())
    
    df <- data()
    
    validate(
      need(is.data.frame(df), "Data harus berupa data frame")
    )
    
    head(df)
  })
  
  output$summary <- renderTable({
    req(data(), input$x)
    
    df <- data()[, input$x, drop = FALSE]
    
    desc <- data.frame(
      Variable = names(df),
      Mean     = sapply(df, mean, na.rm = TRUE),
      Median   = sapply(df, median, na.rm = TRUE),
      SD       = sapply(df, sd, na.rm = TRUE),
      Min      = sapply(df, min, na.rm = TRUE),
      Max      = sapply(df, max, na.rm = TRUE),
      Missing  = sapply(df, function(x) sum(is.na(x))),
      Skewness = sapply(df, function(x) psych::skew(x, na.rm = TRUE))
    )
    
    desc[, -1] <- round(desc[, -1], 3)
    desc
  })
  output$n_data <- renderText({ nrow(data()) })
  output$mean_y <- renderText({ req(input$y); mean(data()[[input$y]], na.rm = TRUE) })
  output$mean_y <- renderText({
    req(data(), input$y)
    mean(data()[[input$y]], na.rm = TRUE)
  })
  
  output$max_y <- renderText({
    req(data(), input$y)
    
    x <- data()[[input$y]]
    
    paste0(
      "Max: ", round(max(x, na.rm = TRUE), 2),
      " (Row ", which.max(x), ")"
    )
  })
  
  output$scatter <- renderPlot({
    req(data(), input$x, input$y)
    req(length(input$x) > 0)
    
    df <- data()
    
    plot(
      df[[input$x[1]]],
      df[[input$y]],
      pch = 19,
      col = "#48cae4",
      main = paste("Scatter:", input$x[1], "vs", input$y),
      xlab = input$x[1],
      ylab = input$y
    )
    abline(
      lm(df[[input$y]] ~ df[[input$x[1]]]),
      col = "red",
      lwd = 2,
      lty = 2
    )
  })
  
  
  output$corr_plot <- renderPlot({
    req(input$x)
    pairs.panels(data()[, input$x, drop = FALSE],
                 method = "spearman", hist.col = "#1591DC",
                 density = TRUE, stars = TRUE, ellipses = FALSE, pch = 19)
  })
  
  output$vif_table <- renderTable({
    req(input$x, input$y)
    
    if (length(input$x) < 2) {
      return(data.frame(Pesan = "Pilih minimal 2 variabel X"))
    }
    
    formula <- as.formula(paste(input$y, "~", paste(input$x, collapse = "+")))
    model <- lm(formula, data = data())
    vif_val <- car::vif(model)
    df_vif <- data.frame(Variabel = names(vif_val), VIF = as.numeric(vif_val))
    df_vif$Keputusan <- ifelse(df_vif$VIF > 10, "Multikolinearitas Tinggi", "Aman")
    df_vif
  })
  
  output$vif_conclusion <- renderText({
    req(input$x, input$y)
    
    if (length(input$x) < 2) {
      return("Pilih minimal 2 variabel X untuk menghitung VIF.")
    }
    
    formula <- as.formula(paste(input$y, "~", paste(input$x, collapse = "+")))
    model <- lm(formula, data = data())
    vif_val <- car::vif(model)
    if (any(vif_val > 10)) {
      paste("Terdapat multikolinearitas pada variabel:",
            paste(names(vif_val[vif_val > 10]), collapse = ", "),
            ". Disarankan untuk menghapus atau transformasi variabel tersebut.")
    } else {
      "Tidak terdapat masalah multikolinearitas pada model."
    }
  })
  
  output$ccf_plot_ui <- renderUI({
    req(input$x)
    # buat plotOutput satu per variabel
    plot_list <- lapply(input$x, function(var) {
      plotOutput(paste0("ccf_plot_", var), height = "250px")
    })
    do.call(tagList, plot_list)
  })
  
  observe({
    req(input$x, input$y)
    for (var in input$x) {
      local({
        v <- var
        output[[paste0("ccf_plot_", v)]] <- renderPlot({
          ccf(
            data_ccf()[[v]],
            data_ccf()[[input$y]],
            lag.max = input$max_lag,
            main = paste(v, "vs", input$y)
          )
        })
      })
    }
  })
  
  output$info <- renderText({
    req(data(), input$x, input$y)
    
    df <- data()
    x <- input$x[1]
    y <- input$y
    
    cor_val <- cor(df[[x]], df[[y]], use = "complete.obs")
    
    paste0(
      "X: ", x,
      "\nY: ", y,
      "\nN: ", nrow(df),
      "\nMean Y: ", round(mean(df[[y]], na.rm = TRUE), 2),
      "\nKorelasi X-Y: ", round(cor_val, 3)
    )
  })
  
  
  
  # =========================
  # SEBARAN SPASIAL START
  # =========================
  
  # 🔥 pastikan tipe sama
  geo_data$KDPKAB <- as.character(geo_data$KDPKAB)
  
  selected_kab <- reactiveVal(NULL)
  
  observeEvent(input$peta_shape_click, {
    selected_kab(as.character(input$peta_shape_click$id))
  })
  
  # =========================
  # DATA PER KABUPATEN
  # =========================
  data_kabupaten <- reactive({
    req(selected_kab())
    req(data())
    
    data() %>%
      dplyr::mutate(KDPKAB = as.character(KDPKAB)) %>%
      dplyr::filter(KDPKAB == selected_kab())
  })
  
  # =========================
  # PLOT KABUPATEN
  # =========================
  output$plot_kabupaten <- renderPlot({
    req(data_kabupaten())
    
    df <- data_kabupaten()
    
    plot(df$Tahun, df$WSD,
         type = "l",
         col = "#0d6efd",
         lwd = 2,
         xlab = "Tahun",
         ylab = "Jumlah Kasus",
         main = paste("Tren:", unique(df$`Kabupaten/Kota`)))
    
    points(df$Tahun, df$WSD, col = "#0d6efd", pch = 16)
  })
  
  output$selected_kab_text <- renderText({
    if (is.null(selected_kab())) {
      "Klik wilayah pada peta"
    } else {
      paste("Kabupaten terpilih:", selected_kab())
    }
  })
  
  # =========================
  # DATA PETA
  # =========================
  data_peta <- reactive({
    req(data())
    req(input$map_tahun)
    req(input$map_var)
    
    df <- data()
    
    if (!(input$map_var %in% names(df))) return(NULL)
    
    df <- df %>%
      dplyr::filter(Tahun == input$map_tahun)
    
    if (nrow(df) == 0) return(NULL)
    
    df %>%
      dplyr::group_by(KDPKAB) %>%
      dplyr::summarise(
        Value = sum(.data[[input$map_var]], na.rm = TRUE),
        .groups = "drop"
      ) %>%
      dplyr::mutate(KDPKAB = as.character(KDPKAB))
  })
  
  # =========================
  # JOIN GEO
  # =========================
  geo_joined <- reactive({
    dp <- data_peta()
    req(dp)
    
    gj <- dplyr::left_join(geo_data, dp, by = "KDPKAB")
    
    if (!"Value" %in% names(gj)) return(NULL)
    if (all(is.na(gj$Value))) return(NULL)
    
    gj
  })
  
  # =========================
  # MAP
  # =========================
  output$peta <- renderLeaflet({
    
    gj <- geo_joined()
    
    if (is.null(gj)) {
      return(
        leaflet() %>%
          addProviderTiles(providers$CartoDB.Positron) %>%
          setView(lng = 102.5, lat = 0.5, zoom = 7)
      )
    }
    
    # FIX DATA
    gj$Value <- as.numeric(gj$Value)
    gj$Value[is.na(gj$Value)] <- 0
    gj$WADMKK[is.na(gj$WADMKK)] <- "Unknown"
    
    # FIX GEOMETRY
    gj <- sf::st_make_valid(gj)
    gj <- gj[!sf::st_is_empty(gj), ]
    gj <- sf::st_transform(gj, 4326)
    
    # PALETTE
    pal <- colorNumeric(
      palette = c("#e3f2fd", "#90caf9", "#42a5f5", "#1e88e5", "#0d47a1"),
      domain  = gj$Value
    )
    
    # LABEL
    labels <- sprintf(
      "<div style='font-size:13px'>
     <strong>%s</strong><br/>
     Tahun: %s<br/>
     %s: <b>%s</b>
     </div>",
      gj$WADMKK,
      input$map_tahun,
      input$map_var,
      gj$Value
    ) %>% lapply(htmltools::HTML)
    
    leaflet(gj) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      
      addPolygons(
        fillColor   = ~pal(Value),
        fillOpacity = 0.75,
        color       = "#ffffff",
        weight      = 1.5,
        
        highlightOptions = highlightOptions(
          weight = 4,
          color  = "#0d6efd",
          fillOpacity = 0.9,
          bringToFront = TRUE
        ),
        
        label = labels,
        layerId = ~KDPKAB
      ) %>%
      
      addLegend(
        pal = pal,
        values = gj$Value,
        title = input$map_var,
        position = "bottomright"
      ) %>%
      
      setView(lng = 102.5, lat = 0.5, zoom = 7)
  })
  
  # =========================
  # TABLE MAP
  # =========================
  output$map_table <- renderTable({
    gj <- geo_joined()
    
    if (is.null(gj)) return(NULL)
    
    df <- as.data.frame(gj)
    
    data.frame(
      Kabupaten = df$WADMKK,
      Nilai     = ifelse(is.na(df$Value), 0, df$Value)
    )
  })
  
  # =========================
  # SEBARAN SPASIAL END
  # =========================
  
  # ✅ Satu reactive untuk CCF, dipakai tabel dan model
  best_lag_result <- reactive({
    req(input$x, input$y)
    result <- data.frame()
    for (var in input$x) {
      ccf_res <- ccf(
        data_ccf()[[var]],
        data_ccf()[[input$y]],
        lag.max = input$max_lag,
        plot = FALSE
      )
      df <- data.frame(Lag = as.numeric(ccf_res$lag), CCF = as.numeric(ccf_res$acf))
      df_pos <- df[df$Lag >= 0, ]
      best <- df_pos[which.max(abs(df_pos$CCF)), ]
      result <- rbind(result, data.frame(
        Variabel = var,
        Lag = as.integer(best$Lag),
        Korelasi = round(best$CCF, 3)
      ))
    }
    result
  })
  
  observeEvent(input$apply_hist, {
    updateSelectInput(session, "hist_var", selected = input$hist_var_modal)
    removeModal()
  })
  observeEvent(input$btn_hist_var, {
    req(data())
    
    df <- data()
    num_cols <- names(df)[sapply(df, is.numeric)]
    
    showModal(modalDialog(
      title = "Pilih Variabel Histogram",
      selectInput(
        "hist_var_modal",
        "Variabel:",
        choices = num_cols,
        selected = input$hist_var %||% num_cols[1]
      ),
      easyClose = TRUE,
      footer = tagList(
        modalButton("Tutup"),
        actionButton("apply_hist", "Pilih")
      )
    ))
  })
  
  #PLOT TREND VARIABEL X

  
  output$trend <- renderPlot({
    req(data(), input$x)
    
    df <- data()
    df$date <- as.Date(df$Date, origin = "1899-12-30")
    
    df_long <- tidyr::pivot_longer(
      df,
      cols = all_of(input$x),
      names_to = "variabel",
      values_to = "nilai"
    )
    
    ggplot(df_long, aes(x = date, y = nilai, color = variabel)) +
      geom_line() +
      facet_wrap(~variabel, scales = "free_y", ncol = 1) +
      labs(title = "Trend Semua Variabel X") +
      theme_minimal() +
      theme(
        panel.background = element_blank(),
        plot.background = element_blank(),
        strip.background = element_blank(),
        strip.text = element_text(face = "bold"),
        legend.position = "none",
        axis.title = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.minor = element_blank()
      )
  })
  
  data_ccf <- reactive({
    
    req(data())
    
    data() %>%
      group_by(Tahun, Bulan) %>%
      summarise(
        Curah_hujan = sum(Curah_hujan, na.rm = TRUE),
        Suhu = mean(Suhu, na.rm = TRUE),
        Kelembapan = mean(Kelembapan, na.rm = TRUE),
        Badan_air = sum(Badan_air, na.rm = TRUE),
        
        WSD = sum(WSD, na.rm = TRUE),
        WBD = sum(WBD, na.rm = TRUE),
        WWD = sum(WWD, na.rm = TRUE),
        WVD = sum(WVD, na.rm = TRUE),
        
        .groups = "drop"
      )
    
  })
  
  output$ccf_table <- renderTable({
    df <- best_lag_result()
    df$Lag <- as.integer(df$Lag)        # Lag tetap bulat
    df$Korelasi <- round(df$Korelasi, 3) # Korelasi 3 desimal
    df
  })
  
  models <- reactiveVal(list())
  
  observeEvent(input$run_model, {
    req(input$x, input$y, input$model_type)
    
    # ===== BENTUK DATA DENGAN LAG =====
    lag_info <- best_lag_result()
    df_model <- data() %>%
      arrange(KDPKAB, Date) %>%
      group_by(KDPKAB)
    
    for (i in 1:nrow(lag_info)) {
      var <- lag_info$Variabel[i]
      lag <- lag_info$Lag[i]
      if (lag != 0) {
        col_name <- paste0(var, "_lag", lag)
        df_model[[col_name]] <- dplyr::lag(df_model[[var]], lag)
        df_model[[var]] <- NULL
      }
    }
    
    df_model <- df_model %>% ungroup() %>% na.omit()
    
    predictors <- ifelse(lag_info$Lag == 0, lag_info$Variabel,
                         paste0(lag_info$Variabel, "_lag", lag_info$Lag))
    formula <- as.formula(paste(input$y, "~", paste(predictors, collapse = " + ")))
    
    # ===== FIT MODEL YANG DIPILIH =====
    result_models <- list()
    
    if ("Poisson" %in% input$model_type) {
      result_models[["Poisson"]] <- glm(formula, data = df_model, family = poisson())
    }
    if ("Negative Binomial" %in% input$model_type) {
      result_models[["Negative Binomial"]] <- MASS::glm.nb(formula, data = df_model)
    }
    if ("Generalized Poisson" %in% input$model_type) {
      result_models[["Generalized Poisson"]] <- VGAM::vglm(formula, VGAM::genpoisson0(), data = df_model)
    }
    
    models(result_models)
  })
  
  # ===== RENDER HASIL =====
  output$model_results_ui <- renderUI({
    req(length(models()) > 0)
    
    tab_list <- lapply(names(models()), function(nm) {
      tabPanel(nm, uiOutput(paste0("tbl_", gsub(" ", "_", nm))))
    })
    
    do.call(tabsetPanel, tab_list)
  })
  
  observe({
    req(length(models()) > 0)
    
    format_val <- function(x, digits = 4) {
      ifelse(abs(x) < 0.0001,
             formatC(x, format = "e", digits = 2),
             round(x, digits))
    }
    
    for (nm in names(models())) {
      local({
        name <- nm
        id <- paste0("tbl_", gsub(" ", "_", name))
        m <- models()[[name]]
        
        # ===== PROSES KOEFISIEN =====
        if (inherits(m, "vglm")) {
          coef_mat <- summary(m)@coef3
          coef_mat <- coef_mat[!grepl(":2", rownames(coef_mat)), ]
          rownames(coef_mat) <- gsub(":1", "", rownames(coef_mat))
          
          aic_val     <- round(AIC(m), 3)
          loglik_val  <- round(as.numeric(logLik(m)), 3)
          info_extra  <- NULL
          
        } else {
          coef_mat <- coef(summary(m))
          
          aic_val    <- round(AIC(m), 3)
          loglik_val <- round(as.numeric(logLik(m)), 3)
          null_dev   <- round(summary(m)$null.deviance, 3)
          res_dev    <- round(summary(m)$deviance, 3)
          info_extra <- tagList(
            tags$tr(
              tags$td("Null Deviance", style = "padding: 4px 12px;"),
              tags$td(null_dev, style = "padding: 4px 12px;")
            ),
            tags$tr(
              tags$td("Residual Deviance", style = "padding: 4px 12px;"),
              tags$td(res_dev, style = "padding: 4px 12px;")
            )
          )
        }
        
        df <- data.frame(
          Variabel  = rownames(coef_mat),
          Estimate  = format_val(coef_mat[, 1]),
          Std.Error = format_val(coef_mat[, 2]),
          z.value   = round(coef_mat[, 3], 4),
          p.value   = round(coef_mat[, 4], 4)
        )
        df$Sig <- ifelse(df$p.value < 0.001, "***",
                         ifelse(df$p.value < 0.01,  "**",
                                ifelse(df$p.value < 0.05,  "*",
                                       ifelse(df$p.value < 0.1,   ".", ""))))
        
        # ===== RENDER TABEL KOEFISIEN =====
        output[[paste0(id, "_coef")]] <- renderTable({ df }, digits = 4)
        
        # ===== RENDER UI GABUNGAN =====
        output[[id]] <- renderUI({
          tagList(
            
            # Koefisien
            h6("Estimasi Parameter", 
               style = "font-weight: bold; margin-top: 16px; margin-bottom: 8px;"),
            tableOutput(paste0(id, "_coef")),
            
            hr(),
            
            # Info fit
            h6("Informasi Model", 
               style = "font-weight: bold; margin-bottom: 8px;"),
            tags$table(
              class = "table table-sm table-bordered",
              style = "width: auto; font-size: 13px;",
              tags$thead(
                tags$tr(
                  tags$th("Metrik", style = "padding: 4px 12px;"),
                  tags$th("Nilai",  style = "padding: 4px 12px;")
                )
              ),
              tags$tbody(
                tags$tr(
                  tags$td("AIC", style = "padding: 4px 12px;"),
                  tags$td(aic_val, style = "padding: 4px 12px;")
                ),
                tags$tr(
                  tags$td("Log-Likelihood", style = "padding: 4px 12px;"),
                  tags$td(loglik_val, style = "padding: 4px 12px;")
                ),
                info_extra
              )
            )
          )
        })
      })
    }
  })
  output$simultan_test <- renderTable({
    req(length(models()) > 0)
    
    m <- best_model()$model
    
    null_m <- update(m, . ~ 1)
    
    lrt <- anova(null_m, m, test = "Chisq")
    
    data.frame(
      Chi_Square = round(lrt$Deviance[2] - lrt$Deviance[1], 3),
      DF         = lrt$Df[2] - lrt$Df[1],
      P_Value    = round(lrt$`Pr(>Chi)`[2], 5),
      Keputusan  = ifelse(lrt$`Pr(>Chi)`[2] < 0.05,
                          "Signifikan",
                          "Tidak signifikan")
    )
  })
  
  output$comparison <- renderTable({
    req(length(models()) > 0)
    
    do.call(rbind, lapply(names(models()), function(nm) {
      m <- models()[[nm]]
      
      if (inherits(m, "vglm")) {
        data.frame(
          Model  = nm,
          df     = length(coef(m)),
          AIC    = round(VGAM::AICvlm(m), 3),
          BIC    = round(VGAM::BICvlm(m), 3),
          LogLik = round(as.numeric(logLik(m)[1]), 3)
        )
      } else {
        data.frame(
          Model  = nm,
          df     = attr(logLik(m), "df"),
          AIC    = round(AIC(m), 3),
          BIC    = round(BIC(m), 3),
          LogLik = round(as.numeric(logLik(m)), 3)
        )
      }
    }))
  })
  
  output$comparison_plot <- renderPlot({
    req(length(models()) > 0)
    
    df <- do.call(rbind, lapply(names(models()), function(nm) {
      m <- models()[[nm]]
      aic <- if (inherits(m, "vglm")) as.numeric(VGAM::AICvlm(m)[1]) else as.numeric(AIC(m))
      bic <- if (inherits(m, "vglm")) as.numeric(VGAM::BICvlm(m)[1]) else as.numeric(BIC(m))
      data.frame(
        Model  = nm,
        Metrik = c("AIC", "BIC"),
        Nilai  = c(aic, bic)
      )
    }))
    
    ggplot(df, aes(x = Model, y = Nilai, fill = Model)) +
      geom_bar(stat = "identity", width = 0.6) +
      geom_text(aes(label = round(Nilai, 1)),
                vjust = -0.5, size = 3.5, fontface = "bold") +
      facet_wrap(~ Metrik, ncol = 2) +  # skala sama karena AIC & BIC setara
      scale_fill_manual(values = c(
        "Poisson"             = "#ffd60a",
        "Negative Binomial"   = "#80ffdb",
        "Generalized Poisson" = "#ff002b"
      )) +
      labs(title = "Perbandingan AIC & BIC", x = NULL, y = "Nilai") +
      theme_minimal() +
      theme(
        legend.position    = "none",
        strip.text         = element_text(face = "bold", size = 11),
        axis.text.x        = element_text(size = 9, angle = 15, hjust = 1),
        panel.grid.major.x = element_blank(),
        plot.title         = element_text(face = "bold", size = 13, hjust = 0.5)
      )
  })
  output$overdisp <- renderTable({
    req(input$y, data())
    
    Y <- data()[[input$y]]
    n <- length(Y)
    mean_y <- mean(Y, na.rm = TRUE)
    var_y  <- var(Y, na.rm = TRUE)
    dispersion_ratio <- var_y / mean_y
    chi_sq <- (n - 1) * var_y / mean_y
    p_value <- pchisq(chi_sq, df = n - 1, lower.tail = FALSE)
    
    data.frame(
      Variabel          = input$y,
      Mean              = round(mean_y, 3),
      Varians           = round(var_y, 3),
      Chi_square        = round(chi_sq, 3),
      P_value           = round(p_value, 6)
    )
  })
  
  output$best_model_conclusion <- renderUI({
    req(length(models()) > 0)
    
    # hitung AIC semua model
    aic_vals <- sapply(names(models()), function(nm) {
      m <- models()[[nm]]
      if (inherits(m, "vglm")) as.numeric(VGAM::AICvlm(m)[1]) else as.numeric(AIC(m))
    })
    
    best_name <- names(which.min(aic_vals))
    best_aic  <- round(min(aic_vals), 3)
    
    div(
      style = "padding: 8px;",
      tags$p(
        "Model terbaik berdasarkan AIC terkecil adalah ",
        tags$strong(best_name, style = "color: #0d6efd;"),
        paste0(" dengan AIC = ", best_aic, ".")
      ),
      tags$p(
        style = "color: #6c757d; font-size: 13px;",
        "Semakin kecil nilai AIC dan BIC, semakin baik model dalam menjelaskan data."
      )
    )
  })
  # ===== HELPER: ambil model terbaik =====
  best_model <- reactive({
    req(length(models()) > 0)
    
    aic_vals <- sapply(names(models()), function(nm) {
      m <- models()[[nm]]
      if (inherits(m, "vglm")) as.numeric(VGAM::AICvlm(m)[1]) else as.numeric(AIC(m))
    })
    
    best_name <- names(which.min(aic_vals))
    list(name = best_name, model = models()[[best_name]])
  })
  
  # ===== INFO MODEL TERBAIK =====
  output$best_model_info <- renderUI({
    req(best_model())
    
    nm <- best_model()$name
    m  <- best_model()$model
    
    aic <- if (inherits(m, "vglm")) round(as.numeric(VGAM::AICvlm(m)[1]), 3) else round(AIC(m), 3)
    bic <- if (inherits(m, "vglm")) round(as.numeric(VGAM::BICvlm(m)[1]), 3) else round(BIC(m), 3)
    
    div(
      style = "padding: 8px;",
      tags$p(
        "Model terbaik adalah ",
        tags$strong(nm, style = "color: #0d6efd; font-size: 15px;"),
        paste0(" dengan AIC = ", aic, " dan BIC = ", bic, ".")
      )
    )
  })
  
  # ===== PERSAMAAN MODEL =====
  output$model_equation <- renderUI({
    req(best_model())
    
    m <- best_model()$model
    
    if (inherits(m, "vglm")) {
      coef_mat <- summary(m)@coef3
      coef_mat <- coef_mat[!grepl(":2", rownames(coef_mat)), ]
      rownames(coef_mat) <- gsub(":1", "", rownames(coef_mat))
      coefs <- coef_mat[, 1]
    } else {
      coefs <- coef(m)
    }
    
    # bentuk persamaan
    intercept <- round(coefs[1], 4)
    terms <- coefs[-1]
    
    term_str <- paste(sapply(names(terms), function(v) {
      val <- round(terms[[v]], 4)
      if (val >= 0) paste0(" + ", val, "(", v, ")")
      else paste0(" - ", abs(val), "(", v, ")")
    }), collapse = "")
    
    equation <- paste0("ln(μ) = ", intercept, term_str)
    
    div(
      style = "padding: 8px; font-family: monospace; font-size: 14px; 
             background: #f8f9fa; border-radius: 6px; padding: 12px;",
      equation
    )
  })
  
  # ===== TABEL KOEFISIEN + IRR =====
  output$interp_table <- renderTable({
    req(best_model())
    
    m <- best_model()$model
    
    format_val <- function(x, digits = 4) {
      ifelse(abs(x) < 0.0001,
             formatC(x, format = "e", digits = 2),
             round(x, digits))
    }
    
    if (inherits(m, "vglm")) {
      coef_mat <- summary(m)@coef3
      coef_mat <- coef_mat[!grepl(":2", rownames(coef_mat)), ]
      rownames(coef_mat) <- gsub(":1", "", rownames(coef_mat))
    } else {
      coef_mat <- coef(summary(m))
    }
    
    df <- data.frame(
      Variabel  = rownames(coef_mat),
      Estimate  = format_val(coef_mat[, 1]),
      IRR       = round(exp(coef_mat[, 1]), 4),
      Std.Error = format_val(coef_mat[, 2]),
      z.value   = round(coef_mat[, 3], 4),
      p.value   = round(coef_mat[, 4], 4)
    )
    
    df$Sig <- ifelse(df$p.value < 0.001, "***",
                     ifelse(df$p.value < 0.01,  "**",
                            ifelse(df$p.value < 0.05,  "*",
                                   ifelse(df$p.value < 0.1,   ".", ""))))
    df
  }, digits = 4)
  
  # ===== KESIMPULAN =====
  output$interp_conclusion <- renderUI({
    req(best_model())
    
    m  <- best_model()$model
    nm <- best_model()$name
    
    if (inherits(m, "vglm")) {
      coef_mat <- summary(m)@coef3
      coef_mat <- coef_mat[!grepl(":2", rownames(coef_mat)), ]
      rownames(coef_mat) <- gsub(":1", "", rownames(coef_mat))
      p_vals <- coef_mat[-1, 4]  # buang intercept
    } else {
      coef_mat <- coef(summary(m))
      p_vals <- coef_mat[-1, 4]
    }
    
    sig_vars    <- names(p_vals[p_vals < 0.05])
    nonsig_vars <- names(p_vals[p_vals >= 0.05])
    
    # teks signifikan
    sig_text <- if (length(sig_vars) > 0) {
      paste(sig_vars, collapse = ", ")
    } else {
      "tidak ada variabel yang signifikan"
    }
    
    # teks tidak signifikan
    nonsig_text <- if (length(nonsig_vars) > 0) {
      paste(nonsig_vars, collapse = ", ")
    } else {
      NULL
    }
    
    div(
      style = "padding: 8px; line-height: 1.8;",
      tags$p(
        paste0("Berdasarkan model terbaik yaitu ", nm, 
               ", analisis regresi count data menunjukkan bahwa variabel yang ",
               "berpengaruh signifikan terhadap ", input$y, " adalah ",
               sig_text, " (p-value < 0.05).")
      ),
      if (!is.null(nonsig_text)) {
        tags$p(
          paste0("Sedangkan variabel ", nonsig_text, 
                 " tidak berpengaruh signifikan terhadap ", input$y, 
                 " (p-value ≥ 0.05).")
        )
      },
      tags$p(
        style = "color: #6c757d; font-size: 13px;",
        "Catatan: Nilai IRR (Incidence Rate Ratio) = exp(Estimate) menunjukkan 
       perubahan rata-rata jumlah kasus untuk setiap kenaikan 1 satuan variabel prediktor."
      )
    )
  })
}


shinyApp(ui, server)