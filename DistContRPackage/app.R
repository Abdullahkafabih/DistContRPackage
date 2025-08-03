library(shiny)
library(shinythemes)
library(DistCont)
library(ggplot2)
library(readxl)
library(dplyr)
library(shinyjs)
library(knitr)

# UI definition
ui <- fluidPage(
  theme = shinytheme("flatly"),
  useShinyjs(),
  tags$head(
    tags$style(HTML("
      .well {
        background-color: #f8f9fa;
        border-radius: 5px;
        box-shadow: 0 1px 3px rgba(0,0,0,0.1);
      }
      .info-box {
        background-color: #e9f7ef;
        padding: 15px;
        border-radius: 5px;
        margin-bottom: 15px;
        border-left: 4px solid #28a745;
      }
      .result-box {
        background-color: #f8f9fa;
        padding: 15px;
        border-radius: 5px;
        margin-bottom: 15px;
        border: 1px solid #dee2e6;
      }
      .nav-tabs {
        margin-bottom: 15px;
      }
      .tab-content {
        padding-top: 15px;
      }
      .dist-plot-container {
        margin-bottom: 20px;
      }
      .fancy-title {
        background: linear-gradient(135deg, #9b59b6 0%, #3498db 50%);
        color: white;
        padding: 20px;
        border-radius: 5px;
        margin-bottom: 20px;
        box-shadow: 0 4px 12px rgba(0,0,0,0.15);
        text-align: center;
        border-bottom: 4px solid #2980b9;
      }
      .fancy-title h2 {
        margin: 0;
        font-size: 28px;
        font-weight: 700;
        letter-spacing: 1px;
        text-shadow: 1px 1px 4px rgba(0,0,0,0.2);
      }
      .fancy-title p {
        margin: 12px 0 0;
        font-size: 16px;
        opacity: 0.95;
        font-weight: 300;
      }
       .fancy-title {
    position: sticky;
    top: 0;
    z-index: 1000;
    margin-bottom: 0 !important;
  }
    "))
  ),

  titlePanel(
    div(class="fancy-title",
      h2("Analisis Distribusi Kontinu", style = "color: #2c3e50;"),
      p("Aplikasi untuk analisis distribusi normal dan eksponensial dengan menggunakan Package DistCont", style = "color: ##2c3e50;"),
      windowTitle = "Analisis Distribusi Kontinu"
    )
  ),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      wellPanel(
        h4("Input Data", style = "color: #2c3e50;"),
        radioButtons("input_type", "Pilih Jenis Input:",
                     choices = c("Manual" = "manual", "Upload File" = "file"),
                     selected = "manual"),

        conditionalPanel(
          condition = "input.input_type == 'manual'",
          textAreaInput("manual_data", "Masukkan data (pisahkan dengan koma):",
                        value = "1.2, 2.3, 3.4, 4.5, 5.6",
                        placeholder = "Contoh: 1.2, 3.4, 5.6"),
          helpText("Masukkan data numerik yang akan dianalisis, pisahkan dengan koma."),

          h5("Parameter Distribusi Normal"),
          numericInput("mean_manual", "Mean:", value = 0, step = 0.1),
          numericInput("sd_manual", "Standar Deviasi:", value = 1, min = 0.1, step = 0.1),

          h5("Parameter Distribusi Eksponensial"),
          numericInput("rate_manual", "Rate (λ):", value = 1, min = 0.1, step = 0.1),
          helpText("Rate = 1/mean. Contoh: rate=0.5 berarti mean=2")
        ),

        conditionalPanel(
          condition = "input.input_type == 'file'",
          fileInput("file_input", "Pilih File Excel/CSV",
                    accept = c(".xlsx", ".xls", ".csv")),
          helpText("Format file yang didukung: .xlsx, .xls, .csv"),

          selectInput("column_select", "Pilih Kolom Data:", choices = NULL),
          helpText("Pilih kolom numerik yang akan dianalisis"),

          h5("Parameter Distribusi Normal"),
          numericInput("mean_file", "Mean:", value = 0, step = 0.1),
          numericInput("sd_file", "Standar Deviasi:", value = 1, min = 0.1, step = 0.1),

          h5("Parameter Distribusi Eksponensial"),
          numericInput("rate_file", "Rate (λ):", value = 1, min = 0.1, step = 0.1)
        ),

        actionButton("analyze", "Analisis Data",
                     class = "btn-primary btn-block",
                     icon = icon("chart-bar")),

        div(class = "info-box",
            h5("Panduan Penggunaan:"),
            tags$ul(
              tags$li("Input data bisa manual atau dari file"),
              tags$li("Set parameter distribusi sesuai kebutuhan"),
              tags$li("Klik 'Analisis Data' untuk memproses"),
              tags$li("Hasil akan muncul di tab-tab utama")
            )
        )
      )
    ),

    mainPanel(
      tabsetPanel(
        id = "main_tabs",
        tabPanel("Analisis Data",
                 h3("Analisis Distribusi untuk Data Input"),

                 div(class = "result-box",
                     h4("Ringkasan Statistik Data"),
                     verbatimTextOutput("data_summary")
                 ),

                 plotOutput("data_histogram"),

                 tabsetPanel(
                   tabPanel("Distribusi Normal",
                            h4("Analisis Distribusi Normal"),

                            fluidRow(
                              column(6,
                                     div(class = "dist-plot-container",
                                         h5("Fungsi Kepadatan Probabilitas (PDF)"),
                                         plotOutput("norm_pdf_plot"),
                                         verbatimTextOutput("norm_pdf_output")
                                     )
                              ),
                              column(6,
                                     div(class = "dist-plot-container",
                                         h5("Fungsi Distribusi Kumulatif (CDF)"),
                                         plotOutput("norm_cdf_plot"),
                                         verbatimTextOutput("norm_cdf_output")
                                     )
                              )
                            ),

                            div(class = "result-box",
                                h4("Uji Normalitas Data"),
                                verbatimTextOutput("normality_test_output"),
                                plotOutput("qq_plot"),
                                textOutput("normality_conclusion")
                            ),

                            div(class = "info-box",
                                h5("Interpretasi Distribusi Normal:"),
                                tags$ul(
                                  tags$li("PDF menunjukkan densitas probabilitas pada setiap titik"),
                                  tags$li("CDF menunjukkan probabilitas kumulatif sampai suatu titik"),
                                  tags$li("Uji normalitas menentukan apakah data mengikuti distribusi normal"),
                                  tags$li("Q-Q Plot membantu visualisasi normalitas - titik yang mendekati garis menunjukkan normalitas")
                                )
                            )
                   ),

                   tabPanel("Distribusi Eksponensial",
                            h4("Analisis Distribusi Eksponensial"),

                            fluidRow(
                              column(6,
                                     div(class = "dist-plot-container",
                                         h5("Fungsi Kepadatan Probabilitas (PDF)"),
                                         plotOutput("exp_pdf_plot"),
                                         verbatimTextOutput("exp_pdf_output")
                                     )
                              ),
                              column(6,
                                     div(class = "dist-plot-container",
                                         h5("Fungsi Distribusi Kumulatif (CDF)"),
                                         plotOutput("exp_cdf_plot"),
                                         verbatimTextOutput("exp_cdf_output")
                                     )
                              )
                            ),

                            div(class = "result-box",
                                h4("Verifikasi Memoryless Property"),
                                fluidRow(
                                  column(4, numericInput("t_value", "Nilai t:", value = 2, min = 0, step = 0.1)),
                                  column(4, numericInput("s_value", "Nilai s:", value = 3, min = 0, step = 0.1)),
                                  column(4, br(), actionButton("check_memoryless", "Verifikasi",
                                                               class = "btn-primary"))
                                ),
                                verbatimTextOutput("memoryless_output"),
                                textOutput("memoryless_conclusion")
                            ),

                            div(class = "info-box",
                                h5("Interpretasi Distribusi Eksponensial:"),
                                tags$ul(
                                  tags$li("PDF menunjukkan probabilitas kegagalan pada waktu tertentu"),
                                  tags$li("CDF menunjukkan probabilitas kegagalan sampai waktu tertentu"),
                                  tags$li("Memoryless property berarti P(X>t+s|X>t) = P(X>s)"),
                                  tags$li("Distribusi eksponensial adalah satu-satunya distribusi kontinu dengan sifat memoryless")
                                )
                            )
                   )
                 )
        ),

        tabPanel("Simulasi Data",
                 h3("Simulasi Distribusi Kontinu"),

                 tabsetPanel(
                   tabPanel("Distribusi Normal",
                            h4("Simulasi Distribusi Normal"),

                            fluidRow(
                              column(4,
                                     numericInput("norm_sim_size", "Jumlah Data:",
                                                  value = 100, min = 10, max = 10000, step = 10),
                                     numericInput("norm_sim_mean", "Mean:", value = 0, step = 0.1),
                                     numericInput("norm_sim_sd", "Standar Deviasi:", value = 1, min = 0.1, step = 0.1)
                              ),
                              column(4,
                                     br(),
                                     actionButton("run_norm_sim", "Jalankan Simulasi",
                                                  class = "btn-primary"),
                                     br(), br(),
                                     downloadButton("download_norm", "Download Data",
                                                    class = "btn-success")
                              )
                            ),

                            plotOutput("norm_sim_plot"),

                            div(class = "result-box",
                                h4("Ringkasan Data Simulasi"),
                                verbatimTextOutput("norm_sim_summary")
                            ),

                            div(class = "info-box",
                                h5("Panduan Simulasi Normal:"),
                                tags$ul(
                                  tags$li("Hasil simulasi akan mengikuti distribusi normal dengan parameter yang ditentukan"),
                                  tags$li("Histogram akan dibandingkan dengan kurva teoritis"),
                                  tags$li("Data hasil simulasi dapat diunduh untuk analisis lebih lanjut")
                                )
                            )
                   ),

                   tabPanel("Distribusi Eksponensial",
                            h4("Simulasi Distribusi Eksponensial"),

                            fluidRow(
                              column(4,
                                     numericInput("exp_sim_size", "Jumlah Data:",
                                                  value = 100, min = 10, max = 10000, step = 10),
                                     numericInput("exp_sim_rate", "Rate (λ):", value = 1, min = 0.1, step = 0.1)
                              ),
                              column(4,
                                     br(),
                                     actionButton("run_exp_sim", "Jalankan Simulasi",
                                                  class = "btn-primary"),
                                     br(), br(),
                                     downloadButton("download_exp", "Download Data",
                                                    class = "btn-success")
                              )
                            ),

                            plotOutput("exp_sim_plot"),

                            div(class = "result-box",
                                h4("Ringkasan Data Simulasi"),
                                verbatimTextOutput("exp_sim_summary")
                            ),

                            div(class = "info-box",
                                h5("Panduan Simulasi Eksponensial:"),
                                tags$ul(
                                  tags$li("Hasil simulasi akan mengikuti distribusi eksponensial dengan parameter yang ditentukan"),
                                  tags$li("Histogram akan dibandingkan dengan kurva teoritis"),
                                  tags$li("Data hasil simulasi dapat diunduh untuk analisis lebih lanjut")
                                )
                            )
                   )
                 )
        ),

        tabPanel("Panduan",
                 h3("Panduan Penggunaan Aplikasi"),

                 div(class = "info-box",
                     h4("Analisis Data"),
                     tags$ul(
                       tags$li("Input data bisa dimasukkan manual atau melalui file"),
                       tags$li("Set parameter distribusi normal (mean, SD) dan eksponensial (rate)"),
                       tags$li("Klik 'Analisis Data' untuk melihat hasil"),
                       tags$li("Hasil analisis meliputi PDF, CDF, dan uji statistik")
                     )
                 ),

                 div(class = "info-box",
                     h4("Simulasi Data"),
                     tags$ul(
                       tags$li("Pilih distribusi yang ingin disimulasikan"),
                       tags$li("Tentukan jumlah data dan parameter distribusi"),
                       tags$li("Klik 'Jalankan Simulasi' untuk menghasilkan data"),
                       tags$li("Data hasil simulasi bisa diunduh untuk analisis lebih lanjut")
                     )
                 ),

                 div(class = "info-box",
                     h4("Interpretasi Statistik"),
                     tags$ul(
                       tags$li("Distribusi Normal: Cocok untuk data simetris di sekitar mean"),
                       tags$li("Distribusi Eksponensial: Cocok untuk waktu antar kejadian acak"),
                       tags$li("Memoryless property: Khusus untuk distribusi eksponensial")
                     )
                 )
        )
      )
    )
  )
)

# Server logic
server <- function(input, output, session) {
  # Reactive value untuk menyimpan data dengan inisialisasi default
  data <- reactiveVal(
    list(values = numeric(0), mean = 0, sd = 1, rate = 1)
  )
  norm_sim_data <- reactiveVal(numeric(0))
  exp_sim_data <- reactiveVal(numeric(0))

  # Observers untuk input data
  observeEvent(input$input_type, {
    if (input$input_type == "manual") {
      shinyjs::hide("column_select")
      shinyjs::hide("mean_file")
      shinyjs::hide("sd_file")
      shinyjs::hide("rate_file")
    } else {
      shinyjs::show("column_select")
      shinyjs::show("mean_file")
      shinyjs::show("sd_file")
      shinyjs::show("rate_file")
    }
  })

  # Handle file upload dengan validasi tambahan
  observeEvent(input$file_input, {
    req(input$file_input)

    tryCatch({
      df <- if (grepl("\\.csv$", input$file_input$name)) {
        read.csv(input$file_input$datapath)
      } else {
        read_excel(input$file_input$datapath)
      }

      validate(
        need(nrow(df) > 0, "File yang diunggah kosong"),
        need(ncol(df) > 0, "File tidak memiliki kolom")
      )

      numeric_cols <- names(df)[sapply(df, is.numeric)]
      validate(
        need(length(numeric_cols) > 0, "File tidak memiliki kolom numerik")
      )

      updateSelectInput(session, "column_select",
                        choices = numeric_cols,
                        selected = numeric_cols[1])

    }, error = function(e) {
      showNotification(paste("Error membaca file:", e$message), type = "error")
    })
  })

  # Proses data dengan validasi lebih ketat
  observeEvent(input$analyze, {
    tryCatch({
      if (input$input_type == "manual") {
        req(input$manual_data)

        # Validasi input manual
        validate(
          need(nchar(trimws(input$manual_data)) > 0, "Data manual tidak boleh kosong")
        )

        data_vec <- as.numeric(unlist(strsplit(input$manual_data, ",")))
        data_vec <- data_vec[!is.na(data_vec)]

        validate(
          need(length(data_vec) > 0, "Data tidak valid. Masukkan angka yang dipisahkan koma."),
          need(all(is.finite(data_vec)), "Data mengandung nilai tak hingga")
        )

        data(list(values = data_vec,
                  mean = input$mean_manual,
                  sd = max(input$sd_manual, 0.1), # Pastikan SD tidak nol
                  rate = max(input$rate_manual, 0.1))) # Pastikan rate tidak nol

      } else {
        req(input$file_input, input$column_select)

        df <- if (grepl("\\.csv$", input$file_input$name)) {
          read.csv(input$file_input$datapath)
        } else {
          read_excel(input$file_input$datapath)
        }

        validate(
          need(input$column_select %in% names(df), "Kolom yang dipilih tidak tersedia")
        )

        data_vec <- df[[input$column_select]]
        data_vec <- as.numeric(data_vec)
        data_vec <- data_vec[!is.na(data_vec)]

        validate(
          need(length(data_vec) > 0, "Kolom yang dipilih tidak mengandung data numerik valid"),
          need(all(is.finite(data_vec)), "Data mengandung nilai tak hingga")
        )

        data(list(values = data_vec,
                  mean = input$mean_file,
                  sd = max(input$sd_file, 0.1),
                  rate = max(input$rate_file, 0.1)))
      }

      showNotification("Data berhasil diproses!", type = "message")
      updateTabsetPanel(session, "main_tabs", selected = "Analisis Data")

    }, error = function(e) {
      showNotification(paste("Error:", e$message), type = "error")
    })
  })

  # Output ringkasan data dengan validasi
  output$data_summary <- renderPrint({
    req(data())
    validate(
      need(length(data()$values) > 0, "Tidak ada data untuk ditampilkan. Silakan input data terlebih dahulu.")
    )

    cat("=== RINGKASAN STATISTIK DATA ===\n\n")
    print(summary(data()$values))
    cat("\nStandar Deviasi:", sd(data()$values), "\n")
    cat("Variansi:", var(data()$values), "\n")
    cat("Jumlah Observasi:", length(data()$values), "\n")
    cat("\n=== PARAMETER DISTRIBUSI ===\n")
    cat("\nNormal:\n")
    cat("Mean:", data()$mean, "\n")
    cat("Standar Deviasi:", data()$sd, "\n")
    cat("\nEksponensial:\n")
    cat("Rate (λ):", data()$rate, "\n")
    cat("Mean:", round(1/data()$rate, 4), "\n")
  })

  # Histogram data dengan validasi
  output$data_histogram <- renderPlot({
    req(data())
    validate(
      need(length(data()$values) > 0, "Tidak ada data untuk ditampilkan")
    )

    ggplot(data.frame(x = data()$values), aes(x = x)) +
      geom_histogram(aes(y = ..density..), bins = 30, fill = "skyblue", color = "black", alpha = 0.7) +
      geom_density(color = "red", size = 1) +
      labs(title = "Distribusi Data Input",
           subtitle = paste("Jumlah data:", length(data()$values)),
           x = "Nilai", y = "Densitas") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5),
            plot.subtitle = element_text(hjust = 0.5))
  })

  # Fungsi untuk distribusi normal
  output$norm_pdf_plot <- renderPlot({
    req(data())
    validate(
      need(length(data()$values) > 0, "Tidak ada data untuk ditampilkan"),
      need(data()$sd > 0, "Standar deviasi harus positif")
    )

    sd_val <- max(data()$sd, 0.1) # Pastikan SD tidak nol
    x <- seq(min(data()$values)-3*sd_val, max(data()$values)+3*sd_val, length.out = 200)
    y <- dnorm_manual(x, mean = data()$mean, sd = sd_val)

    ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
      geom_line(color = "blue", size = 1) +
      geom_vline(xintercept = data()$mean, linetype = "dashed", color = "darkblue") +
      labs(title = paste("PDF Normal (μ =", data()$mean, ", σ =", sd_val, ")"),
           x = "x", y = "Densitas") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5))
  })

  output$norm_cdf_plot <- renderPlot({
    req(data())
    x <- seq(min(data()$values)-3*data()$sd, max(data()$values)+3*data()$sd, length.out = 200)
    y <- pnorm_manual(x, mean = data()$mean, sd = data()$sd)

    ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
      geom_line(color = "green", size = 1) +
      geom_vline(xintercept = data()$mean, linetype = "dashed", color = "darkgreen") +
      labs(title = paste("CDF Normal (μ =", data()$mean, ", σ =", data()$sd, ")"),
           x = "x", y = "Probabilitas Kumulatif") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5))
  })

  output$norm_pdf_output <- renderPrint({
    req(data())
    x <- mean(data()$values)  # Evaluasi PDF pada mean data
    pdf_val <- dnorm_manual(x, mean = data()$mean, sd = data()$sd)

    cat("=== PDF NORMAL ===\n\n")
    cat("Nilai PDF pada x =", round(x, 4), ":\n")
    cat(pdf_val, "\n\n")
    cat("Parameter:\n")
    cat("Mean (μ) =", data()$mean, "\n")
    cat("Standar Deviasi (σ) =", data()$sd, "\n")
    cat("\nInterpretasi:\n")
    cat("PDF menunjukkan densitas probabilitas pada titik x =", round(x, 4))
  })

  output$norm_cdf_output <- renderPrint({
    req(data())
    x <- mean(data()$values)  # Evaluasi CDF pada mean data
    cdf_val <- pnorm_manual(x, mean = data()$mean, sd = data()$sd)

    cat("=== CDF NORMAL ===\n\n")
    cat("Nilai CDF pada x =", round(x, 4), ":\n")
    cat(cdf_val, "\n\n")
    cat("Parameter:\n")
    cat("Mean (μ) =", data()$mean, "\n")
    cat("Standar Deviasi (σ) =", data()$sd, "\n")
    cat("\nInterpretasi:\n")
    cat("CDF menunjukkan probabilitas X ≤", round(x, 4))
  })

  # Uji normalitas
  output$normality_test_output <- renderPrint({
    req(data())
    if (length(data()$values) < 3) {
      cat("Data terlalu sedikit untuk uji normalitas (minimal 3 observasi)")
    } else {
      cat("=== HASIL UJI NORMALITAS ===\n\n")
      normality_test(data()$values)
    }
  })

  output$qq_plot <- renderPlot({
    req(data())
    if (length(data()$values) >= 3) {
      qqnorm(data()$values, main = "Normal Q-Q Plot", col = "blue", pch = 19, cex = 1.2)
      qqline(data()$values, col = "red", lwd = 2)
    }
  })

  output$normality_conclusion <- renderText({
    # Validasi dasar data
    if (is.null(data())) {
      return("KESIMPULAN: Data belum tersedia. Silakan input data terlebih dahulu.")
    }

    if (!"values" %in% names(data()) || length(data()$values) < 3) {
      return("KESIMPULAN: Tidak dapat melakukan uji normalitas - data terlalu sedikit (minimal 3 observasi).")
    }

    if (!is.numeric(data()$values)) {
      return("KESIMPULAN: Data harus berupa numerik untuk uji normalitas.")
    }

    if (any(!is.finite(data()$values))) {
      return("KESIMPULAN: Data mengandung nilai NA/Inf, tidak dapat melakukan uji normalitas.")
    }

    tryCatch({
      # Attempt 1: Try default normality test
      test_result <- normality_test(data()$values)

      # Jika hasil utama valid
      if (!is.null(test_result) && "p.value" %in% names(test_result)) {
        p_value <- test_result$p.value
        test_name <- if (!is.null(test_result$method)) test_result$method else "uji normalitas"

        return(paste("KESIMPULAN: Berdasarkan", test_name, "(p-value =",
                     round(p_value, 4), ifelse(p_value > 0.05,
                                               "), data terdistribusi normal (gagal tolak H0).",
                                               "), data TIDAK terdistribusi normal (tolak H0).")))
      }

      # Attempt 2: Fallback to Shapiro-Wilk test if default fails
      tryCatch({
        shapiro_test <- shapiro.test(data()$values)
        if (!is.null(shapiro_test$p.value)) {
          return(paste("KESIMPULAN: Berdasarkan Shapiro-Wilk test (p-value =",
                       round(shapiro_test$p.value, 4), ifelse(shapiro_test$p.value > 0.05,
                                                              "), data terdistribusi normal (gagal tolak H0).",
                                                              "), data TIDAK terdistribusi normal (tolak H0).")))
        }
      }, error = function(e) NULL)

      # Attempt 3: Fallback to Kolmogorov-Smirnov test
      tryCatch({
        ks_test <- ks.test(data()$values, "pnorm", mean = mean(data()$values), sd = sd(data()$values))
        if (!is.null(ks_test$p.value)) {
          return(paste("KESIMPULAN: Berdasarkan Kolmogorov-Smirnov test (p-value =",
                       round(ks_test$p.value, 4), ifelse(ks_test$p.value > 0.05,
                                                         "), data terdistribusi normal (gagal tolak H0).",
                                                         "), data TIDAK terdistribusi normal (tolak H0).")))
        }
      }, error = function(e) NULL)

      # Attempt 4: Visual assessment if all tests fail
      qq_line <- qqnorm(data()$values, plot.it = FALSE)
      correlation <- cor(qq_line$x, qq_line$y)

      if (correlation > 0.975) {
        return(paste("KESIMPULAN: Tidak dapat melakukan uji statistik, tetapi Q-Q plot menunjukkan",
                     "korelasi tinggi (r =", round(correlation, 3), ") dengan garis normal."))
      } else {
        return(paste("KESIMPULAN: Tidak dapat melakukan uji statistik, dan Q-Q plot menunjukkan",
                     "korelasi rendah (r =", round(correlation, 3), ") dengan garis normal."))
      }

    }, error = function(e) {
      return(paste("KESIMPULAN: Gagal melakukan semua metode uji normalitas -",
                   ifelse(grepl("object", e$message), "objek tidak ditemukan",
                          gsub("Error.*:|in.*$", "", e$message))))
    })
  })

  # Fungsi untuk distribusi eksponensial
  output$exp_pdf_plot <- renderPlot({
    req(data())
    x <- seq(0, max(data()$values) + 3*(1/data()$rate), length.out = 200)
    y <- dexp_manual(x, rate = data()$rate)

    ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
      geom_line(color = "blue", size = 1) +
      geom_vline(xintercept = 1/data()$rate, linetype = "dashed", color = "darkblue") +
      labs(title = paste("PDF Eksponensial (λ =", data()$rate, ")"),
           x = "x", y = "Densitas") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5))
  })

  output$exp_cdf_plot <- renderPlot({
    req(data())
    x <- seq(0, max(data()$values) + 3*(1/data()$rate), length.out = 200)
    y <- pexp_manual(x, rate = data()$rate)

    ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
      geom_line(color = "green", size = 1) +
      geom_vline(xintercept = 1/data()$rate, linetype = "dashed", color = "darkgreen") +
      labs(title = paste("CDF Eksponensial (λ =", data()$rate, ")"),
           x = "x", y = "Probabilitas Kumulatif") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5))
  })

  output$exp_pdf_output <- renderPrint({
    req(data())
    x <- 1/data()$rate  # Evaluasi PDF pada mean
    pdf_val <- dexp_manual(x, rate = data()$rate)

    cat("=== PDF EKSPONENSIAL ===\n\n")
    cat("Nilai PDF pada x =", round(x, 4), ":\n")
    cat(pdf_val, "\n\n")
    cat("Parameter:\n")
    cat("Rate (λ) =", data()$rate, "\n")
    cat("Mean =", round(1/data()$rate, 4), "\n")
    cat("\nInterpretasi:\n")
    cat("PDF menunjukkan densitas probabilitas pada titik x =", round(x, 4))
  })

  output$exp_cdf_output <- renderPrint({
    req(data())
    x <- 1/data()$rate  # Evaluasi CDF pada mean
    cdf_val <- pexp_manual(x, rate = data()$rate)

    cat("=== CDF EKSPONENSIAL ===\n\n")
    cat("Nilai CDF pada x =", round(x, 4), ":\n")
    cat(cdf_val, "\n\n")
    cat("Parameter:\n")
    cat("Rate (λ) =", data()$rate, "\n")
    cat("Mean =", round(1/data()$rate, 4), "\n")
    cat("\nInterpretasi:\n")
    cat("CDF menunjukkan probabilitas X ≤", round(x, 4))
  })

  # Memoryless property verification
  observeEvent(input$check_memoryless, {
    req(data())
    t <- input$t_value
    s <- input$s_value

    # Hitung P(X > t + s | X > t) = P(X > s)
    lhs <- (1 - pexp_manual(t + s, rate = data()$rate)) / (1 - pexp_manual(t, rate = data()$rate))
    rhs <- 1 - pexp_manual(s, rate = data()$rate)

    output$memoryless_output <- renderPrint({
      cat("=== VERIFIKASI MEMORYLESS PROPERTY ===\n\n")
      cat("P(X > t + s | X > t) = P(X > s)\n\n")
      cat("Parameter:\n")
      cat("t =", t, "\n")
      cat("s =", s, "\n")
      cat("Rate (λ) =", data()$rate, "\n\n")
      cat("Hasil Perhitungan:\n")
      cat("P(X >", t + s, "| X >", t, ") =", round(lhs, 6), "\n")
      cat("P(X >", s, ") =", round(rhs, 6), "\n\n")
      cat("Selisih:", abs(round(lhs - rhs, 10)), "\n")
    })

    output$memoryless_conclusion <- renderText({
      if (abs(lhs - rhs) < 1e-6) {
        paste("KESIMPULAN: Memoryless property TERPENUHI untuk distribusi eksponensial dengan λ =",
              data()$rate, "karena selisih < 1e-6.")
      } else {
        paste("KESIMPULAN: Memoryless property TIDAK TERPENUHI untuk distribusi eksponensial dengan λ =",
              data()$rate, "karena selisih > 1e-6.")
      }
    })
  })

  # Simulasi distribusi normal
  observeEvent(input$run_norm_sim, {
    sim_data <- rnorm_manual(input$norm_sim_size,
                             mean = input$norm_sim_mean,
                             sd = input$norm_sim_sd)
    norm_sim_data(sim_data)
    updateTabsetPanel(session, "main_tabs", selected = "Simulasi Data")
  })

  output$norm_sim_plot <- renderPlot({
    req(norm_sim_data())
    ggplot(data.frame(x = norm_sim_data()), aes(x = x)) +
      geom_histogram(aes(y = ..density..), bins = 30,
                     fill = "lightblue", color = "black", alpha = 0.7) +
      stat_function(fun = dnorm,
                    args = list(mean = input$norm_sim_mean, sd = input$norm_sim_sd),
                    color = "red", size = 1) +
      labs(title = "Hasil Simulasi Distribusi Normal",
           subtitle = paste("n =", input$norm_sim_size,
                            "| Mean =", input$norm_sim_mean,
                            "| SD =", input$norm_sim_sd),
           x = "Nilai", y = "Densitas") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5),
            plot.subtitle = element_text(hjust = 0.5))
  })

  output$norm_sim_summary <- renderPrint({
    req(norm_sim_data())
    cat("=== RINGKASAN DATA SIMULASI NORMAL ===\n\n")
    print(summary(norm_sim_data()))
    cat("\nStandar Deviasi:", sd(norm_sim_data()), "\n")
    cat("Variansi:", var(norm_sim_data()), "\n")
    cat("\nParameter Simulasi:\n")
    cat("Mean teoritis:", input$norm_sim_mean, "\n")
    cat("Mean aktual:", mean(norm_sim_data()), "\n")
    cat("SD teoritis:", input$norm_sim_sd, "\n")
    cat("SD aktual:", sd(norm_sim_data()))
  })

  output$download_norm <- downloadHandler(
    filename = function() {
      paste("simulasi_normal_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(data.frame(x = norm_sim_data()), file, row.names = FALSE)
    }
  )

  # Simulasi distribusi eksponensial
  observeEvent(input$run_exp_sim, {
    sim_data <- rexp_manual(input$exp_sim_size, rate = input$exp_sim_rate)
    exp_sim_data(sim_data)
    updateTabsetPanel(session, "main_tabs", selected = "Simulasi Data")
  })

  output$exp_sim_plot <- renderPlot({
    req(exp_sim_data())
    ggplot(data.frame(x = exp_sim_data()), aes(x = x)) +
      geom_histogram(aes(y = ..density..), bins = 30,
                     fill = "lightgreen", color = "black", alpha = 0.7) +
      stat_function(fun = dexp, args = list(rate = input$exp_sim_rate),
                    color = "red", size = 1) +
      labs(title = "Hasil Simulasi Distribusi Eksponensial",
           subtitle = paste("n =", input$exp_sim_size,
                            "| Rate (λ) =", input$exp_sim_rate,
                            "| Mean =", round(1/input$exp_sim_rate, 2)),
           x = "Nilai", y = "Densitas") +
      theme_minimal(base_size = 14) +
      theme(plot.title = element_text(hjust = 0.5),
            plot.subtitle = element_text(hjust = 0.5))
  })

  output$exp_sim_summary <- renderPrint({
    req(exp_sim_data())
    cat("=== RINGKASAN DATA SIMULASI EKSPONENSIAL ===\n\n")
    print(summary(exp_sim_data()))
    cat("\nStandar Deviasi:", sd(exp_sim_data()), "\n")
    cat("Variansi:", var(exp_sim_data()), "\n")
    cat("\nParameter Simulasi:\n")
    cat("Rate teoritis (λ):", input$exp_sim_rate, "\n")
    cat("Mean teoritis:", round(1/input$exp_sim_rate, 4), "\n")
    cat("Mean aktual:", mean(exp_sim_data()), "\n")
  })

  output$download_exp <- downloadHandler(
    filename = function() {
      paste("simulasi_eksponensial_", Sys.Date(), ".csv", sep = "")
    },
    content = function(file) {
      write.csv(data.frame(x = exp_sim_data()), file, row.names = FALSE)
    }
  )
}

# Run the application
shinyApp(ui = ui, server = server)
