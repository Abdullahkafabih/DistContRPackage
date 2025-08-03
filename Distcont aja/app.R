library(shiny)
library(shinythemes)
library(DistCont)
library(ggplot2)
library(readxl)
library(dplyr)
library(shinyjs)
library(knitr)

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
    "))
  ),

  titlePanel(div(h2("Analisis Distribusi Kontinu", style = "color: #2c3e50;"),
                 windowTitle = "Analisis Distribusi Kontinu"),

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
                     numericInput("mean_manual", "Mean (untuk distribusi normal):",
                                  value = 0, step = 0.1),
                     numericInput("sd_manual", "Standar Deviasi (untuk distribusi normal):",
                                  value = 1, min = 0.1, step = 0.1),
                     numericInput("rate_manual", "Rate (untuk distribusi eksponensial):",
                                  value = 1, min = 0.1, step = 0.1)
                   ),

                   conditionalPanel(
                     condition = "input.input_type == 'file'",
                     fileInput("file_input", "Pilih File Excel/CSV",
                               accept = c(".xlsx", ".xls", ".csv")),
                     selectInput("column_select", "Pilih Kolom Data:", choices = NULL),
                     numericInput("mean_file", "Mean (untuk distribusi normal):",
                                  value = 0, step = 0.1),
                     numericInput("sd_file", "Standar Deviasi (untuk distribusi normal):",
                                  value = 1, min = 0.1, step = 0.1),
                     numericInput("rate_file", "Rate (untuk distribusi eksponensial):",
                                  value = 1, min = 0.1, step = 0.1)
                   ),

                   actionButton("analyze", "Analisis Data",
                                class = "btn-primary btn-block"),
                   br(), br(),
                   div(class = "info-box",
                       h5("Panduan Singkat:"),
                       tags$ul(
                         tags$li("Untuk distribusi normal, gunakan mean dan SD sampel atau tentukan sendiri"),
                         tags$li("Untuk distribusi eksponensial, tentukan parameter rate"),
                         tags$li("Klik 'Analisis Data' setelah mengisi input")
                       )
                   )
                 )
               ),

               mainPanel(
                 tabsetPanel(
                   tabPanel("Ringkasan Data",
                            div(class = "result-box",
                                h3("Ringkasan Statistik Data"),
                                verbatimTextOutput("data_summary")
                            ),
                            plotOutput("data_histogram"),
                            div(class = "info-box",
                                h5("Interpretasi:"),
                                p("Histogram menunjukkan distribusi data Anda. Garis merah menunjukkan estimasi densitas kernel.")
                            )
                   ),

                   tabPanel("Analisis Distribusi",
                            h3("Analisis Fungsi Distribusi"),
                            tabsetPanel(
                              tabPanel("Distribusi Normal",
                                       fluidRow(
                                         column(6,
                                                h4("Fungsi Kepadatan Probabilitas (PDF)"),
                                                plotOutput("norm_pdf_plot")
                                         ),
                                         column(6,
                                                h4("Fungsi Distribusi Kumulatif (CDF)"),
                                                plotOutput("norm_cdf_plot")
                                         )
                                       ),
                                       div(class = "result-box",
                                           h4("Nilai Fungsi pada Titik Tertentu"),
                                           fluidRow(
                                             column(6,
                                                    h5("PDF Normal"),
                                                    verbatimTextOutput("norm_pdf_output")
                                             ),
                                             column(6,
                                                    h5("CDF Normal"),
                                                    verbatimTextOutput("norm_cdf_output")
                                             )
                                           )
                                       )
                              ),

                              tabPanel("Distribusi Eksponensial",
                                       fluidRow(
                                         column(6,
                                                h4("Fungsi Kepadatan Probabilitas (PDF)"),
                                                plotOutput("exp_pdf_plot")
                                         ),
                                         column(6,
                                                h4("Fungsi Distribusi Kumulatif (CDF)"),
                                                plotOutput("exp_cdf_plot")
                                         )
                                       ),
                                       div(class = "result-box",
                                           h4("Nilai Fungsi pada Titik Tertentu"),
                                           fluidRow(
                                             column(6,
                                                    h5("PDF Eksponensial"),
                                                    verbatimTextOutput("exp_pdf_output")
                                             ),
                                             column(6,
                                                    h5("CDF Eksponensial"),
                                                    verbatimTextOutput("exp_cdf_output")
                                             )
                                           )
                                       )
                              )
                            )
                   ),

                   tabPanel("Simulasi Data",
                            h3("Simulasi Distribusi"),
                            tabsetPanel(
                              tabPanel("Distribusi Normal",
                                       numericInput("norm_sim_size", "Jumlah Simulasi:",
                                                    value = 100, min = 10, max = 10000, step = 10),
                                       actionButton("run_norm_sim", "Jalankan Simulasi",
                                                    class = "btn-primary"),
                                       plotOutput("norm_sim_plot"),
                                       div(class = "info-box",
                                           h5("Interpretasi:"),
                                           p("Histogram menunjukkan hasil simulasi data dari distribusi normal. Garis merah menunjukkan distribusi teoritis dengan parameter yang ditentukan.")
                                       )
                              ),

                              tabPanel("Distribusi Eksponensial",
                                       numericInput("exp_sim_size", "Jumlah Simulasi:",
                                                    value = 100, min = 10, max = 10000, step = 10),
                                       actionButton("run_exp_sim", "Jalankan Simulasi",
                                                    class = "btn-primary"),
                                       plotOutput("exp_sim_plot"),
                                       div(class = "info-box",
                                           h5("Interpretasi:"),
                                           p("Histogram menunjukkan hasil simulasi data dari distribusi eksponensial. Garis merah menunjukkan distribusi teoritis dengan parameter yang ditentukan.")
                                       )
                              )
                            )
                   ),

                   tabPanel("Uji Statistik",
                            h3("Uji Statistik dan Verifikasi"),
                            tabsetPanel(
                              tabPanel("Uji Normalitas",
                                       verbatimTextOutput("normality_test_output"),
                                       plotOutput("qq_plot"),
                                       div(class = "result-box",
                                           h4("Kesimpulan Uji Normalitas:"),
                                           textOutput("normality_conclusion")
                                       ),
                                       div(class = "info-box",
                                           h5("Panduan Interpretasi:"),
                                           tags$ul(
                                             tags$li("Nilai p > 0.05: Data terdistribusi normal (gagal tolak H0)"),
                                             tags$li("Nilai p ≤ 0.05: Data tidak terdistribusi normal (tolak H0)"),
                                             tags$li("Q-Q Plot: Titik yang mendekati garis lurus mendukung normalitas")
                                           )
                                       )
                              ),

                              tabPanel("Memoryless Property",
                                       h4("Verifikasi Memoryless Property Distribusi Eksponensial"),
                                       p("Memoryless property menyatakan bahwa P(X > t + s | X > t) = P(X > s)"),
                                       fluidRow(
                                         column(4, numericInput("t_value", "Nilai t:", value = 2, min = 0, step = 0.1)),
                                         column(4, numericInput("s_value", "Nilai s:", value = 3, min = 0, step = 0.1)),
                                         column(4, br(), actionButton("check_memoryless", "Verifikasi",
                                                                      class = "btn-primary"))
                                       ),
                                       verbatimTextOutput("memoryless_output"),
                                       div(class = "result-box",
                                           h4("Kesimpulan:"),
                                           textOutput("memoryless_conclusion")
                                       ),
                                       div(class = "info-box",
                                           h5("Penjelasan:"),
                                           p("Distribusi eksponensial adalah satu-satunya distribusi kontinu yang memiliki sifat memoryless. Jika selisih antara kedua probabilitas sangat kecil (kurang dari 1e-6), maka sifat memoryless terpenuhi.")
                                       )
                              )
                            )
                   )
                 )
               )
             )
  )

  server <- function(input, output, session) {
    # Reactive value untuk menyimpan data
    data <- reactiveVal()
    norm_sim_data <- reactiveVal()
    exp_sim_data <- reactiveVal()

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

    # Handle file upload
    observeEvent(input$file_input, {
      req(input$file_input)

      tryCatch({
        if (grepl("\\.csv$", input$file_input$name)) {
          df <- read.csv(input$file_input$datapath)
        } else {
          df <- read_excel(input$file_input$datapath)
        }

        updateSelectInput(session, "column_select",
                          choices = names(df)[sapply(df, is.numeric)],
                          selected = names(df)[1])
      }, error = function(e) {
        showNotification("Error membaca file. Pastikan format file benar.", type = "error")
      })
    })

    # Proses data saat tombol analisis diklik
    observeEvent(input$analyze, {
      tryCatch({
        if (input$input_type == "manual") {
          # Proses data manual
          data_vec <- as.numeric(unlist(strsplit(input$manual_data, ",")))
          data_vec <- na.omit(data_vec)

          if (length(data_vec) == 0) stop("Data tidak valid")

          data(list(values = data_vec,
                    mean = input$mean_manual,
                    sd = input$sd_manual,
                    rate = input$rate_manual))
        } else {
          # Proses data dari file
          req(input$file_input, input$column_select)

          if (grepl("\\.csv$", input$file_input$name)) {
            df <- read.csv(input$file_input$datapath)
          } else {
            df <- read_excel(input$file_input$datapath)
          }

          data_vec <- df[[input$column_select]]
          data_vec <- na.omit(as.numeric(data_vec))

          if (length(data_vec) == 0) stop("Kolom yang dipilih tidak mengandung data numerik")

          data(list(values = data_vec,
                    mean = input$mean_file,
                    sd = input$sd_file,
                    rate = input$rate_file))
        }

        showNotification("Data berhasil diproses!", type = "message")
      }, error = function(e) {
        showNotification(paste("Error:", e$message), type = "error")
      })
    })

    # Output ringkasan data
    output$data_summary <- renderPrint({
      req(data())
      cat("Ringkasan Statistik:\n")
      print(summary(data()$values))
      cat("\nStandar Deviasi:", sd(data()$values), "\n")
      cat("Variansi:", var(data()$values), "\n")
      cat("Jumlah Observasi:", length(data()$values), "\n")
      cat("\nParameter Distribusi:\n")
      cat("Normal - Mean:", data()$mean, ", SD:", data()$sd, "\n")
      cat("Eksponensial - Rate:", data()$rate, ", Mean:", 1/data()$rate)
    })

    # Histogram data
    output$data_histogram <- renderPlot({
      req(data())
      ggplot(data.frame(x = data()$values), aes(x = x)) +
        geom_histogram(aes(y = ..density..), bins = 30, fill = "skyblue", color = "black", alpha = 0.7) +
        geom_density(color = "red", size = 1) +
        labs(title = "Distribusi Data Input", x = "Nilai", y = "Densitas") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5))
    })

    # Fungsi untuk distribusi normal
    output$norm_pdf_plot <- renderPlot({
      req(data())
      x <- seq(min(data()$values), max(data()$values), length.out = 100)
      y <- dnorm_manual(x, mean = data()$mean, sd = data()$sd)
      ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
        geom_line(color = "blue", size = 1) +
        labs(title = "PDF Distribusi Normal", x = "x", y = "Densitas") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5))
    })

    output$norm_cdf_plot <- renderPlot({
      req(data())
      x <- seq(min(data()$values), max(data()$values), length.out = 100)
      y <- pnorm_manual(x, mean = data()$mean, sd = data()$sd)
      ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
        geom_line(color = "green", size = 1) +
        labs(title = "CDF Distribusi Normal", x = "x", y = "Probabilitas Kumulatif") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5))
    })

    output$norm_pdf_output <- renderPrint({
      req(data())
      x <- mean(data()$values)  # Evaluasi PDF pada mean
      pdf_val <- dnorm_manual(x, mean = data()$mean, sd = data()$sd)
      cat("PDF pada x =", round(x, 2), ":\n")
      cat(round(pdf_val, 4), "\n\n")
      cat("Parameter:\n")
      cat("Mean =", data()$mean, "\n")
      cat("Standar Deviasi =", data()$sd)
    })

    output$norm_cdf_output <- renderPrint({
      req(data())
      x <- mean(data()$values)  # Evaluasi CDF pada mean
      cdf_val <- pnorm_manual(x, mean = data()$mean, sd = data()$sd)
      cat("CDF pada x =", round(x, 2), ":\n")
      cat(round(cdf_val, 4), "\n\n")
      cat("Parameter:\n")
      cat("Mean =", data()$mean, "\n")
      cat("Standar Deviasi =", data()$sd)
    })

    # Simulasi distribusi normal
    observeEvent(input$run_norm_sim, {
      req(data())
      sim_data <- rnorm_manual(input$norm_sim_size, mean = data()$mean, sd = data()$sd)
      norm_sim_data(sim_data)
    })

    output$norm_sim_plot <- renderPlot({
      req(norm_sim_data())
      ggplot(data.frame(x = norm_sim_data()), aes(x = x)) +
        geom_histogram(aes(y = ..density..), bins = 30, fill = "lightblue", color = "black", alpha = 0.7) +
        stat_function(fun = dnorm, args = list(mean = data()$mean, sd = data()$sd),
                      color = "red", size = 1) +
        labs(title = "Simulasi Distribusi Normal",
             subtitle = paste("n =", input$norm_sim_size, "| Mean =", data()$mean, "| SD =", data()$sd),
             x = "Nilai", y = "Densitas") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5),
              plot.subtitle = element_text(hjust = 0.5))
    })

    # Fungsi untuk distribusi eksponensial
    output$exp_pdf_plot <- renderPlot({
      req(data())
      x <- seq(0, max(data()$values), length.out = 100)
      y <- dexp_manual(x, rate = data()$rate)
      ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
        geom_line(color = "blue", size = 1) +
        labs(title = "PDF Distribusi Eksponensial", x = "x", y = "Densitas") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5))
    })

    output$exp_cdf_plot <- renderPlot({
      req(data())
      x <- seq(0, max(data()$values), length.out = 100)
      y <- pexp_manual(x, rate = data()$rate)
      ggplot(data.frame(x = x, y = y), aes(x = x, y = y)) +
        geom_line(color = "green", size = 1) +
        labs(title = "CDF Distribusi Eksponensial", x = "x", y = "Probabilitas Kumulatif") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5))
    })

    output$exp_pdf_output <- renderPrint({
      req(data())
      x <- 1/data()$rate  # Evaluasi PDF pada mean
      pdf_val <- dexp_manual(x, rate = data()$rate)
      cat("PDF pada x =", round(x, 2), ":\n")
      cat(round(pdf_val, 4), "\n\n")
      cat("Parameter:\n")
      cat("Rate =", data()$rate, "\n")
      cat("Mean =", round(1/data()$rate, 2))
    })

    output$exp_cdf_output <- renderPrint({
      req(data())
      x <- 1/data()$rate  # Evaluasi CDF pada mean
      cdf_val <- pexp_manual(x, rate = data()$rate)
      cat("CDF pada x =", round(x, 2), ":\n")
      cat(round(cdf_val, 4), "\n\n")
      cat("Parameter:\n")
      cat("Rate =", data()$rate, "\n")
      cat("Mean =", round(1/data()$rate, 2))
    })

    # Simulasi distribusi eksponensial
    observeEvent(input$run_exp_sim, {
      req(data())
      sim_data <- rexp_manual(input$exp_sim_size, rate = data()$rate)
      exp_sim_data(sim_data)
    })

    output$exp_sim_plot <- renderPlot({
      req(exp_sim_data())
      ggplot(data.frame(x = exp_sim_data()), aes(x = x)) +
        geom_histogram(aes(y = ..density..), bins = 30, fill = "lightgreen", color = "black", alpha = 0.7) +
        stat_function(fun = dexp, args = list(rate = data()$rate),
                      color = "red", size = 1) +
        labs(title = "Simulasi Distribusi Eksponensial",
             subtitle = paste("n =", input$exp_sim_size, "| Rate =", data()$rate, "| Mean =", round(1/data()$rate, 2)),
             x = "Nilai", y = "Densitas") +
        theme_minimal(base_size = 14) +
        theme(plot.title = element_text(hjust = 0.5),
              plot.subtitle = element_text(hjust = 0.5))
    })

    # Memoryless property verification
    observeEvent(input$check_memoryless, {
      req(data())
      t <- input$t_value
      s <- input$s_value

      # Hitung P(X > t + s | X > t) = P(X > s)
      # Karena pexp_manual tidak punya lower.tail, kita hitung manual:
      # P(X > x) = 1 - P(X ≤ x)
      lhs <- (1 - pexp_manual(t + s, rate = data()$rate)) /
        (1 - pexp_manual(t, rate = data()$rate))
      rhs <- 1 - pexp_manual(s, rate = data()$rate)

      output$memoryless_output <- renderPrint({
        cat("Verifikasi Memoryless Property:\n\n")
        cat("P(X > t + s | X > t) = P(X > s)\n\n")
        cat("Parameter:\n")
        cat("t =", t, "\n")
        cat("s =", s, "\n")
        cat("Rate =", data()$rate, "\n\n")
        cat("Hasil Perhitungan:\n")
        cat("P(X >", t + s, "| X >", t, ") =", round(lhs, 6), "\n")
        cat("P(X >", s, ") =", round(rhs, 6), "\n\n")
        cat("Selisih:", abs(round(lhs - rhs, 6)), "\n")
      })

      output$memoryless_conclusion <- renderText({
        if (abs(lhs - rhs) < 1e-6) {
          "Memoryless property TERPENUHI untuk distribusi eksponensial ini."
        } else {
          "Memoryless property TIDAK TERPENUHI untuk distribusi eksponensial ini."
        }
      })
    })

    # Uji normalitas
    output$normality_test_output <- renderPrint({
      req(data())
      if (length(data()$values) < 3) {
        cat("Data terlalu sedikit untuk uji normalitas (minimal 3 observasi)")
      } else {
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
      req(data())
      if (length(data()$values) >= 3) {
        test_result <- normality_test(data()$values)
        p_value <- test_result$p.value

        if (p_value > 0.05) {
          paste("Berdasarkan uji normalitas (p-value =", round(p_value, 4),
                "), data terdistribusi normal (gagal tolak H0).")
        } else {
          paste("Berdasarkan uji normalitas (p-value =", round(p_value, 4),
                "), data TIDAK terdistribusi normal (tolak H0).")
        }
      } else {
        "Tidak dapat melakukan uji normalitas - data terlalu sedikit (minimal 3 observasi)."
      }
    })
  }

  shinyApp(ui = ui, server = server)
