library(shiny)
library(ggplot2)
library(dplyr)
library(scales)
library(jsonlite)

# ---- Data loading ----------------------------------------------------------
ames <- read.csv("EDA_AmesHousing.csv", stringsAsFactors = FALSE)

ames <- ames[complete.cases(ames[c("SalePrice", "Gr.Liv.Area", "Total.Bsmt.SF",
                                    "Garage.Area", "Year.Built", "Overall.Qual",
                                    "Lot.Area")]), ]

# ---- Named variable list ----------------------------------------------------
num_vars <- c(
  "Above Grade Living Area (sq ft)" = "Gr.Liv.Area",
  "Total Basement Area (sq ft)"     = "Total.Bsmt.SF",
  "Garage Area (sq ft)"             = "Garage.Area",
  "Year Built"                      = "Year.Built",
  "Overall Quality (1-10, ordinal)" = "Overall.Qual",
  "Lot Area (sq ft)"                = "Lot.Area"
)

# ---- Sample answers (PDF only — never rendered in UI) ----------------------
sample_answers <- list(
  tab1 = list(
    "Simple linear regression lets us predict a specific numeric outcome (sale price) for a specific house from one of its characteristics, rather than just reporting a single overall summary like the mean. It gives a data-driven line that adapts the prediction to each house's own value of x.",
    "With Above Grade Living Area selected, the training scatterplot shows a cloud of points trending upward in a roughly straight path — larger living areas tend to sell for more. The trend is reasonable (a straight line captures the general pattern) and necessary (we need a simple, interpretable relationship to answer 'how does size affect price?').",
    "The scatterplot for Overall Quality still shows a generally upward trend, but because quality is an ordinal 1-10 rating rather than a continuous measurement, the 'jump' in price from one quality level to the next is not guaranteed to be constant. We should be cautious about treating it as a smooth continuous predictor and remember it represents ranked categories, not a measured quantity.",
    "Overall Quality typically has the strongest correlation with Sale Price (r ≈ 0.79) followed by Above Grade Living Area (r ≈ 0.69), while Lot Area has the weakest (r ≈ 0.27). The variable with the highest |r| looks like the best single-variable candidate. However, a strong correlation alone is not sufficient — you must still confirm the relationship looks linear on the scatterplot and consider whether the variable is an appropriate, meaningful predictor in context."
  ),
  tab2 = list(
    "For Above Grade Living Area at a 70% training split (seed 42), the estimated line is approximately y-hat = 21,205 + 105.9x, so beta0-hat ≈ 21,205 and beta1-hat ≈ 105.9.",
    "The slope of about 105.9 means that for every additional square foot of above-grade living area, predicted sale price increases by about $105.90, holding everything else fixed.",
    "A living area of 0 square feet is far outside the range of the training data (roughly 400-5,600 sq ft), so the intercept of about $21,205 has no real-world meaning here — no house has zero living area. It only anchors the line mathematically.",
    "We fit beta0-hat and beta1-hat using only the training set so that the fitted line reflects data the model has 'seen,' leaving the test set untouched to honestly evaluate predictions later. Changing the random seed changes which specific houses land in the training set, which causes the slope and intercept to shift slightly from sample to sample, though they should stay in a similar range if the relationship is genuinely linear."
  ),
  tab3 = list(
    "For Above Grade Living Area at a 70% split, R² is about 0.48. This means approximately 48% of the variation in training sale prices is explained by living area alone; the remaining 52% is due to other factors (or randomness) not captured by this single-variable model.",
    "Overall Quality tends to produce the highest R² (≈ 0.62) among these variables, while Lot Area produces the lowest (≈ 0.07). Variables with a stronger, more linear relationship to sale price explain more of the variation and yield a higher R².",
    "A high training R² only tells us the model fits the data it was trained on; it does not guarantee the model will predict well on new, unseen houses. A model can be overfit to its training sample and still perform poorly on a test set, which is why test performance must also be checked (covered in the next lesson).",
    "If R² = 0, then SSE = SST, meaning the regression line's squared errors are exactly as large as simply predicting the mean sale price for every house. In that case, knowing x provides no improvement over just guessing the average sale price every time."
  )
)

# ---- RQ text strings -------------------------------------------------------
rq_text <- list(
  tab1 = c(
    "RQ 1. In your own words, what is the purpose of simple linear regression as a predictive modeling tool? What can it tell us that a single summary statistic (like the overall mean sale price) cannot?",
    "RQ 2. With Above Grade Living Area selected, look at the training scatterplot. Does the cloud of points trend in a roughly straight path? Is the linearity assumption reasonable here? Explain using the 'reasonable and necessary' standard.",
    "RQ 3. Switch the variable to Overall Quality. This variable is stored as integers 1-10, but it is actually ordinal, not a continuous measurement. Does the scatterplot still look reasonably linear? What should you keep in mind when using an ordinal variable as a regression predictor?",
    "RQ 4. Cycle through all six independent variables and note the correlation r shown for each (on the training data). Based on r alone, which variable looks like the best candidate for a simple linear regression model of sale price? Is a strong correlation alone sufficient to justify using a linear model? Why or why not?"
  ),
  tab2 = c(
    "RQ 1. With Above Grade Living Area selected and a 70% training split (seed 42), what are the values of beta0-hat and beta1-hat shown in the stat boxes? Write the estimated regression equation in the form y-hat = beta0-hat + beta1-hat * x.",
    "RQ 2. Interpret the slope beta1-hat from RQ1 in context: for every additional square foot of living area, how does the predicted sale price change?",
    "RQ 3. Interpret the intercept beta0-hat. Does x = 0 (a house with zero square feet of living area) fall within the range of the training data? Does the intercept have a meaningful real-world interpretation here? Why or why not?",
    "RQ 4. Why do we estimate beta0-hat and beta1-hat using only the training set rather than the full dataset? Change the random seed a few times — do the slope and intercept change? Why?"
  ),
  tab3 = c(
    "RQ 1. For Above Grade Living Area at a 70% training split, what is R²? In plain language, what does this value tell you about how well the model explains variation in training sale prices?",
    "RQ 2. Switch between at least three different independent variables and record the R² for each. Which variable produces the highest R²? Which produces the lowest? What does this tell you about the strength of each variable's linear relationship with sale price?",
    "RQ 3. According to the reading, is a high R² on training data alone enough to conclude a model is good? What else should be checked before trusting it?",
    "RQ 4. Suppose a variable produced R² = 0. Using the relationship R² = 1 - SSE/SST, what would that tell you about the regression line's predictions compared to simply guessing the mean sale price every time?"
  )
)

# ---- Helper: RQ box + textarea ---------------------------------------------
rq_block <- function(rq_id, rq_text_str) {
  tagList(
    div(class = "rq-box", rq_text_str),
    div(
      style = "margin: 0 0 16px 0;",
      textAreaInput(rq_id, label = NULL, value = "", rows = 3,
                    placeholder = "Type your response here...", width = "100%")
    )
  )
}

# ---- Helper: fit a simple linear regression and return stats ---------------
fit_slr <- function(df, x_col) {
  x <- df[[x_col]]
  y <- df$SalePrice
  fit <- lm(y ~ x)
  b0  <- unname(coef(fit)[1])
  b1  <- unname(coef(fit)[2])
  yhat <- b0 + b1 * x
  sse <- sum((y - yhat)^2)
  sst <- sum((y - mean(y))^2)
  r2  <- 1 - sse / sst
  list(b0 = b0, b1 = b1, sse = sse, sst = sst, r2 = r2)
}

# ============================================================================
ui <- fluidPage(

  tags$head(
    # JS: receive base64 PDF bytes and trigger browser download
    tags$script(HTML("
      Shiny.addCustomMessageHandler('trigger_download', function(msg) {
        var binaryString = atob(msg.b64);
        var bytes = new Uint8Array(binaryString.length);
        for (var i = 0; i < binaryString.length; i++) {
          bytes[i] = binaryString.charCodeAt(i);
        }
        var blob = new Blob([bytes], { type: msg.mime });
        var url  = URL.createObjectURL(blob);
        var a    = document.createElement('a');
        a.href = url; a.download = msg.filename;
        document.body.appendChild(a); a.click();
        document.body.removeChild(a);
        setTimeout(function() { URL.revokeObjectURL(url); }, 2000);
      });
    ")),
    tags$style(HTML("
      body { font-family: 'Helvetica Neue', Helvetica, Arial, sans-serif; font-size: 14px; }
      h2 { font-size: 20px; font-weight: 600; margin-top: 0; }
      h4 { font-size: 15px; font-weight: 600; color: #333; margin-top: 18px; margin-bottom: 4px; }
      .well { background: #f7f7f7; border: 1px solid #e0e0e0; border-radius: 6px; padding: 14px; }
      .rq-box { background: #eef4fb; border-left: 4px solid #2c6fad; padding: 10px 14px;
                 border-radius: 0 6px 6px 0; margin-bottom: 6px; font-size: 13px; }
      .stat-box { background: #fff; border: 1px solid #ddd; border-radius: 6px;
                  padding: 10px 14px; margin-bottom: 8px; }
      .stat-label { font-size: 12px; color: #777; margin-bottom: 2px; }
      .stat-value { font-size: 22px; font-weight: 600; color: #2c6fad; }
      .nav-tabs > li > a { font-size: 13px; }
      textarea.form-control { border-radius: 4px; border: 1px solid #c8d8e8;
                               background: #f9fbfd; font-size: 13px; }
      .context-box { background: #f0f7ee; border-left: 4px solid #2ca05a; padding: 8px 14px;
                     border-radius: 0 6px 6px 0; margin-bottom: 12px; font-size: 13px; color: #333; }
    "))
  ),

  titlePanel("Linear Regression I — Ames Housing"),

  tabsetPanel(

    # ---- TAB 1: Is Linear Regression Appropriate? --------------------------
    tabPanel("1. Is Linear Regression Appropriate?",
      sidebarLayout(
        sidebarPanel(
          h4("Choose a Variable"),
          selectInput("t1_var", "Independent Variable (x):",
                      choices = num_vars, selected = "Gr.Liv.Area"),
          hr(),
          h4("Training Set"),
          sliderInput("t1_split_pct", "Training Set (% of data):",
                      min = 50, max = 90, value = 70, step = 5),
          sliderInput("t1_seed", "Random Seed:",
                      min = 1, max = 200, value = 42, step = 1),
          hr(),
          div(class = "stat-box",
            div(class = "stat-label", "Training Observations"),
            div(class = "stat-value", textOutput("t1_n", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "Correlation with Sale Price (r, training)"),
            div(class = "stat-value", textOutput("t1_r", inline = TRUE))
          )
        ),
        mainPanel(
          h2("Checking the Linearity Assumption (Training Data)"),
          p("Before building a regression model, we must justify the decision to use a straight",
            " line. Examine the scatterplot below using only the training data."),
          plotOutput("t1_scatter", height = "380px"),
          br(),
          rq_block("rq_1_1", rq_text$tab1[1]),
          rq_block("rq_1_2", rq_text$tab1[2]),
          rq_block("rq_1_3", rq_text$tab1[3]),
          rq_block("rq_1_4", rq_text$tab1[4])
        )
      )
    ),

    # ---- TAB 2: Fitting the Regression Line --------------------------------
    tabPanel("2. Fitting the Regression Line",
      sidebarLayout(
        sidebarPanel(
          h4("Choose a Variable"),
          selectInput("t2_var", "Independent Variable (x):",
                      choices = num_vars, selected = "Gr.Liv.Area"),
          hr(),
          h4("Training Set"),
          sliderInput("t2_split_pct", "Training Set (% of data):",
                      min = 50, max = 90, value = 70, step = 5),
          sliderInput("t2_seed", "Random Seed:",
                      min = 1, max = 200, value = 42, step = 1),
          hr(),
          div(class = "stat-box",
            div(class = "stat-label", "Training Observations"),
            div(class = "stat-value", textOutput("t2_n", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "Estimated Slope (beta1-hat)"),
            div(class = "stat-value", textOutput("t2_b1", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "Estimated Intercept (beta0-hat)"),
            div(class = "stat-value", textOutput("t2_b0", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "SSE — Training"),
            div(class = "stat-value", textOutput("t2_sse_train", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "SSE — Test"),
            div(class = "stat-value", textOutput("t2_sse_test", inline = TRUE))
          )
        ),
        mainPanel(
          h2("The Least-Squares Regression Line"),
          p("The line below is fit using ", strong("only the training data"),
            ", by minimizing the sum of squared errors (SSE). Test points are shown for",
            " context but play no role in fitting the line."),
          plotOutput("t2_plot", height = "400px"),
          br(),
          rq_block("rq_2_1", rq_text$tab2[1]),
          rq_block("rq_2_2", rq_text$tab2[2]),
          rq_block("rq_2_3", rq_text$tab2[3]),
          rq_block("rq_2_4", rq_text$tab2[4])
        )
      )
    ),

    # ---- TAB 3: Interpreting R² ---------------------------------------------
    tabPanel("3. Interpreting R²",
      sidebarLayout(
        sidebarPanel(
          h4("Choose a Variable"),
          selectInput("t3_var", "Independent Variable (x):",
                      choices = num_vars, selected = "Gr.Liv.Area"),
          hr(),
          h4("Training Set"),
          sliderInput("t3_split_pct", "Training Set (% of data):",
                      min = 50, max = 90, value = 70, step = 5),
          sliderInput("t3_seed", "Random Seed:",
                      min = 1, max = 200, value = 42, step = 1),
          hr(),
          div(class = "stat-box",
            div(class = "stat-label", "R² — Training"),
            div(class = "stat-value", textOutput("t3_r2_train", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "R² — Test"),
            div(class = "stat-value", textOutput("t3_r2_test", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "SSE (Training)"),
            div(class = "stat-value", textOutput("t3_sse", inline = TRUE))
          ),
          div(class = "stat-box",
            div(class = "stat-label", "SST (Training)"),
            div(class = "stat-value", textOutput("t3_sst", inline = TRUE))
          ),
          div(style = "font-size:11px; color:#777; margin-top:-4px;",
              "0 = model explains none of the variation | 1 = model explains all of it")
        ),
        mainPanel(
          h2("How Much Variation Does the Model Explain?"),
          plotOutput("t3_scatter", height = "330px"),
          plotOutput("t3_bar", height = "150px"),
          br(),
          rq_block("rq_3_1", rq_text$tab3[1]),
          rq_block("rq_3_2", rq_text$tab3[2]),
          rq_block("rq_3_3", rq_text$tab3[3]),
          rq_block("rq_3_4", rq_text$tab3[4])
        )
      )
    ),

    # ---- TAB 4: Export -------------------------------------------------------
    tabPanel("4. Export Responses",
      fluidPage(
        br(),
        h2("Export Your Responses to PDF"),
        p("Complete the research questions in Tabs 1-3, then click the button below."),
        wellPanel(
          fluidRow(
            column(5,
              h4("Your Information (optional)"),
              textInput("student_name", "Name:",    placeholder = "Last, First"),
              textInput("section",      "Section:", placeholder = "e.g., A1")
            ),
            column(4,
              h4("Progress"),
              uiOutput("completion_summary")
            ),
            column(3,
              h4("Download"),
              br(),
              actionButton("export_btn", "Generate & Download PDF",
                           class = "btn-primary",
                           style = "width:100%; font-size:14px; white-space:normal;"),
              br(), br(),
              uiOutput("export_status")
            )
          )
        ),
        div(style = "color:#555; font-size:13px; background:#fff8e1;
                     border-left:4px solid #f0ad4e; padding:10px 14px;
                     border-radius:0 6px 6px 0; margin-top:8px;",
          strong("Note:"), " Sample answers are not visible anywhere in this app.",
          " They appear only in the downloaded PDF, printed after your typed responses.")
      )
    )
  )
)

# ============================================================================
server <- function(input, output, session) {

  # ---- Partitions (one reactive per tab, mirrors LSN7 convention) ---------
  t1_part <- reactive({
    set.seed(input$t1_seed)
    n   <- nrow(ames)
    idx <- sample(n, size = floor(input$t1_split_pct / 100 * n))
    list(train = ames[idx, ], test = ames[-idx, ])
  })
  t2_part <- reactive({
    set.seed(input$t2_seed)
    n   <- nrow(ames)
    idx <- sample(n, size = floor(input$t2_split_pct / 100 * n))
    list(train = ames[idx, ], test = ames[-idx, ])
  })
  t3_part <- reactive({
    set.seed(input$t3_seed)
    n   <- nrow(ames)
    idx <- sample(n, size = floor(input$t3_split_pct / 100 * n))
    list(train = ames[idx, ], test = ames[-idx, ])
  })

  # ================================================================
  # TAB 1 — Linearity assumption check
  # ================================================================
  output$t1_n <- renderText(comma(nrow(t1_part()$train)))
  output$t1_r <- renderText({
    tr <- t1_part()$train
    round(cor(tr[[input$t1_var]], tr$SalePrice), 3)
  })

  plt_t1 <- reactive({
    var   <- input$t1_var
    label <- names(num_vars)[num_vars == var]
    tr    <- t1_part()$train
    r_val <- round(cor(tr[[var]], tr$SalePrice), 3)
    ggplot(tr, aes(x = .data[[var]], y = SalePrice)) +
      geom_point(color = "#2c6fad", alpha = 0.3, size = 1.4) +
      annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.8,
               label = paste0("r = ", r_val),
               color = "#e05c2a", fontface = "bold", size = 4.5) +
      scale_x_continuous(labels = comma) +
      scale_y_continuous(labels = dollar) +
      labs(x = label, y = "Sale Price ($)",
           title = paste("Sale Price vs.", label, "(Training Data)")) +
      theme_minimal(base_size = 13)
  })
  output$t1_scatter <- renderPlot({ plt_t1() })

  # ================================================================
  # TAB 2 — Fitting the regression line
  # ================================================================
  t2_fit <- reactive({ fit_slr(t2_part()$train, input$t2_var) })

  output$t2_n          <- renderText(comma(nrow(t2_part()$train)))
  output$t2_b1         <- renderText(round(t2_fit()$b1, 3))
  output$t2_b0         <- renderText(comma(round(t2_fit()$b0, 1)))
  output$t2_sse_train  <- renderText(scientific(t2_fit()$sse, digits = 4))
  output$t2_sse_test   <- renderText({
    var  <- input$t2_var
    te   <- t2_part()$test
    fit  <- t2_fit()
    yhat <- fit$b0 + fit$b1 * te[[var]]
    scientific(sum((te$SalePrice - yhat)^2), digits = 4)
  })

  plt_t2 <- reactive({
    var   <- input$t2_var
    label <- names(num_vars)[num_vars == var]
    p     <- t2_part()
    fit   <- t2_fit()
    tr <- p$train; tr$Set <- "Training"
    te <- p$test;  te$Set <- "Test"
    combined <- rbind(tr, te)
    eqn <- paste0("y-hat = ", comma(round(fit$b0, 1)), " + ", round(fit$b1, 3), "x")
    ggplot(combined, aes(x = .data[[var]], y = SalePrice, color = Set)) +
      geom_point(alpha = 0.3, size = 1.3) +
      geom_abline(intercept = fit$b0, slope = fit$b1,
                  color = "#2ca05a", linewidth = 1.3) +
      annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.8,
               label = eqn, color = "#2ca05a", fontface = "bold", size = 4.2) +
      scale_color_manual(values = c("Training" = "#2c6fad", "Test" = "#e05c2a")) +
      scale_x_continuous(labels = comma) +
      scale_y_continuous(labels = dollar) +
      labs(x = label, y = "Sale Price ($)",
           title = paste("Least-Squares Line —", label, "(fit on training data only)"),
           color = "Set") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "top")
  })
  output$t2_plot <- renderPlot({ plt_t2() })

  # ================================================================
  # TAB 3 — Interpreting R²
  # ================================================================
  t3_fit_train <- reactive({ fit_slr(t3_part()$train, input$t3_var) })

  t3_r2_test <- reactive({
    var  <- input$t3_var
    te   <- t3_part()$test
    fit  <- t3_fit_train()
    yhat <- fit$b0 + fit$b1 * te[[var]]
    sse  <- sum((te$SalePrice - yhat)^2)
    sst  <- sum((te$SalePrice - mean(te$SalePrice))^2)
    1 - sse / sst
  })

  output$t3_r2_train <- renderText(round(t3_fit_train()$r2, 3))
  output$t3_r2_test  <- renderText(round(t3_r2_test(), 3))
  output$t3_sse      <- renderText(scientific(t3_fit_train()$sse, digits = 4))
  output$t3_sst      <- renderText(scientific(t3_fit_train()$sst, digits = 4))

  plt_t3_scatter <- reactive({
    var   <- input$t3_var
    label <- names(num_vars)[num_vars == var]
    tr    <- t3_part()$train
    fit   <- t3_fit_train()
    ggplot(tr, aes(x = .data[[var]], y = SalePrice)) +
      geom_point(color = "#2c6fad", alpha = 0.3, size = 1.3) +
      geom_abline(intercept = fit$b0, slope = fit$b1,
                  color = "#2ca05a", linewidth = 1.3) +
      annotate("text", x = -Inf, y = Inf, hjust = -0.1, vjust = 1.8,
               label = paste0("R² = ", round(fit$r2, 3)),
               color = "#e05c2a", fontface = "bold", size = 4.5) +
      scale_x_continuous(labels = comma) +
      scale_y_continuous(labels = dollar) +
      labs(x = label, y = "Sale Price ($)",
           title = paste("Training Fit —", label)) +
      theme_minimal(base_size = 13)
  })

  plt_t3_bar <- reactive({
    fit <- t3_fit_train()
    df  <- data.frame(
      Component = factor(c("Explained (SSR)", "Unexplained (SSE)"),
                          levels = c("Explained (SSR)", "Unexplained (SSE)")),
      Value     = c(fit$sst - fit$sse, fit$sse)
    )
    ggplot(df, aes(x = "Total Variation (SST)", y = Value, fill = Component)) +
      geom_col(width = 0.5) +
      coord_flip() +
      scale_fill_manual(values = c("Explained (SSR)" = "#2ca05a",
                                    "Unexplained (SSE)" = "#cccccc")) +
      scale_y_continuous(labels = comma) +
      labs(x = NULL, y = "Sum of Squares", fill = NULL,
           title = "R² = Explained Variation / Total Variation") +
      theme_minimal(base_size = 12) +
      theme(legend.position = "top")
  })

  output$t3_scatter <- renderPlot({ plt_t3_scatter() })
  output$t3_bar     <- renderPlot({ plt_t3_bar() })

  # ================================================================
  # TAB 4 — Completion counter & PDF export
  # ================================================================
  output$completion_summary <- renderUI({
    all_ids <- paste0("rq_", rep(1:3, each = 4), "_", rep(1:4, times = 3))
    filled  <- sum(sapply(all_ids, function(id) {
      v <- input[[id]]; !is.null(v) && nchar(trimws(v)) > 0
    }))
    div(class = "stat-box",
      div(class = "stat-label", "Questions Answered"),
      div(class = "stat-value", paste0(filled, " / 12"))
    )
  })

  export_msg <- reactiveVal("")
  output$export_status <- renderUI({
    msg <- export_msg()
    if (nchar(msg) == 0) return(NULL)
    div(style = "color:#2c6fad; font-size:13px; margin-top:4px;", msg)
  })

  observeEvent(input$export_btn, {
    export_msg("Building PDF...")

    write_block <- function(txt, x, y, width = 84, cex = 0.82,
                             col = "black", font = 1, lh = 0.043) {
      for (ln in strwrap(txt, width = width)) {
        text(x, y, ln, adj = 0, cex = cex, col = col, font = font); y <- y - lh
      }
      y - 0.008
    }
    new_page <- function() {
      plot.new()
      par(mar = c(0.3, 0.3, 0.3, 0.3))
      plot.window(xlim = c(0, 1), ylim = c(0, 1))
    }
    section_header <- function(title) {
      new_page()
      text(0.5, 0.975, "MA153X — Lesson 8: Linear Regression I",
           adj = 0.5, cex = 0.72, col = "gray50")
      text(0.5, 0.940, title, adj = 0.5, cex = 1.22, font = 2)
      0.895
    }
    qa_pages <- function(tab_title, qs, rs, ans) {
      y <- section_header(tab_title)
      for (i in seq_along(qs)) {
        if (y < 0.20) { y <- section_header(paste0(tab_title, " (cont.)")) }
        y <- write_block(qs[i], 0.02, y, cex = 0.84, col = "#1a3a6e", font = 2, lh = 0.043)
        resp <- if (nchar(trimws(rs[i])) == 0) "(No response entered.)" else rs[i]
        y <- write_block(paste0("Your response: ", resp),     0.04, y, cex = 0.79, col = "#222222", lh = 0.039)
        y <- write_block(paste0("Sample answer: ", ans[[i]]), 0.04, y, cex = 0.79, col = "#1a5c2a", lh = 0.039)
        y <- y - 0.022
      }
    }

    rs1 <- c(input$rq_1_1, input$rq_1_2, input$rq_1_3, input$rq_1_4)
    rs2 <- c(input$rq_2_1, input$rq_2_2, input$rq_2_3, input$rq_2_4)
    rs3 <- c(input$rq_3_1, input$rq_3_2, input$rq_3_3, input$rq_3_4)

    tmp <- tempfile(fileext = ".pdf")
    tryCatch({
      pdf(tmp, width = 8.5, height = 11, title = "Lesson 8 Responses")

      # Cover
      new_page()
      text(0.5, 0.72, "MA153X Data-Driven Modeling",      adj = 0.5, cex = 1.9, font = 2)
      text(0.5, 0.63, "Lesson 8: Linear Regression I",     adj = 0.5, cex = 1.4)
      text(0.5, 0.55, "Research Questions & Responses",     adj = 0.5, cex = 1.15)
      nm <- trimws(input$student_name); sc <- trimws(input$section)
      if (nchar(nm) > 0) text(0.5, 0.44, paste("Student:", nm), adj = 0.5, cex = 1.0)
      if (nchar(sc) > 0) text(0.5, 0.37, paste("Section:", sc), adj = 0.5, cex = 1.0)
      text(0.5, 0.28, paste("Date:", format(Sys.Date(), "%d %B %Y")), adj = 0.5, cex = 1.0)

      qa_pages("Tab 1: Is Linear Regression Appropriate?", rq_text$tab1, rs1, sample_answers$tab1)
      print(plt_t1())

      qa_pages("Tab 2: Fitting the Regression Line", rq_text$tab2, rs2, sample_answers$tab2)
      print(plt_t2())

      qa_pages("Tab 3: Interpreting R²", rq_text$tab3, rs3, sample_answers$tab3)
      print(plt_t3_scatter()); print(plt_t3_bar())

      dev.off()

      pdf_bytes <- readBin(tmp, what = "raw", n = file.info(tmp)$size)
      b64       <- gsub("\n", "", jsonlite::base64_enc(pdf_bytes))
      nm_clean  <- trimws(input$student_name)
      filename  <- if (nchar(nm_clean) > 0)
        paste0("LSN8_", gsub("[^A-Za-z0-9]", "_", nm_clean), ".pdf")
      else "LSN8_Responses.pdf"

      session$sendCustomMessage("trigger_download",
        list(b64 = b64, filename = filename, mime = "application/pdf"))
      export_msg("Done! Check your downloads folder.")

    }, error = function(e) {
      try(dev.off(), silent = TRUE)
      export_msg(paste("Error:", conditionMessage(e)))
    })
  })
}

shinyApp(ui, server)
