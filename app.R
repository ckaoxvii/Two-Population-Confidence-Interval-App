library(shiny)
library(bslib)
library(reactable)
library(tidyverse)

num_input <- function(i, type) {
  if (type == "prop") {
    numericInput(
      paste0("sample_prop_", i), paste("Sample Proportion", i, ":"),
      value = 0.5, min = 0, max = 1, step = 0.01
    )
  } else {
    numericInput(
      paste0("successes_", i), paste("Number of Successes", i, ":"),
      value = 50, min = 0, step = 1
    )
  }
}

fmt_num <- function(x) ifelse(x < 0,
  paste0("\u2212", sprintf("%.4f", abs(x))),
  sprintf("%.4f", x)
)

mathjax_render <- function(tbl) {
  htmlwidgets::onRender(
    tbl,
    "function(el,x){
      if(window.MathJax){
        if(MathJax.typesetPromise){
          MathJax.typesetPromise([el]);
        } else if(MathJax.Hub && MathJax.Hub.Queue){
          MathJax.Hub.Queue(['Typeset', MathJax.Hub, el]);
        }
      }
    }"
  )
}

ui <- page_sidebar(
  title = "Confidence Interval Calculator for Two Population Proportions",
  theme = bs_theme(
    primary = "#A90533",
    "navbar-bg" = "#A90533",
    "card-header-bg" = "#A90533",
    "card-header-color" = "white"
  ),
  tags$head(
    tags$style(HTML("
      .card-header {
        background-color: #A90533 !important;
        color: white !important;
        font-weight: bold;
      }
    "))
  ),
  sidebar = sidebar(
    radioButtons(
      "input_type", "Input Type",
      choices = c("Sample Proportion" = "prop", "Number of Successes" = "count"),
      selected = "prop"
    ),
    uiOutput("sample_input_1"),
    numericInput("sample_size_1", "Sample Size 1:", value = 100, min = 1, step = 1),
    uiOutput("sample_input_2"),
    numericInput("sample_size_2", "Sample Size 2:", value = 100, min = 1, step = 1),
    numericInput("conf_level", "Confidence Level (%)", value = 95, min = 1, max = 99.9, step = 0.1)
  ),
  withMathJax(
    layout_columns(
      col_widths = c(6, 6, 12),
      card(
        full_screen = TRUE, 
        card_header("Sample Statistics"), 
        reactableOutput("table_1")
      ),
      card(
        full_screen = TRUE, 
        card_header("Confidence Interval for \\(p_1 - p_2\\)"), 
        reactableOutput("table_2")
      ),
      card(
        full_screen = TRUE, 
        card_header(uiOutput("ci_header")), 
        plotOutput("ci_curve_plot", height = "400px")
      )
    )
  )
)

server <- function(input, output, session) {

  output$sample_input_1 <- renderUI(num_input(1, input$input_type))
  output$sample_input_2 <- renderUI(num_input(2, input$input_type))

  get_p_hat <- function(i) {
    reactive({
      if (input$input_type == "prop") {
        p <- input[[paste0("sample_prop_", i)]]
        req(p)
        validate(need(p >= 0 && p <= 1, paste("Sample proportion", i, "must be between 0 and 1.")))
        p
      } else {
        x <- input[[paste0("successes_", i)]]
        n <- input[[paste0("sample_size_", i)]]
        req(x, n)
        validate(
          need(x >= 0, paste("Number of successes", i, "must be nonnegative.")),
          need(x <= n, paste("Number of successes", i, "cannot exceed sample size", i, "."))
        )
        x / n
      }
    })
  }

  p_hat_1 <- get_p_hat(1)
  p_hat_2 <- get_p_hat(2)

  stats <- reactive({
    p1 <- p_hat_1()
    p2 <- p_hat_2()
    n1 <- input$sample_size_1
    n2 <- input$sample_size_2
    z  <- qnorm(1 - (1 - input$conf_level / 100) / 2)
    d  <- p1 - p2
    se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
    me <- z * se
    list(
      p1 = p1, p2 = p2, diff = d, se = se, me = me,
      lb = d - me, ub = d + me
    )
  })

  output$ci_header <- renderUI({
    level <- format(
      input$conf_level,
      trim = TRUE,
      scientific = FALSE
    )

    HTML(paste0(level, "% Confidence Interval Plot"))
  })

  output$table_1 <- renderReactable({
    s <- stats()
    mathjax_render(
      reactable(
        tibble(
          Statistic = "Value",
          "\\(\\hat{p}_1\\)" = sprintf("%.4f", s$p1),
          "\\(\\hat{p}_2\\)" = sprintf("%.4f", s$p2),
          "\\(\\hat{p}_1 - \\hat{p}_2\\)" = sprintf("%.4f", s$diff),
          "Standard Error" = sprintf("%.4f", s$se),
          "Margin of Error" = sprintf("%.4f", s$me)
        ),
        pagination = FALSE,
        defaultColDef = colDef(align = "right")
      )
    )
  })

  output$table_2 <- renderReactable({
    s <- stats()
    reactable(
      tibble(
        conf_level = paste0(input$conf_level, "%"),
        lower_bound = fmt_num(s$lb),
        upper_bound = fmt_num(s$ub)
      ),
      pagination = FALSE,
      defaultColDef = colDef(align = "right"),
      columns = list(
        conf_level = colDef(name = "Confidence Level"),
        lower_bound = colDef(name = "Lower Bound"),
        upper_bound = colDef(name = "Upper Bound")
      )
    )
  })

  output$ci_curve_plot <- renderPlot({
    s <- stats()
    mu <- s$diff
    se <- s$se
    lb <- s$lb
    ub <- s$ub

    if (se <= 0) {
      plot.new()
      text(0.5, 0.5, "Standard error is 0.\nAdjust the input values to display the plot.")
      return()
    }

    curve_df <- tibble(
      x = seq(mu - 4 * se, mu + 4 * se, length.out = 1000),
      y = dnorm(x, mu, se)
    )
    shade_df <- filter(curve_df, x >= lb, x <= ub)
    y_peak <- max(curve_df$y)

    ggplot(curve_df, aes(x, y)) +
      geom_area(data = shade_df, fill = "#F04E2A", alpha = 0.25) +
      geom_line(linewidth = 1.2, color = "#A90533") +
      geom_segment(aes(x = lb, xend = lb, y = 0, yend = y_peak * 0.95),
        linetype = "dashed", color = "#F04E2A", linewidth = 0.9
      ) +
      geom_segment(aes(x = ub, xend = ub, y = 0, yend = y_peak * 0.95),
        linetype = "dashed", color = "#F04E2A", linewidth = 0.9
      ) +
      annotate("text", x = mu, y = y_peak * 1.10,
        label = paste0("[", fmt_num(lb), ", ", fmt_num(ub), "]"),
        color = "#A90533", size = 5
      ) +
      annotate(
        "text",
        x = lb - 0.005,
        y = 0.5*y_peak,
        label = paste0("Lower Bound\n", fmt_num(lb)),
        color = "#F04E2A",
        hjust = 1,
        vjust = 1,
        size = 5
      ) +
      annotate(
        "text",
        x = ub + 0.005,
        y = 0.5*y_peak,
        label = paste0("Upper Bound\n", fmt_num(ub)),
        color = "#F04E2A",
        hjust = 0,
        vjust = 1,
        size = 5
      ) +
      annotate("text", x = mu, y = -0.02 * y_peak,
        label = paste0("p̂1 - p̂2\n", fmt_num(mu)),
        color = "#A90533", vjust = 1, size = 5
      ) +
      labs(
        x = expression("Difference in Population Proportions: " * p[1] - p[2] * ""),
        y = NULL
      ) +
      coord_cartesian(ylim = c(-0.08 * y_peak, 1.5 * y_peak)) +
      theme_minimal(base_size = 13) +
      scale_x_continuous(
        limits = c(-1, 1),
        breaks = seq(-1, 1, by = 0.1)
      ) +
      theme(
        panel.grid = element_blank(),
        axis.title = element_text(face = "bold"),
        axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.line.x = element_line(
          color = 'black',
          linewdith = 0.8
        )
      )
  })
}

shinyApp(ui, server)