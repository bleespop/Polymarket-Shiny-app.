library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(tidyr)
library(readr)
library(scales)

day_levels <- paste0(7:1, "d")
probability_breaks <- c(0.5, 0.6, 0.7, 0.8, 0.9, 1.000001)
probability_labels <- c("0.50-0.59", "0.60-0.69", "0.70-0.79", "0.80-0.89", "0.90-1.00")

format_number <- label_number(accuracy = 1, big.mark = ",", decimal.mark = ".")
format_probability_axis <- label_percent(accuracy = 1, decimal.mark = ".")

format_percentage_points_impl <- function(x, signed = FALSE) {
  vapply(x, function(value) {
    if (is.na(value)) {
      return("...")
    }

    paste0(
      if (signed && value > 0) "+" else "",
      number(value * 100, accuracy = 0.1, big.mark = ",", decimal.mark = "."),
      " pp"
    )
  }, character(1))
}

format_percentage_points <- function(x) format_percentage_points_impl(x)

format_signed_percentage_points <- function(x) format_percentage_points_impl(x, signed = TRUE)

display_metric <- function(value, formatter = identity) {
  if (is.na(value)) {
    return("No data")
  }

  formatter(value)
}

get_metric <- function(summary_table, day_label, column) {
  if (!all(c("days_before_close", column) %in% names(summary_table))) {
    return(NA_real_)
  }

  row_index <- match(day_label, as.character(summary_table$days_before_close))
  if (is.na(row_index)) {
    return(NA_real_)
  }

  summary_table[[column]][[row_index]]
}

kpi_card <- function(title, value, note, accent_class) {
  card(
    fill = FALSE,
    class = paste("metric-card", accent_class),
    tags$div(class = "metric-label", title),
    tags$div(class = "metric-value", value),
    tags$p(class = "metric-note", note)
  )
}

no_data_plot <- function() {
  ggplot() +
    annotate("text", x = 1, y = 1, label = "No data found for the current filters.", size = 5) +
    xlim(0, 2) +
    ylim(0, 2) +
    theme_void()
}

summarize_calibration <- function(data, ...) {
  data %>%
    filter(!is.na(prob_bucket)) %>%
    group_by(...) %>%
    summarise(
      mean_predicted_prob = mean(probability),
      observed_yes_rate = mean(outcome_num),
      calibration_gap = observed_yes_rate - mean_predicted_prob,
      n = n(),
      .groups = "drop"
    )
}

prepare_calibration_points <- function(data, axis_column) {
  data %>%
    select(all_of(c(axis_column, "mean_predicted_prob", "observed_yes_rate"))) %>%
    pivot_longer(
      cols = c(mean_predicted_prob, observed_yes_rate),
      names_to = "series",
      values_to = "value"
    ) %>%
    mutate(
      series = factor(
        series,
        levels = c("mean_predicted_prob", "observed_yes_rate"),
        labels = c("Market price", "Observed Yes rate")
      )
    )
}

market_data <- read_csv("data.csv", show_col_types = FALSE) %>%
  mutate(
    outcome_raw = toupper(as.character(outcome)),
    closingDate = as.Date(closingDate)
  ) %>%
  filter(outcome_raw %in% c("TRUE", "FALSE")) %>%
  transmute(
    slug,
    closingDate,
    outcome_num = as.numeric(outcome_raw == "TRUE"),
    outcome_label = if_else(outcome_raw == "TRUE", "Yes", "No"),
    across(starts_with("probability"))
  )

prepared_data <- market_data %>%
  pivot_longer(
    cols = starts_with("probability"),
    names_to = "snapshot",
    values_to = "probability",
    values_drop_na = TRUE
  ) %>%
  mutate(
    probability = as.numeric(probability),
    days_before_close = factor(paste0(parse_number(snapshot), "d"), levels = day_levels),
    abs_error = abs(probability - outcome_num),
    prob_bucket = cut(
      probability,
      breaks = probability_breaks,
      labels = probability_labels,
      include.lowest = TRUE,
      right = FALSE
    )
  ) %>%
  filter(!is.na(probability), !is.na(days_before_close)) %>%
  select(-snapshot)

slug_data_coverage <- prepared_data %>%
  group_by(slug) %>%
  summarise(
    has_7d = any(days_before_close == "7d"),
    has_1d = any(days_before_close == "1d"),
    .groups = "drop"
  )

min_date <- min(prepared_data$closingDate, na.rm = TRUE)
max_date <- max(prepared_data$closingDate, na.rm = TRUE)

app_theme <- bs_theme(
  version = 5,
  bg = "#f7f3eb",
  fg = "#18212a",
  primary = "#145c63",
  secondary = "#c8793b",
  success = "#2d7a52"
)

plot_theme <- theme_minimal(base_size = 15) +
  theme(
    plot.title.position = "plot",
    plot.title = element_text(face = "bold", size = 16, color = "#18212a"),
    plot.subtitle = element_text(color = "#52606d"),
    axis.title = element_text(face = "bold", color = "#18212a"),
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    strip.text = element_text(face = "bold"),
    axis.text.x = element_text(color = "#33434f"),
    axis.text.y = element_text(color = "#33434f")
  )

app_css <- "
body {
  background: #f5f6f8;
  color: #18212a;
  font-family: 'Segoe UI', sans-serif;
}

.navbar {
  background: #ffffff;
  border-bottom: 1px solid #dde3ea;
}

.navbar-brand,
.nav-link {
  font-weight: 600;
}

.top-banner {
  padding: 0.3rem 0 0.3rem;
}

.hero-banner {
  border-radius: 16px;
  padding: 1.2rem 1.3rem;
  margin-bottom: 1rem;
  background: #ffffff;
  border: 1px solid #dde3ea;
  box-shadow: none;
}

.hero-title {
  margin: 0 0 0.35rem;
  font-family: 'Georgia', serif;
  font-size: 1.7rem;
  font-weight: 700;
}

.hero-copy {
  max-width: 80ch;
  margin: 0;
  font-size: 1rem;
  line-height: 1.5;
  color: #43525f;
}

.page-copy {
  margin-bottom: 1rem;
  max-width: 78ch;
}

.page-copy p {
  margin-bottom: 0.7rem;
  color: #43525f;
}

.card {
  border: 1px solid #dde3ea;
  border-radius: 16px;
  background: #ffffff;
  box-shadow: none;
}

.metric-card {
  min-height: 135px;
}

.metric-card.accent-teal {
  background: #f4fbfb;
}

.metric-card.accent-amber {
  background: #fff8f1;
}

.metric-card.accent-sage {
  background: #f4faf6;
}

.metric-card.accent-ink {
  background: #f7f8fa;
}

.metric-label {
  font-size: 0.92rem;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: #576776;
  margin-bottom: 0.55rem;
}

.metric-value {
  font-size: 2rem;
  line-height: 1.1;
  font-weight: 800;
  font-family: 'Georgia', serif;
  color: #18212a;
}

.metric-note {
  margin: 0.8rem 0 0;
  color: #5c6b77;
}

.card-kicker {
  font-size: 0.88rem;
  text-transform: uppercase;
  letter-spacing: 0.08em;
  color: #7b8a98;
  margin-bottom: 0.2rem;
}

.card-headline {
  margin: 0 0 0.8rem;
  font-size: 1.2rem;
  font-weight: 700;
  color: #18212a;
}

.note-card p:last-child,
.insight-card p:last-child {
  margin-bottom: 0;
}

.insight-card {
  background: #f8fbfd;
}

.sidebar .form-label,
.sidebar label {
  font-weight: 600;
}

.sidebar-copy {
  color: #52606d;
  font-size: 0.95rem;
}

"

ui <- tagList(
  tags$head(tags$style(HTML(app_css))),
  page_navbar(
    title = "Market Price Accuracy and Calibration",
    window_title = "Market Price Accuracy and Calibration",
    theme = app_theme,
    sidebar = sidebar(
      width = "320px",
      title = "Filters",
      tags$p(
        class = "sidebar-copy",
        "Both tabs use the same filters so the accuracy and calibration results stay comparable."
      ),
      dateRangeInput(
        inputId = "date_range",
        label = "Closing date",
        start = min_date,
        end = max_date,
        min = min_date,
        max = max_date
      ),
      selectInput(
        inputId = "outcome_filter",
        label = "Outcome",
        choices = c("All", "Yes", "No"),
        selected = "All"
      ),
      selectInput(
        inputId = "calibration_day",
        label = "Calibration reference day",
        choices = day_levels,
        selected = "1d"
      ),
      selectInput(
        inputId = "tracked_bucket",
        label = "Tracked probability bucket",
        choices = probability_labels,
        selected = "0.70-0.79"
      )
    ),
    header = tags$div(
      class = "top-banner",
      tags$div(
        class = "hero-banner",
        tags$h1(
          class = "hero-title",
          "This Project Examines"
        ),
        tags$p(
          class = "hero-copy",
          "1) whether market prices become more accurate from 7 days to 1 day before close, and 2) whether markets priced around 70% actually resolved Yes about 70% of the time.
          All market prices range from 0 cents to 100 cents, where 50 cents corresponds to a 50% probability."
        )
      )
    ),
    nav_panel(
      "Price Accuracy",
      tags$div(
        class = "page-copy",
        tags$p(
          "Do market prices become more accurate as closing approaches? This is measured with absolute error, the distance between the market probability and the actual outcome."
        ),
        tags$p(
          "If the mean absolute error is lower at 1 day before close than at 7 days before close, the price is closer to the eventual result."
        )
      ),
      uiOutput("accuracy_kpi_cards"),
      card(
        full_screen = TRUE,
        class = "viz-card",
        min_height = "82vh",
        tags$div(class = "card-kicker", "Main chart"),
        tags$h3(class = "card-headline", "Mean absolute error from 7 days to 1 day"),
        plotOutput("accuracy_over_time_plot", height = "72vh")
      ),
      card(
        full_screen = TRUE,
        class = "viz-card",
        min_height = "82vh",
        tags$div(class = "card-kicker", "Direct comparison"),
        tags$h3(class = "card-headline", "Was the 1-day price more accurate than the 7-day price?"),
        plotOutput("accuracy_comparison_plot", height = "72vh")
      )
    ),
    nav_panel(
      "Calibration",
      card(
        fill = FALSE,
        class = "note-card",
        tags$div(class = "card-kicker", "Method"),
        tags$h3(class = "card-headline", "Calibration compares price with the actual outcome"),
        tags$p(
          "Markets are grouped into probability buckets, such as 70%-79%. Then we compare each bucket with the observed share of Yes outcomes. If those numbers are close, the bucket is well calibrated."
        )
      ),
      uiOutput("calibration_kpi_cards"),
      card(
        full_screen = TRUE,
        class = "viz-card",
        min_height = "82vh",
        tags$div(class = "card-kicker", "Main chart"),
        tags$h3(class = "card-headline", "Probability buckets vs observed Yes rate for the selected day"),
        plotOutput("calibration_bucket_plot", height = "72vh")
      ),
      card(
        full_screen = TRUE,
        class = "viz-card",
        min_height = "82vh",
        tags$div(class = "card-kicker", "Selected bucket"),
        tags$h3(class = "card-headline", "How did the selected probability bucket behave over time?"),
        plotOutput("tracked_bucket_plot", height = "72vh")
      )
    )
  )
)

server <- function(input, output, session) {
  filtered_data <- reactive({
    prepared_data %>%
      filter(
        between(closingDate, input$date_range[1], input$date_range[2]),
        input$outcome_filter == "All" | outcome_label == input$outcome_filter
      )
  })

  accuracy_data <- reactive({
    filtered_data() %>%
      semi_join(
        slug_data_coverage %>%
          filter(has_7d, has_1d) %>%
          select(slug),
        by = "slug"
      )
  })

  mean_error_by_day <- reactive({
    data <- accuracy_data()

    if (!nrow(data)) {
      return(tibble())
    }

    data %>%
      group_by(days_before_close) %>%
      summarise(
        mean_abs_error = mean(abs_error),
        .groups = "drop"
      ) %>%
      arrange(days_before_close)
  })

  calibration_by_bucket <- reactive({
    data <- filtered_data()

    if (!nrow(data)) {
      return(tibble())
    }

    summarize_calibration(data, days_before_close, prob_bucket) %>%
      arrange(days_before_close, prob_bucket)
  })

  selected_day_calibration <- reactive({
    data <- filtered_data()

    if (!nrow(data)) {
      return(tibble())
    }

    selected_day <- input$calibration_day

    summarize_calibration(
      filter(data, days_before_close == selected_day),
      prob_bucket
    ) %>%
      mutate(selected_day = selected_day)
  })

  selected_bucket_row <- reactive({
    selected_day_calibration() %>%
      filter(prob_bucket == input$tracked_bucket)
  })

  tracked_bucket_over_time <- reactive({
    calibration_by_bucket() %>%
      filter(prob_bucket == input$tracked_bucket) %>%
      arrange(days_before_close)
  })

  comparison_7d_1d <- reactive({
    data <- accuracy_data() %>%
      filter(days_before_close %in% c("7d", "1d")) %>%
      select(slug, days_before_close, abs_error)

    if (!nrow(data)) {
      return(tibble())
    }

    data %>%
      pivot_wider(names_from = days_before_close, values_from = abs_error) %>%
      filter(!is.na(`7d`), !is.na(`1d`)) %>%
      mutate(
        change = `1d` - `7d`,
        result = case_when(
          change < 0 ~ "1 day was more accurate",
          change > 0 ~ "7 days were more accurate",
          TRUE ~ "Equally accurate"
        ),
        result = factor(
          result,
          levels = c("1 day was more accurate", "Equally accurate", "7 days were more accurate")
        )
      )
  })

  output$accuracy_kpi_cards <- renderUI({
    data <- accuracy_data()
    mae_table <- mean_error_by_day()

    mae_7d <- get_metric(mae_table, "7d", "mean_abs_error")
    mae_1d <- get_metric(mae_table, "1d", "mean_abs_error")
    change <- mae_1d - mae_7d

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      gap = "1rem",
      kpi_card(
        title = "Markets Analyzed",
        value = format_number(dplyr::n_distinct(data$slug)),
        note = "Unique markets after filtering",
        accent_class = "accent-teal"
      ),
      kpi_card(
        title = "MAE 7 Days Before",
        value = display_metric(mae_7d, format_percentage_points),
        note = "Mean absolute error 7 days before close",
        accent_class = "accent-amber"
      ),
      kpi_card(
        title = "MAE 1 Day Before",
        value = display_metric(mae_1d, format_percentage_points),
        note = "Mean absolute error 1 day before close",
        accent_class = "accent-sage"
      ),
      kpi_card(
        title = "Change 7d -> 1d",
        value = display_metric(change, format_signed_percentage_points),
        note = "Negative values mean accuracy improved",
        accent_class = "accent-ink"
      )
    )
  })

  output$calibration_kpi_cards <- renderUI({
    row <- selected_bucket_row()

    if (!nrow(row)) {
      return(
        card(
          fill = FALSE,
          class = "insight-card",
          tags$div(class = "card-kicker", "Selected bucket"),
          tags$h3(class = "card-headline", "No data in the selected bucket"),
          tags$p(
            paste0(
              "Bucket ",
              input$tracked_bucket,
              " contained no markets on the selected day."
            )
          )
        )
      )
    }

    layout_columns(
      col_widths = c(3, 3, 3, 3),
      gap = "1rem",
      kpi_card(
        title = paste0("Bucket ", input$tracked_bucket),
        value = format_probability_axis(row$mean_predicted_prob[[1]]),
        note = paste0("Mean market price on day ", input$calibration_day),
        accent_class = "accent-teal"
      ),
      kpi_card(
        title = "Observed Yes Rate",
        value = format_probability_axis(row$observed_yes_rate[[1]]),
        note = "If this is close to the price, the bucket is well calibrated",
        accent_class = "accent-amber"
      ),
      kpi_card(
        title = "Calibration Error",
        value = format_signed_percentage_points(row$calibration_gap[[1]]),
        note = "Near 0 means close agreement",
        accent_class = "accent-sage"
      ),
      kpi_card(
        title = "Markets in Bucket",
        value = format_number(row$n[[1]]),
        note = "Sample size for this bucket estimate",
        accent_class = "accent-ink"
      )
    )
  })

  output$accuracy_over_time_plot <- renderPlot({
    mae_table <- mean_error_by_day()

    if (!nrow(mae_table)) {
      return(no_data_plot())
    }

    mae_7d <- get_metric(mae_table, "7d", "mean_abs_error")

    plot_table <- mae_table %>%
      mutate(
        comparison_to_7d = case_when(
          days_before_close == "7d" ~ "7-day baseline",
          mean_abs_error <= mae_7d ~ "More accurate than 7d",
          TRUE ~ "Less accurate than 7d"
        ),
        comparison_to_7d = factor(
          comparison_to_7d,
          levels = c("7-day baseline", "More accurate than 7d", "Less accurate than 7d")
        )
      )

    ggplot(plot_table, aes(x = days_before_close, y = mean_abs_error, fill = comparison_to_7d)) +
      geom_hline(yintercept = mae_7d, color = "#7b8794", linetype = "dashed", linewidth = 0.9) +
      geom_col(width = 0.68) +
      geom_text(
        aes(label = format_percentage_points(mean_abs_error)),
        vjust = -0.35,
        size = 4.4,
        color = "#18212a"
      ) +
      scale_fill_manual(
        values = c(
          "7-day baseline" = "#145c63",
          "More accurate than 7d" = "#2d7a52",
          "Less accurate than 7d" = "#d67e4f"
        )
      ) +
      scale_y_continuous(
        labels = function(x) paste0(number(x * 100, accuracy = 1, decimal.mark = ".", big.mark = ","), " pp"),
        limits = c(0, max(plot_table$mean_abs_error, na.rm = TRUE) * 1.18)
      ) +
      labs(
        x = NULL,
        y = "Mean absolute error",
        subtitle = paste(
          "Lower bars mean prices were more accurate. The dashed line is the 7-day baseline,
          so bars below it were more accurate than the 7-day price."
        )
      ) +
      plot_theme +
      theme(legend.position = "top")
  }, res = 110)

  output$accuracy_comparison_plot <- renderPlot({
    comparison_table <- comparison_7d_1d()

    if (!nrow(comparison_table)) {
      return(no_data_plot())
    }

    summary <- comparison_table %>%
      count(result) %>%
      mutate(
        share = n / sum(n)
      )

    ggplot(summary, aes(x = result, y = share, fill = result)) +
      geom_col(width = 0.65) +
      geom_text(
        aes(
          label = paste0(format_probability_axis(share), "\n(", format_number(n), " markets)")
        ),
        vjust = -0.25,
        size = 4.6
      ) +
      scale_fill_manual(
        values = c(
          "1 day was more accurate" = "#2d7a52",
          "Equally accurate" = "#a0a7af",
          "7 days were more accurate" = "#d67e4f"
        )
      ) +
      scale_y_continuous(
        labels = format_probability_axis,
        limits = c(0, max(summary$share, na.rm = TRUE) * 1.2)
      ) +
      labs(
        x = NULL,
        y = "Share of markets",
        subtitle = paste0(
          "If the green bar is highest, the 1-day price was more often more accurate than the 7-day price.\nComparison includes ",
          format_number(nrow(comparison_table)),
          " markets."
        )
      ) +
      plot_theme +
      theme(legend.position = "none")
  }, res = 120)

  output$calibration_bucket_plot <- renderPlot({
    summary_table <- selected_day_calibration()

    if (!nrow(summary_table)) {
      return(no_data_plot())
    }

    plot_table <- summary_table %>%
      mutate(
        highlight = if_else(prob_bucket == input$tracked_bucket, "Selected bucket", "Other buckets")
      ) %>%
      arrange(prob_bucket)

    points <- prepare_calibration_points(plot_table, "prob_bucket")
    selected_day <- summary_table$selected_day[[1]]

    ggplot() +
      geom_segment(
        data = plot_table,
        aes(
          y = prob_bucket,
          yend = prob_bucket,
          x = mean_predicted_prob,
          xend = observed_yes_rate,
          color = highlight
        ),
        linewidth = 2.2,
        lineend = "round"
      ) +
      geom_point(
        data = points,
        aes(x = value, y = prob_bucket, fill = series),
        shape = 21,
        size = 4.6,
        stroke = 0.8,
        color = "#18212a"
      ) +
      scale_color_manual(
        values = c(
          "Selected bucket" = "#145c63",
          "Other buckets" = "#b7c0c8"
        ),
        guide = "none"
      ) +
      scale_fill_manual(values = c("Market price" = "#145c63", "Observed Yes rate" = "#d88948")) +
      scale_x_continuous(labels = format_probability_axis, limits = c(0.5, 1.02)) +
      labs(
        x = "Share",
        y = NULL,
        subtitle = paste0(
          "Each row is one probability bucket on day ",
          selected_day,
          ".\nThe blue point is the market price, and the orange point is the observed outcome."
        )
      ) +
      plot_theme +
      theme(legend.position = "top")
  }, res = 120)

  output$tracked_bucket_plot <- renderPlot({
    bucket_table <- tracked_bucket_over_time()
    selected_bucket <- input$tracked_bucket

    if (!nrow(bucket_table)) {
      return(no_data_plot())
    }

    plot_table <- bucket_table %>%
      mutate(
        day_label = factor(days_before_close, levels = rev(day_levels))
      )

    points <- prepare_calibration_points(plot_table, "day_label")

    ggplot() +
      geom_segment(
        data = plot_table,
        aes(
          y = day_label,
          yend = day_label,
          x = mean_predicted_prob,
          xend = observed_yes_rate
        ),
        color = "#aeb8c1",
        linewidth = 2.2,
        lineend = "round"
      ) +
      geom_point(
        data = points,
        aes(x = value, y = day_label, fill = series),
        shape = 21,
        size = 4.3,
        stroke = 0.8,
        color = "#18212a"
      ) +
      scale_fill_manual(values = c("Market price" = "#145c63", "Observed Yes rate" = "#d88948")) +
      scale_x_continuous(labels = format_probability_axis, limits = c(0.5, 1.02)) +
      labs(
        x = "Share",
        y = NULL,
        subtitle = paste0(
          "This chart only uses bucket ",
          selected_bucket,
          ".\nThe blue point is the market price, and the orange point is the observed outcome."
        )
      ) +
      plot_theme +
      theme(legend.position = "top")
  }, res = 110)
}

market_app <- shinyApp(
  ui = ui,
  server = server,
  options = list(launch.browser = TRUE)
)
app <- market_app

if (interactive() && identical(environment(), globalenv()) && !shiny::isRunning()) {
  shiny::runApp(market_app)
} else {
  market_app
}
