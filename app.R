# STA304 interactive survey website
# Website source: app.R and data/survey_responses.csv must stay in the same project.

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(ggplot2)
})

data_file <- file.path("data", "survey_responses.csv")
if (!file.exists(data_file)) {
  stop("Cannot find data/survey_responses.csv. Run this app from the website folder.")
}

survey <- read.csv(data_file, stringsAsFactors = FALSE, check.names = FALSE)
required_columns <- c(
  "study_hours", "checking", "notifications", "habit", "breaks",
  "focus", "completion", "efficiency", "satisfaction", "productivity"
)
missing_columns <- setdiff(required_columns, names(survey))
if (length(missing_columns)) {
  stop("The survey data is missing required columns: ",
       paste(missing_columns, collapse = ", "))
}

# Keep implausible daily study-hour values out of study-hour analyses only.
survey$study_hours_clean <- ifelse(
  !is.na(survey$study_hours) &
    survey$study_hours >= 0 & survey$study_hours <= 24,
  survey$study_hours,
  NA_real_
)

survey$habit <- factor(
  survey$habit,
  levels = c(
    "All notifications enabled",
    "Only important contacts or apps allowed",
    "Most notifications muted",
    "Do Not Disturb / Focus mode enabled",
    "Phone kept out of reach or away from the study area"
  )
)

habit_labels <- c(
  "All notifications enabled" = "All notifications on",
  "Only important contacts or apps allowed" = "Important contacts/apps only",
  "Most notifications muted" = "Most notifications muted",
  "Do Not Disturb / Focus mode enabled" = "Focus mode enabled",
  "Phone kept out of reach or away from the study area" = "Phone away"
)

predictor_labels <- c(
  checking = "Non-study phone-checking frequency",
  notifications = "Notification interruptions",
  study_hours_clean = "Study hours on a typical day",
  breaks = "Planned study breaks per day"
)

outcome_labels <- c(
  focus = "Ability to stay focused",
  completion = "Study-task completion",
  efficiency = "Efficient use of study time",
  satisfaction = "Satisfaction with study productivity",
  productivity = "Overall self-rated productivity"
)

outcome_short_labels <- c(
  focus = "Focus",
  completion = "Task completion",
  efficiency = "Time efficiency",
  satisfaction = "Productivity satisfaction",
  productivity = "Overall productivity"
)

palette_choices <- c(
  "Harbour teal" = "#147D76",
  "Blue ink" = "#3565A8",
  "Warm amber" = "#B56B2A",
  "Muted plum" = "#785A8C"
)

# A readable string listing groups and their sample sizes; supports ties.
format_groups_with_counts <- function(group_ids, counts) {
  paste(
    vapply(group_ids, function(group_id) {
      sprintf("%s (n = %d)", unname(habit_labels[[group_id]]),
              unname(counts[[group_id]]))
    }, character(1)),
    collapse = "; "
  )
}

# All controls are based on actual survey columns. The CSV has NO demographic
# variable; a phone-habit filter is not a substitute without TA approval.
ui <- page_sidebar(
  title = tags$span(
    tags$strong("STA304"),
    tags$span(class = "brand-detail", " / FIELD NOTES")
  ),
  theme = bs_theme(
    version = 5,
    bg = "#F5F5F0", fg = "#182B32", primary = "#147D76",
    secondary = "#62777B",
    base_font = font_collection("Arial", "Helvetica", "sans-serif"),
    heading_font = font_collection("Arial", "Helvetica", "sans-serif")
  ),
  fillable = TRUE,
  sidebar = sidebar(
    width = 315,
    h5("Explore the responses"),
    p(class = "sidebar-intro",
      "Choose a phone/study behaviour, a study outcome, and the phone-management groups to compare."),
    selectInput(
      "x_variable", "Compare the outcome with",
      choices = setNames(names(predictor_labels), unname(predictor_labels)),
      selected = "checking"
    ),
    selectInput(
      "outcome_variable", "Study outcome",
      choices = setNames(names(outcome_labels), unname(outcome_labels)),
      selected = "productivity"
    ),
    checkboxGroupInput(
      "habits", "Include phone-management habits",
      choices = setNames(levels(survey$habit),
                         habit_labels[levels(survey$habit)]),
      selected = levels(survey$habit)
    ),
    checkboxInput("show_trend", "Show a linear trend", TRUE),
    selectInput("palette", "Chart colour", choices = palette_choices,
                selected = "#147D76"),
    sliderInput(
      "x_range", "X-axis range",
      min = 1, max = 7, value = c(1, 7), step = 1,
      ticks = FALSE
    ),
    sliderInput(
      "outcome_range", "Outcome scale",
      min = 1, max = 7, value = c(1, 7), step = 1,
      ticks = FALSE
    ),
    tags$div(
      class = "filter-note",
      tags$strong("Filter limitation"),
      tags$p(
        "The questionnaire did not collect age, gender, or other demographic variables. The available filter is based on phone-management habits; it does not meet the demographic-filter requirement without the TA's approval."
      )
    )
  ),
  tags$head(tags$style(HTML("\n    :root { --ink:#182B32; --muted:#62777B; --teal:#147D76; --paper:#F5F5F0; --line:#DDE3DE; }\n    body { background:var(--paper); }\n    .navbar { border-bottom:1px solid var(--line); }\n    .brand-detail { color:var(--muted); letter-spacing:.14em; font-size:.72rem; margin-left:.7rem; }\n    .sidebar-intro { color:var(--muted); line-height:1.45; }\n    .hero { padding:1.45rem 0 .7rem; max-width:900px; }\n    .eyebrow { color:var(--teal); font-size:.72rem; font-weight:700; letter-spacing:.16em; text-transform:uppercase; }\n    .hero h1 { font-size:clamp(1.8rem,4vw,3rem); font-weight:700; letter-spacing:-.045em; margin:.35rem 0 .5rem; }\n    .hero p { max-width:760px; color:var(--muted); font-size:1.05rem; line-height:1.55; }\n    .metric { background:#fff; border:1px solid var(--line); border-radius:14px; padding:1rem 1.15rem; min-height:102px; }\n    .metric-label { color:var(--muted); font-size:.76rem; letter-spacing:.1em; text-transform:uppercase; }\n    .metric-value { color:var(--ink); font-size:1.8rem; font-weight:700; margin-top:.2rem; }\n    .metric-note { color:var(--muted); font-size:.8rem; }\n    .card { border:1px solid var(--line); border-radius:14px; box-shadow:0 5px 20px rgba(24,43,50,.035); }\n    .card-header { background:#fff; border-bottom:1px solid var(--line); font-weight:650; }\n    .filter-note { background:#EDF4F1; border-left:3px solid var(--teal); border-radius:5px; padding:.75rem .8rem; margin-top:1.1rem; font-size:.82rem; line-height:1.4; }\n    .filter-note p { margin:.35rem 0 0; color:#42575A; }\n    .note-block { max-width:920px; line-height:1.65; margin-top:.5rem; }\n    .note-block li { margin:.4rem 0; }\n    .summary-heading { margin-top:.35rem; margin-bottom:.65rem; font-size:1.02rem; }\n    .shiny-output-error-validation { color:#7F4538; }\n    @media (max-width: 700px) { .hero { padding-top:1rem; } .hero p { font-size:.96rem; } .metric { min-height:86px; } }\n  "))),
  tags$main(
    class = "container-fluid",
    tags$section(
      class = "hero",
      tags$div(class = "eyebrow", "STA304H5F · student survey"),
      tags$h1("Phone distractions and study productivity"),
      tags$p(
        "Explore how phone and study habits relate to self-reported study outcomes. These comparisons describe associations in a voluntary survey, not cause and effect."
      )
    ),
    layout_columns(
      col_widths = c(4, 4, 4),
      tags$div(
        class = "metric",
        tags$div(class = "metric-label", "Selected responses"),
        tags$div(class = "metric-value", textOutput("n_selected", inline = TRUE)),
        tags$div(class = "metric-note", "After the phone-habit filter")
      ),
      tags$div(
        class = "metric",
        tags$div(class = "metric-label", textOutput("median_label", inline = TRUE)),
        tags$div(class = "metric-value", textOutput("median_outcome", inline = TRUE)),
        tags$div(class = "metric-note", "Outcome scale: 1 to 7")
      ),
      tags$div(
        class = "metric",
        tags$div(class = "metric-label", "Usable study-hour answers"),
        tags$div(class = "metric-value", textOutput("n_hours", inline = TRUE)),
        tags$div(class = "metric-note", "Hours outside 0–24 excluded from study-hour displays")
      )
    ),
    navset_card_tab(
      nav_panel(
        "Relationship",
        card_header(textOutput("relationship_header", inline = TRUE)),
        card_body(
          tags$div(
            role = "img",
            `aria-label` = "Scatterplot of a selected phone/study behaviour against a study outcome.",
            plotOutput("relationship_plot", height = "390px")
          ),
          div(class = "note-block", textOutput("relationship_note"))
        )
      ),
      nav_panel(
        "Compare habits",
        card_header(textOutput("habit_header", inline = TRUE)),
        card_body(
          tags$div(
            role = "img",
            `aria-label` = "Boxplots of a study outcome across phone-management groups.",
            plotOutput("habit_plot", height = "390px")
          ),
          p(class = "metric-note",
            "Boxes show the middle half of responses; points show individual ratings. Horizontal point spread only separates overlapping responses."),
          h5(class = "summary-heading", "What the selected responses show"),
          div(class = "note-block", textOutput("habit_note")),
          h5(class = "summary-heading", "Group-by-group figures"),
          tableOutput("habit_summary")
        )
      ),
      nav_panel(
        "Filtered summary",
        card_header("What does the selected subgroup look like?"),
        card_body(
          div(
            class = "note-block",
            p("These summaries update with the phone-habit filter. They describe selected responses, not population estimates."),
            h5(class = "summary-heading", "Study outcomes"),
            tableOutput("outcome_summary"),
            h5(class = "summary-heading", "Phone and study behaviours"),
            tableOutput("behaviour_summary")
          )
        )
      ),
      nav_panel(
        "About the data",
        card_header("What these responses can—and cannot—tell us"),
        card_body(
          div(
            class = "note-block",
            h4("Study design"),
            p("This voluntary survey asked STA304 students about smartphone distractions, study habits, and outcomes over the previous 14 days. Responses are self-reported, so the site does not establish causal effects."),
            h4("Cleaning and sample size"),
            p(textOutput("cleaning_note", inline = TRUE)),
            h4("How to read the measures"),
            tags$ul(
              tags$li("Phone checking: 1 = never; 7 = very frequently checking a phone for non-study reasons."),
              tags$li("Notification interruptions: 1 = never; 7 = very frequently interrupted by notifications."),
              tags$li("Focus, task completion, time efficiency, and satisfaction use 1–7 agreement scales; higher values indicate stronger agreement."),
              tags$li("Overall productivity uses 1 = very low to 7 = very high."),
              tags$li("In the relationship plot, larger circles indicate multiple responses with identical values; numeric values are not shifted."),
              tags$li("In the habit boxplots, individual points are shifted only horizontally to prevent overlap."),
              tags$li("Study-hour values outside 0–24 are excluded only from study-hour calculations. Other answers from those responses remain."),
              tags$li("No demographic variables were collected, so the available phone-habit control is not a demographic filter. Instructor/TA approval is needed for a substitute.")
            ),
            h4("Caveats"),
            tags$ul(
              tags$li("Participants volunteered; this was not a probability sample of all students."),
              tags$li("Self-reported behaviours and outcomes may contain recall or response bias."),
              tags$li("Subgroup sizes are sometimes small, so apparent group differences may be unstable."),
              tags$li("Correlations and group comparisons do not prove that changing phone habits causes a change in studying.")
            ),
            h4("Data and code"),
            p("The app uses the de-identified responses included with this project. The source code and cleaning decisions are documented in the project repository.")
          )
        )
      )
    )
  )
)

server <- function(input, output, session) {
  observeEvent(input$x_variable, {
    x <- survey[[input$x_variable]]
    x <- x[is.finite(x)]
    if (!length(x)) return()
    lower <- floor(min(x))
    upper <- ceiling(max(x))
    if (lower >= upper) upper <- lower + 1
    step <- if (input$x_variable == "study_hours_clean") 0.5 else 1
    updateSliderInput(session, "x_range", min = lower, max = upper,
                      value = c(lower, upper), step = step)
  }, ignoreInit = FALSE)

  filtered_data <- reactive({
    if (is.null(input$habits) || !length(input$habits)) {
      return(survey[0, , drop = FALSE])
    }
    survey[!is.na(survey$habit) & as.character(survey$habit) %in% input$habits, , drop = FALSE]
  })

  output$n_selected <- renderText(nrow(filtered_data()))

  output$median_label <- renderText({
    paste("Median", unname(outcome_short_labels[[input$outcome_variable]]))
  })

  output$median_outcome <- renderText({
    values <- filtered_data()[[input$outcome_variable]]
    if (!length(values) || all(is.na(values))) return("—")
    sprintf("%.1f / 7", median(values, na.rm = TRUE))
  })

  output$n_hours <- renderText({
    sum(!is.na(filtered_data()$study_hours_clean))
  })

  output$relationship_header <- renderText({
    paste(unname(predictor_labels[[input$x_variable]]), "and",
          tolower(unname(outcome_labels[[input$outcome_variable]])))
  })

  output$relationship_plot <- renderPlot({
    x_name <- input$x_variable
    y_name <- input$outcome_variable
    df <- filtered_data()
    df <- df[!is.na(df[[x_name]]) & !is.na(df[[y_name]]), , drop = FALSE]
    validate(need(nrow(df) >= 3,
                  "Select phone-management groups with at least three complete responses."))

    p <- ggplot(df, aes(x = .data[[x_name]], y = .data[[y_name]])) +
      geom_count(color = input$palette, alpha = 0.78) +
      scale_size_area(max_size = 8, name = "Responses\nat same value") +
      scale_y_continuous(breaks = 1:7) +
      coord_cartesian(xlim = input$x_range, ylim = input$outcome_range) +
      labs(
        x = unname(predictor_labels[[x_name]]),
        y = paste0(unname(outcome_labels[[y_name]]), " (1–7)"),
        caption = paste0(
          "Complete responses used in the analysis: ", nrow(df),
          ". Axis limits change the view only."
        )
      ) +
      theme_minimal(base_size = 13) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.title = element_text(color = "#344A50"),
        plot.caption = element_text(color = "#62777B", hjust = 0),
        legend.position = "bottom"
      )
    if (isTRUE(input$show_trend) &&
        length(unique(df[[x_name]])) > 1 &&
        length(unique(df[[y_name]])) > 1) {
      p <- p + geom_smooth(
        method = "lm", se = TRUE,
        color = "#B56B2A", linewidth = 0.9
      )
    }
    p
  }, res = 96)

  output$relationship_note <- renderText({
    x_name <- input$x_variable
    y_name <- input$outcome_variable
    df <- filtered_data()
    df <- df[!is.na(df[[x_name]]) & !is.na(df[[y_name]]), , drop = FALSE]
    if (nrow(df) < 3 || length(unique(df[[x_name]])) < 2 ||
        length(unique(df[[y_name]])) < 2) {
      return("There are not enough distinct complete responses to summarize this relationship.")
    }
    r <- suppressWarnings(cor(df[[x_name]], df[[y_name]]))
    if (!is.finite(r)) {
      return("The correlation cannot be calculated for the selected responses.")
    }
    strength <- if (abs(r) < 0.10) "very weak" else if (abs(r) < 0.30) {
      "weak"
    } else if (abs(r) < 0.50) "moderate" else "strong"
    direction <- if (abs(r) < 0.10) "" else if (r > 0) " positive" else " negative"
    sprintf(
      "Across %d complete responses, the relationship between %s and %s is %s%s (Pearson r = %.2f). This describes the selected sample, not cause and effect.",
      nrow(df), tolower(unname(predictor_labels[[x_name]])),
      tolower(unname(outcome_labels[[y_name]])), strength, direction, r
    )
  })

  output$habit_header <- renderText({
    paste(unname(outcome_labels[[input$outcome_variable]]),
          "across phone-management habits")
  })

  output$habit_plot <- renderPlot({
    y_name <- input$outcome_variable
    df <- filtered_data()
    df <- df[!is.na(df[[y_name]]) & !is.na(df$habit), , drop = FALSE]
    validate(need(nrow(df) >= 2,
                  "Select phone-management groups containing at least two complete responses."))

    ggplot(df, aes(x = habit, y = .data[[y_name]])) +
      geom_boxplot(
        width = 0.62, outlier.shape = NA,
        fill = "#DCECE7", color = "#315B58", linewidth = 0.7
      ) +
      geom_jitter(width = 0.13, height = 0,
                  alpha = 0.58, size = 2, color = input$palette) +
      scale_x_discrete(labels = habit_labels) +
      scale_y_continuous(breaks = 1:7) +
      coord_cartesian(ylim = input$outcome_range) +
      labs(
        x = NULL,
        y = paste0(unname(outcome_labels[[y_name]]), " (1–7)"),
        caption = "Each point is one response; horizontal spread separates overlapping ratings."
      ) +
      theme_minimal(base_size = 12) +
      theme(
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.text.x = element_text(angle = 24, hjust = 1, color = "#344A50"),
        axis.title.y = element_text(color = "#344A50"),
        plot.caption = element_text(color = "#62777B", hjust = 0)
      )
  }, res = 96)

  # NEW: data-driven, plain-language interpretation of the boxplot.
  # Handles the empty filter, one group, equal medians, ties, and small groups.
  # This updates whenever the study outcome or habit selection changes.
  output$habit_note <- renderText({
    y_name <- input$outcome_variable
    df <- filtered_data()
    df <- df[!is.na(df[[y_name]]) & !is.na(df$habit), , drop = FALSE]
    if (!nrow(df)) {
      return("No complete responses are available for the selected phone-management groups.")
    }

    groups <- split(df[[y_name]], droplevels(df$habit), drop = TRUE)
    group_medians <- vapply(groups, median, numeric(1))
    group_counts <- vapply(groups, length, integer(1))
    outcome_name <- tolower(unname(outcome_labels[[y_name]]))

    if (length(groups) == 1L) {
      only_group <- names(groups)[1]
      small_note <- if (group_counts[[only_group]] < 5L) {
        " This group contains fewer than five responses, so interpret the median cautiously."
      } else ""
      return(sprintf(
        "Among the selected responses, %s has a median %s of %.1f out of 7 (%d response%s). Only one group is selected, so a between-group comparison is not possible.%s",
        unname(habit_labels[[only_group]]), outcome_name,
        group_medians[[only_group]], group_counts[[only_group]],
        if (group_counts[[only_group]] == 1L) "" else "s", small_note
      ))
    }

    highest <- max(group_medians)
    lowest <- min(group_medians)
    if (highest == lowest) {
      comparison <- sprintf(
        "All %d selected phone-management groups have the same median %s: %.1f out of 7. The observed group medians therefore do not differ.",
        length(groups), outcome_name, highest
      )
    } else {
      high_ids <- names(group_medians)[group_medians == highest]
      low_ids <- names(group_medians)[group_medians == lowest]
      comparison <- sprintf(
        "Among %d selected responses, the highest median %s is %.1f out of 7 for %s; the lowest is %.1f for %s. The difference between these group medians is %.1f points.",
        nrow(df), outcome_name,
        highest, format_groups_with_counts(high_ids, group_counts),
        lowest, format_groups_with_counts(low_ids, group_counts),
        highest - lowest
      )
    }

    size_note <- sprintf(
      " Group sizes range from %d to %d responses.",
      min(group_counts), max(group_counts)
    )
    small_note <- if (any(group_counts < 5L)) {
      " At least one group has fewer than five responses; comparisons may be unstable."
    } else ""
    paste0(
      comparison, size_note, small_note,
      " These are descriptive differences in a voluntary survey; they do not show that a phone-management habit causes better or worse outcomes."
    )
  })

  output$habit_summary <- renderTable({
    y_name <- input$outcome_variable
    df <- filtered_data()
    df <- df[!is.na(df[[y_name]]) & !is.na(df$habit), , drop = FALSE]
    if (!nrow(df)) return(data.frame())
    groups <- split(df[[y_name]], droplevels(df$habit), drop = TRUE)
    do.call(rbind, lapply(names(groups), function(h) {
      values <- groups[[h]]
      data.frame(
        `Phone-management habit` = unname(habit_labels[[h]]),
        `Responses` = length(values),
        `Median` = median(values),
        `Middle 50%` = sprintf(
          "%g–%g", unname(quantile(values, .25)),
          unname(quantile(values, .75))
        ),
        check.names = FALSE
      )
    }))
  }, striped = TRUE, bordered = FALSE, spacing = "s", digits = 1)

  output$outcome_summary <- renderTable({
    df <- filtered_data()
    if (!nrow(df)) return(data.frame())
    vars <- names(outcome_labels)
    data.frame(
      Outcome = unname(outcome_labels),
      `Complete responses` = vapply(vars, function(v) sum(!is.na(df[[v]])), integer(1)),
      Mean = vapply(vars, function(v) if (all(is.na(df[[v]]))) NA_real_ else mean(df[[v]], na.rm = TRUE), numeric(1)),
      Median = vapply(vars, function(v) if (all(is.na(df[[v]]))) NA_real_ else median(df[[v]], na.rm = TRUE), numeric(1)),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s", digits = 2)

  output$behaviour_summary <- renderTable({
    df <- filtered_data()
    if (!nrow(df)) return(data.frame())
    vars <- names(predictor_labels)
    data.frame(
      Measure = unname(predictor_labels[vars]),
      `Complete responses` = vapply(vars, function(v) sum(!is.na(df[[v]])), integer(1)),
      Mean = vapply(vars, function(v) if (all(is.na(df[[v]]))) NA_real_ else mean(df[[v]], na.rm = TRUE), numeric(1)),
      Median = vapply(vars, function(v) if (all(is.na(df[[v]]))) NA_real_ else median(df[[v]], na.rm = TRUE), numeric(1)),
      check.names = FALSE
    )
  }, striped = TRUE, bordered = FALSE, spacing = "s", digits = 2)

  output$cleaning_note <- renderText({
    d <- filtered_data()
    invalid_hours <- sum(!is.na(d$study_hours) & is.na(d$study_hours_clean))
    duplicate_flags <- if ("later_repeated_id" %in% names(d)) {
      sum(d$later_repeated_id == 1, na.rm = TRUE)
    } else NA_integer_
    base <- paste0(
      "The current filter includes ", nrow(d), " response rows. ", invalid_hours,
      " study-hour value(s) outside 0–24 are excluded only from study-hour summaries; all other answers remain included."
    )
    if (!is.na(duplicate_flags) && duplicate_flags > 0) {
      paste0(
        base, " The project dataset also flags ", duplicate_flags,
        " later response row(s) associated with a repeated participant identifier; consult the group's documented cleaning decision."
      )
    } else base
  })
}

shinyApp(ui, server)
