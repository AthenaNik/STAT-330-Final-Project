# STAT 330 | Final math grade explorer
# Put student-mat.csv beside this file.
# Install dependencies with install.packages(c("shiny", "rsample")).
# Run with shiny::runApp("path/to/app-folder").
# To publish after connecting your shinyapps.io account in RStudio, use
# the Publish button or rsconnect::deployApp("path/to/app-folder").

library(shiny)
library(rsample)

# These are the predictors that remain in data_set3 in index.qmd.
predictor_labels <- c(
  Medu = "Mother's education",
  Fedu = "Father's education",
  sex = "sex",
  studytime = "Weekly study time",
  failures = "Past class failures",
  famrel = "Quality of family relationships",
  freetime = "Free time after school",
  Walc = "Weekend alcohol consumption",
  health = "Current health status",
  goout = "Going out with friends",
  absences = "School absences"
)

csv_path <- "student-mat.csv"
if (!file.exists(csv_path)) {
  stop("Place student-mat.csv in the same folder as app.R.", call. = FALSE)
}

students <- read.table(
  csv_path, header = TRUE, sep = ";", quote = '"',
  stringsAsFactors = FALSE, na.strings = c("", "NA")
)
columns <- c("G3", names(predictor_labels))
missing_columns <- setdiff(columns, names(students))
if (length(missing_columns)) {
  stop("Missing CSV columns: ", paste(missing_columns, collapse = ", "),
       call. = FALSE)
}
students <- students[columns]
# Keep the same students across all predictor selections.
students <- students[complete.cases(students), , drop = FALSE]
students[] <- lapply(students, function(column) {
  if (is.character(column)) as.factor(column) else column
})

# Generate the same folds for every model, as in index.qmd.
set.seed(330)
folds <- vfold_cv(students, v = 10, repeats = 10)

fit_selection <- function(selected) {
  model_formula <- if (length(selected)) {
    reformulate(selected, response = "G3")
  } else {
    G3 ~ 1
  }

  fold_mse <- vapply(folds$splits, function(split) {
    training <- analysis(split)
    held_out <- assessment(split)
    model <- lm(model_formula, data = training)
    errors <- held_out$G3 - predict(model, newdata = held_out)
    mean(errors^2)
  }, numeric(1))

  list(
    formula = model_formula,
    rmse = sqrt(mean(fold_mse)),
    fitted = fitted(lm(model_formula, data = students))
  )
}

ui <- fluidPage(
  title = "STAT 330 Final Grade Explorer",
  tags$head(tags$style(HTML("
    body { background:#f3f6fa; color:#19283c; }
    .container-fluid { max-width:1180px; padding:28px 22px; }
    .course { color:#146971; font-weight:700; letter-spacing:.08em; }
    h1 { margin:8px 0 12px; font-weight:700; }
    .intro { margin-bottom:25px; color:#49596d; }
    .well, .results { background:#fff; border:1px solid #d9e2eb;
      border-radius:14px; padding:20px; box-shadow:none; }
    .control-label, .metric-label { font-weight:700; }
    .checkbox { margin:8px 0; }
    .checkbox input { accent-color:#146971; }
    .metric { font-size:36px; font-weight:700; color:#146971;
      font-variant-numeric:tabular-nums; }
    .model { overflow-wrap:anywhere; margin:12px 0; }
    .note { color:#49596d; }
    .source { margin-top:16px; }
  "))),
  tags$div(class = "course", "STAT 330"),
  tags$h1("Final grade explorer"),
  tags$p(class = "intro",
         "Choose predictors to see how they affect the fit for final math grades (G3)."),
  sidebarLayout(
    sidebarPanel(
      checkboxGroupInput(
        "predictors", "Include predictors",
        choices = setNames(names(predictor_labels),
                           paste0(predictor_labels, " (", names(predictor_labels), ")")),
        selected = c("Medu", "failures")
      ),
      tags$p(class = "note", "Clear all boxes to compare with the mean-grade baseline."),
      width = 4
    ),
    mainPanel(
      tags$section(
        class = "results",
        tags$div(
          role = "status",
          tags$div(class = "metric-label", "Cross-validated RMSE"),
          tags$div(class = "metric", textOutput("rmse", inline = TRUE)),
          tags$p(class = "note",
                 "Calculated as the square root of mean held-out MSE across 10 repeats of 10-fold cross-validation."),
          tags$p(class = "model", tags$strong("Model "), textOutput("formula", inline = TRUE))
        ),
        tags$h2("Observed and fitted grades"),
        plotOutput("fit_plot", height = "365px"),
        tags$p(class = "note",
               "Each point is an observed grade. The line connects fitted grades from the model trained on all students. Students are ordered by fitted grade.")
      ),
      tags$p(class = "source", "Source ",
             tags$a("Cortez and Silva, UCI Student Performance",
                    href = "https://doi.org/10.24432/C5TG7T")),
      width = 8
    )
  )
)

server <- function(input, output, session) {
  result <- reactive({
    selected <- intersect(names(predictor_labels), input$predictors)
    fit_selection(selected)
  })

  output$rmse <- renderText(sprintf("%.2f grade points", result()$rmse))
  output$formula <- renderText(paste(deparse(result()$formula), collapse = " "))

  output$fit_plot <- renderPlot({
    fitted_grades <- result()$fitted
    student_order <- order(fitted_grades)
    observed <- students$G3[student_order]
    fitted_grades <- fitted_grades[student_order]
    positions <- seq_along(observed)
    limits <- range(0, 20, fitted_grades)
    point_color <- adjustcolor("#435b7d", alpha.f = 0.5)
    line_color <- "#087c7b"

    par(mar = c(4.3, 4.2, 2.2, 0.8), las = 1, col.axis = "#49596d")
    plot(positions, observed, type = "n", bty = "l", ylim = limits,
         xlab = "Students ordered by fitted grade", ylab = "Final math grade")
    abline(h = axTicks(2), col = "#e2e9f1")
    points(positions, observed, pch = 16, cex = 0.72, col = point_color)
    lines(positions, fitted_grades, col = line_color, lwd = 3)
    legend("top", legend = c("Observed grade", "Fitted grade"),
           pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 3),
           col = c("#435b7d", line_color), bty = "n", horiz = TRUE,
           inset = c(0, -0.09), xpd = TRUE)
  }, alt = "Observed final math grades and the fitted grade line, ordered from lowest to highest fitted value.")
}

shinyApp(ui, server)
