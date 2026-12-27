library(shiny)
library(shinydashboard)
library(ggplot2)
source("R/clean.R")
source("R/model.R")
source("R/survival.R")

hr <- load_hr()

# Redefine "left" for each view. Other leavers count as stayers until their exit date.
view <- function(status) {
  d <- hr
  if (!is.null(status)) d$Termd <- as.integer(d$EmploymentStatus == status)
  d$Attrition <- factor(ifelse(d$Termd == 1, "Yes", "No"), levels = c("No", "Yes"))
  list(d = d, scores = compare_models(d), model = fit_logistic(d),
       km = km_fit(d), cox = cox_fit(d))
}
views <- list("All leavers" = view(NULL),
              "Resignations" = view("Voluntarily Terminated"),
              "Dismissals" = view("Terminated for Cause"))

num <- function(id, label, col) {
  r <- range(hr[[col]])
  numericInput(id, sprintf("%s (%s to %s)", label, r[1], r[2]),
               value = median(hr[[col]]), min = r[1], max = r[2])
}

ui <- dashboardPage(
  dashboardHeader(title = "HR Attrition"),
  dashboardSidebar(
    selectInput("type", "Type of leaving", names(views)),
    sidebarMenu(
    menuItem("Overview", tabName = "overview"),
    menuItem("Drivers", tabName = "drivers"),
    menuItem("When do people leave?", tabName = "when"),
    menuItem("Risk", tabName = "risk"),
    menuItem("Limitations", tabName = "limits"))),
  dashboardBody(h4(textOutput("warning")), tabItems(
    tabItem("overview",
      fluidRow(valueBoxOutput("n"), valueBoxOutput("left"), valueBoxOutput("rate")),
      fluidRow(box(width = 12, title = "Model scores on unseen data",
                   tableOutput("scores")))),
    tabItem("drivers", fluidRow(box(width = 12,
      selectInput("by", "Compare attrition by",
                  c("Department", "ManagerName", "RecruitmentSource", "Position")),
      plotOutput("rates", height = 550)))),
    tabItem("when", fluidRow(
      box(width = 12, plotOutput("km")),
      box(width = 12, title = "Compare groups",
          selectInput("group", "Group by", c("Department", "RecruitmentSource")),
          plotOutput("km_groups", height = 450),
          p("A small p-value means the curves differ somewhere, not which group or why.")),
      box(width = 5, title = "Retention over time", tableOutput("retention")),
      box(width = 7, title = "Cox model", tableOutput("hazards"),
          p("A range that includes 1 means no clear effect. These are associations, not causes.")))),
    tabItem("risk", fluidRow(
      box(width = 6,
          num("salary", "Salary", "Salary"),
          num("engagement", "Engagement score", "EngagementSurvey"),
          num("satisfaction", "Satisfaction score", "EmpSatisfaction"),
          num("absences", "Absences", "Absences"),
          actionButton("go", "Estimate risk")),
      box(width = 6, h3(textOutput("prob")),
          p("This model is barely better than chance. Do not use it to make decisions about a person.")))),
    tabItem("limits", box(width = 12, tags$ul(
      tags$li("Small sample from a fictional teaching dataset."),
      tags$li("The four predictors carry very little signal."),
      tags$li("Group differences are associations, not causes."),
      tags$li("Manager and position groups can be very small."))))
  ))
)

server <- function(input, output, session) {
  v <- reactive(views[[input$type]])
  output$warning <- renderText(if (sum(v()$d$Termd) < 40)
    sprintf("Only %d cases in this view, so treat models and curves as very uncertain.", sum(v()$d$Termd)))

  output$n <- renderValueBox(valueBox(nrow(hr), "Employees"))
  output$left <- renderValueBox(valueBox(sum(v()$d$Termd), "Left", color = "red"))
  output$rate <- renderValueBox(valueBox(
    sprintf("%.1f%%", 100 * mean(v()$d$Termd)), "Left, all years", color = "yellow"))
  output$scores <- renderTable(v()$scores, digits = 3)

  output$km <- renderPlot(plot(v()$km, xlab = "Years since hire", ylab = "Share still employed",
                              main = "Kaplan-Meier retention curve with 95% range"))
  output$km_groups <- renderPlot(plot_groups(v()$d, input$group))
  output$retention <- renderTable(km_table(v()$d))
  output$hazards <- renderTable(cox_table(v()$cox), digits = 3)

  output$rates <- renderPlot({
    g <- hr[[input$by]]
    s <- data.frame(group = names(table(g)),
                    rate = as.numeric(tapply(v()$d$Termd, g, mean)),
                    n = as.numeric(table(g)))
    ggplot(s, aes(rate, reorder(group, rate))) +
      geom_col(fill = "steelblue") +
      geom_text(aes(label = paste0("n=", n)), hjust = -0.1) +
      scale_x_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, 1.15),
                         breaks = seq(0, 1, 0.25)) +
      labs(x = "Share who left", y = NULL) + theme_minimal(base_size = 14)
  })

  estimate <- eventReactive(input$go, {
    new <- data.frame(Salary = input$salary, EngagementSurvey = input$engagement,
                      EmpSatisfaction = input$satisfaction, Absences = input$absences)
    cols <- names(new)
    ok <- all(mapply(function(v, col) !is.na(v) && v >= min(hr[[col]]) && v <= max(hr[[col]]),
                     new, cols))
    validate(need(ok, "Enter every value within the range shown."))
    list(type = input$type, p = predict_logistic(v()$model, new))
  })
  output$prob <- renderText(sprintf("Estimated probability (%s): %.0f%%", estimate()$type, 100 * estimate()$p))
}

shinyApp(ui, server)
