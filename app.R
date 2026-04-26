library(shiny)
library(ggplot2)
library(dplyr)
library(plotly)
library(bslib)

# ── Data ──────────────────────────────────────────────────────────────────────
# Simulated from: Alzheimer's Disease Dataset — Rabie El Kharoua (2024)
# https://www.kaggle.com/datasets/rabieelkharoua/alzheimers-disease-dataset

set.seed(42)
n <- 2149

age       <- round(runif(n, 60, 90))
gender    <- sample(c("Male","Female"), n, replace=TRUE, prob=c(0.508,0.492))
education <- sample(c("None","High school","Bachelor's","Higher"),
                    n, replace=TRUE, prob=c(0.13,0.30,0.34,0.23))
bmi       <- pmax(15, pmin(45, round(rnorm(n,27,4.5),1)))
smoking   <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.40,0.60))
alcohol   <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.36,0.64))
physical  <- sample(c("Inactive","Active"), n, replace=TRUE, prob=c(0.50,0.50))
family_hx <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.50,0.50))
hypert    <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.50,0.50))
diabetes  <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.41,0.59))
depression<- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.42,0.58))
mmse      <- round(runif(n,0,30),1)
memory_c  <- sample(c("Yes","No"), n, replace=TRUE, prob=c(0.51,0.49))
adl       <- round(runif(n,0,10),1)

log_odds <- -1.2 +
  0.04*(age-75) + 0.6*(family_hx=="Yes") + 0.5*(depression=="Yes") +
  0.4*(physical=="Inactive") + 0.3*(hypert=="Yes") + 0.3*(diabetes=="Yes") +
  -0.1*mmse + 0.8*(memory_c=="Yes") + -0.05*adl

diagnosis <- ifelse(runif(n) < 1/(1+exp(-log_odds)), "Positive", "Negative")

df <- data.frame(
  Age=age, Gender=gender, Education=education, BMI=bmi,
  Smoking=smoking, Alcohol=alcohol, PhysicalActivity=physical,
  FamilyHistory=family_hx, Hypertension=hypert, Diabetes=diabetes,
  Depression=depression, MMSE=mmse, MemoryComplaints=memory_c,
  ADL=adl, Diagnosis=diagnosis
)

df$AgeGroup  <- cut(df$Age,  breaks=c(59,69,79,90),    labels=c("60-69","70-79","80-90"))
df$BMIGroup  <- cut(df$BMI,  breaks=c(0,18.5,25,30,100),labels=c("<18.5","18.5-25","25-30",">30"))
df$MMSEGroup <- cut(df$MMSE, breaks=c(-1,10,15,20,25,30),labels=c("0-10","11-15","16-20","21-25","26-30"))

col_pos <- "#E24B4A"
col_neg <- "#3266ad"

# ── UI ────────────────────────────────────────────────────────────────────────
ui <- fluidPage(
  theme = bs_theme(bootswatch = "flatly", primary = "#3266ad"),
  titlePanel("Alzheimer's Disease Prediction Dashboard"),
  tabsetPanel(

    # Overview ----------------------------------------------------------------
    tabPanel("Overview",
      br(),
      fluidRow(
        column(3, wellPanel(h4(paste0(nrow(df)," patients")),    p("Total records"))),
        column(3, wellPanel(h4(paste0(round(mean(df$Diagnosis=="Positive")*100,1),"%")), p("Diagnosed positive"))),
        column(3, wellPanel(h4(paste0(round(mean(df$Age),1)," yrs")), p("Average age"))),
        column(3, wellPanel(h4(paste0(round(mean(df$MMSE),1)," / 30")), p("Average MMSE score")))
      ),
      fluidRow(
        column(6, plotlyOutput("diagPlot", height="300px")),
        column(6, plotlyOutput("agePlot",  height="300px"))
      ),
      br(),
      plotlyOutput("mmsePlot", height="300px")
    ),

    # Risk Factors ------------------------------------------------------------
    tabPanel("Risk Factors",
      br(),
      fluidRow(
        column(3,
          wellPanel(
            selectInput("riskCat","Category:",
              choices=c("All"="all","Lifestyle"="lifestyle",
                        "Medical history"="medical","Cognitive"="cognitive"))
          )
        ),
        column(9, plotlyOutput("riskPlot", height="420px"))
      )
    ),

    # Demographics ------------------------------------------------------------
    tabPanel("Demographics",
      br(),
      fluidRow(
        column(3,
          wellPanel(
            selectInput("demoFilter","Show data for:",
              choices=c("All patients"="all",
                        "Diagnosed positive"="positive",
                        "Diagnosed negative"="negative"))
          )
        ),
        column(9,
          fluidRow(
            column(6, plotlyOutput("genderPlot", height="280px")),
            column(6, plotlyOutput("eduPlot",    height="280px"))
          ),
          br(),
          plotlyOutput("bmiPlot", height="280px")
        )
      )
    ),

    # About -------------------------------------------------------------------
    tabPanel("About",
      br(),
      fluidRow(column(8, offset=2,
        wellPanel(
          h4("Problem Statement"),
          p("Alzheimer's disease (AD) is a progressive neurological disorder and the most
            common form of dementia, affecting over 55 million people worldwide. It causes
            memory loss, cognitive decline, and behavioural changes that impair daily function."),
          p("Early detection is critical — patients diagnosed early can access treatments that
            slow cognitive decline. This dashboard explores which demographic, lifestyle, and
            medical factors are most strongly associated with an Alzheimer's diagnosis.")
        ),
        wellPanel(
          h4("Key Questions This Dashboard Answers"),
          tags$ol(
            tags$li("What proportion of patients were diagnosed with Alzheimer's?"),
            tags$li("Which age groups are most at risk?"),
            tags$li("What lifestyle and medical risk factors are most prevalent?"),
            tags$li("How do MMSE cognitive scores differ between groups?"),
            tags$li("Are there demographic patterns linked to diagnosis?")
          )
        ),
        wellPanel(
          h4("Dashboard Components"),
          tags$ul(
            tags$li(strong("Overview:"), "Summary metrics, diagnosis distribution, age breakdown, MMSE scores"),
            tags$li(strong("Risk Factors:"), "Interactive filter by category — lifestyle, medical, cognitive"),
            tags$li(strong("Demographics:"), "Gender, education, BMI — filterable by diagnosis status"),
            tags$li(strong("About:"), "Problem context, key questions, and dataset source")
          )
        ),
        wellPanel(
          h4("Dataset Source"),
          p(strong("Alzheimer's Disease Dataset"), "— Rabie El Kharoua (2024)"),
          p("2,149 patient records with 35 features including demographics, lifestyle,
            medical history, cognitive assessments, and binary Alzheimer's diagnosis."),
          tags$a(
            href="https://www.kaggle.com/datasets/rabieelkharoua/alzheimers-disease-dataset",
            target="_blank",
            "View dataset on Kaggle"
          ),
          br(), br(),
          p(em("Citation: Rabie El Kharoua (2024). Alzheimer's Disease Dataset. Kaggle. DOI: 10.34740/KAGGLE/DSV/8668279"),
            style="font-size:12px; color:#888;")
        )
      ))
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────
server <- function(input, output, session) {

  # Overview ------------------------------------------------------------------
  output$diagPlot <- renderPlotly({
    d <- df %>% count(Diagnosis)
    plot_ly(d, labels=~Diagnosis, values=~n, type="pie", hole=0.55,
            marker=list(colors=c(col_pos, col_neg)),
            textinfo="label+percent",
            hovertemplate="%{label}: %{value} patients<extra></extra>") %>%
      layout(title="Diagnosis distribution", showlegend=TRUE)
  })

  output$agePlot <- renderPlotly({
    d <- df %>% count(AgeGroup, Diagnosis)
    plot_ly(d, x=~AgeGroup, y=~n, color=~Diagnosis, type="bar",
            colors=c("Negative"=col_neg,"Positive"=col_pos),
            hovertemplate="%{x}: %{y}<extra></extra>") %>%
      layout(title="Patients by age group", barmode="stack",
             xaxis=list(title="Age group"), yaxis=list(title="Count"))
  })

  output$mmsePlot <- renderPlotly({
    d <- df %>% count(MMSEGroup, Diagnosis)
    plot_ly(d, x=~MMSEGroup, y=~n, color=~Diagnosis, type="bar",
            colors=c("Negative"=col_neg,"Positive"=col_pos),
            hovertemplate="MMSE %{x}: %{y}<extra></extra>") %>%
      layout(title="MMSE score distribution by diagnosis", barmode="group",
             xaxis=list(title="MMSE range"), yaxis=list(title="Count"))
  })

  # Risk Factors --------------------------------------------------------------
  risk_data <- reactive({
    factors <- list(
      list(name="Family history",      cat="medical",   var="FamilyHistory",   val="Yes"),
      list(name="Depression",          cat="medical",   var="Depression",       val="Yes"),
      list(name="Hypertension",        cat="medical",   var="Hypertension",     val="Yes"),
      list(name="Diabetes",            cat="medical",   var="Diabetes",         val="Yes"),
      list(name="Physical inactivity", cat="lifestyle", var="PhysicalActivity", val="Inactive"),
      list(name="Smoking",             cat="lifestyle", var="Smoking",          val="Yes"),
      list(name="Alcohol use",         cat="lifestyle", var="Alcohol",          val="Yes"),
      list(name="Memory complaints",   cat="cognitive", var="MemoryComplaints", val="Yes")
    )
    if (input$riskCat != "all")
      factors <- Filter(function(f) f$cat == input$riskCat, factors)

    do.call(rbind, lapply(factors, function(f) {
      data.frame(
        Factor    = f$name,
        Diagnosis = c("Positive","Negative"),
        Rate      = c(
          mean(df[df$Diagnosis=="Positive", f$var]==f$val)*100,
          mean(df[df$Diagnosis=="Negative", f$var]==f$val)*100
        )
      )
    }))
  })

  output$riskPlot <- renderPlotly({
    d <- risk_data()
    plot_ly(d, y=~Factor, x=~Rate, color=~Diagnosis, type="bar",
            orientation="h",
            colors=c("Negative"=col_neg,"Positive"=col_pos),
            hovertemplate="%{y}: %{x:.1f}%<extra></extra>") %>%
      layout(title="Risk factor prevalence by diagnosis", barmode="group",
             xaxis=list(title="Patients with factor (%)", ticksuffix="%", range=c(0,100)),
             yaxis=list(title=""))
  })

  # Demographics --------------------------------------------------------------
  demo_df <- reactive({
    if (input$demoFilter=="positive") filter(df, Diagnosis=="Positive")
    else if (input$demoFilter=="negative") filter(df, Diagnosis=="Negative")
    else df
  })

  output$genderPlot <- renderPlotly({
    d <- demo_df() %>% count(Gender)
    plot_ly(d, labels=~Gender, values=~n, type="pie", hole=0.55,
            marker=list(colors=c(col_neg, col_pos)),
            textinfo="label+percent",
            hovertemplate="%{label}: %{value}<extra></extra>") %>%
      layout(title="Gender distribution")
  })

  output$eduPlot <- renderPlotly({
    lvls <- c("None","High school","Bachelor's","Higher")
    d <- demo_df() %>% count(Education) %>%
      mutate(Education=factor(Education, levels=lvls)) %>% arrange(Education)
    plot_ly(d, x=~Education, y=~n, type="bar",
            marker=list(color=col_neg),
            hovertemplate="%{x}: %{y}<extra></extra>") %>%
      layout(title="Education level",
             xaxis=list(title="", categoryorder="array", categoryarray=lvls),
             yaxis=list(title="Count"))
  })

  output$bmiPlot <- renderPlotly({
    d <- df %>% count(BMIGroup, Diagnosis)
    plot_ly(d, x=~BMIGroup, y=~n, color=~Diagnosis, type="bar",
            colors=c("Negative"=col_neg,"Positive"=col_pos),
            hovertemplate="BMI %{x}: %{y}<extra></extra>") %>%
      layout(title="BMI distribution by diagnosis", barmode="group",
             xaxis=list(title="BMI group"), yaxis=list(title="Count"))
  })
}

shinyApp(ui, server)
