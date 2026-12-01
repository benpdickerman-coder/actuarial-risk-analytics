library(shiny)
library(ggplot2)
requireNamespace("MASS", quietly = TRUE)

models <- readRDS("actuarial_models.rds")

sim_inputs <- if (file.exists("simulation_inputs.rds")) {
  readRDS("simulation_inputs.rds")
} else NULL

# Formatting functions

money <- function(x, digits = 2) {
  paste0("€", formatC(x, format = "f",
                      digits = digits, big.mark = ","))
}

number <- function(x, digits = 0) {
  formatC(x, format = "f",
          digits = digits, big.mark = ",")
}

percent <- function(x, digits = 2) {
  paste0(number(x, digits), "%")
}

axis_money <- function(x) money(x, 0)

axis_millions <- function(x) {
  paste0("€", number(x / 1e6, 1), "M")
}

palette <- c(
  Combined = "#0E807A",
  Gamma = "#365A82",
  Lognormal = "#B9783F"
)

chart_theme <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "bold", size = 15, color = "#182C42"),
      axis.title = element_text(color = "#60748A"),
      axis.text = element_text(color = "#52667C"),
      panel.grid.minor = element_blank(),
      legend.position = "bottom",
      legend.title = element_blank(),
      plot.margin = margin(12, 12, 12, 12)
    )
}

metric <- function(label, id, detail = NULL, accent = FALSE) {
  div(
    class = paste("metric",
                  if (accent) "metric-accent" else ""),
    div(class = "metric-label", label),
    div(class = "metric-value",
        textOutput(id, inline = TRUE)),
    if (!is.null(detail))
      div(class = "metric-detail", detail)
  )
}

panel <- function(title, ..., subtitle = NULL) {
  div(
    class = "analysis-panel",
    h3(title),
    if (!is.null(subtitle))
      p(class = "muted", subtitle),
    ...
  )
}

heading <- function(kicker, title, subtitle) {
  div(
    class = "page-heading",
    div(class = "eyebrow", kicker),
    h1(title),
    p(subtitle)
  )
}

# Dashboard styling

css <- "
body {
  background: #f2f5f8;
  color: #182c42;
  font-family: system-ui, -apple-system, sans-serif;
  font-size: 14px;
}

.navbar-default {
  background: #152a40;
  border: 0;
  border-radius: 0;
  margin-bottom: 0;
  box-shadow: 0 3px 12px rgba(20,40,62,.13);
}

.navbar-default .navbar-brand,
.navbar-default .navbar-brand:hover {
  color: white;
  font-weight: 700;
}

.navbar-default .navbar-nav > li > a {
  color: #c9d6e4;
  padding-top: 19px;
  padding-bottom: 19px;
  font-weight: 600;
}

.navbar-default .navbar-nav > li > a:hover {
  color: white;
  background: #233b52;
}

.navbar-default .navbar-nav > .active > a,
.navbar-default .navbar-nav > .active > a:hover,
.navbar-default .navbar-nav > .active > a:focus {
  color: white;
  background: #24485b;
  box-shadow: inset 0 -3px #49c4b4;
}

.navbar-default .navbar-toggle .icon-bar {
  background: white;
}

.brand-mark {
  display: inline-block;
  background: #39b6a9;
  width: 11px;
  height: 11px;
  border-radius: 3px;
  margin-right: 8px;
}

.tab-content {
  max-width: 1500px;
  margin: auto;
  padding: 6px 20px 38px;
}

.page-heading {
  padding: 27px 0 18px;
}

.eyebrow {
  font-size: 11px;
  letter-spacing: 1.7px;
  text-transform: uppercase;
  color: #0e807a;
  font-weight: 800;
  margin-bottom: 5px;
}

.page-heading h1 {
  font-weight: 750;
  letter-spacing: -1.1px;
  font-size: 31px;
  margin: 5px 0 8px;
}

.page-heading p, .muted {
  color: #60748a;
  line-height: 1.6;
}

.well {
  background: white;
  border: 1px solid #dce5ee;
  border-radius: 12px;
  padding: 20px;
  box-shadow: 0 2px 8px rgba(30,50,70,.045);
}

.control-label {
  color: #36516b;
  font-weight: 650;
  font-size: 12px;
}

.form-control, .selectize-input {
  border-color: #d5e0ea;
  border-radius: 6px;
  box-shadow: none;
}

.irs-bar, .irs-bar-edge, .irs-single {
  background: #0e807a !important;
  border-color: #0e807a !important;
}

.btn-primary {
  background: #0e807a;
  border-color: #0e807a;
  font-weight: 650;
}

.btn-primary:hover, .btn-primary:focus {
  background: #0b6662;
  border-color: #0b6662;
}

.metric-grid {
  display: grid;
  grid-template-columns: repeat(3,minmax(0,1fr));
  gap: 12px;
  margin-bottom: 16px;
}

.metric-grid.four {
  grid-template-columns: repeat(4,minmax(0,1fr));
}

.metric {
  background: white;
  border: 1px solid #dce5ee;
  border-radius: 12px;
  padding: 19px 17px;
  min-width: 0;
  box-shadow: 0 2px 8px rgba(30,50,70,.045);
}

.metric-accent {
  background: #15384a;
  border-color: #15384a;
  color: white;
}

.metric-label {
  font-size: 11px;
  text-transform: uppercase;
  letter-spacing: .7px;
  font-weight: 700;
  color: #61788e;
  margin-bottom: 9px;
}

.metric-value {
  font-size: 25px;
  font-weight: 750;
  letter-spacing: -.5px;
  overflow-wrap: anywhere;
  line-height: 1.15;
}

.metric-detail {
  font-size: 11px;
  color: #60748a;
  margin-top: 8px;
}

.metric-accent .metric-label,
.metric-accent .metric-detail {
  color: #bcdcd9;
}

.analysis-panel {
  background: white;
  border: 1px solid #dce5ee;
  border-radius: 12px;
  padding: 19px 21px;
  margin-bottom: 16px;
  box-shadow: 0 2px 8px rgba(30,50,70,.045);
}

.analysis-panel h3 {
  font-size: 17px;
  font-weight: 750;
  margin-top: 0;
  margin-bottom: 12px;
}

.analysis-panel p {
  line-height: 1.65;
}

.table {
  font-size: 12px;
  margin-bottom: 9px;
}

.table > thead > tr > th {
  background: #f0f5f8;
  color: #36516b;
  padding: 9px;
}

.table > tbody > tr > td {
  padding: 9px;
  border-color: #edf1f5;
  white-space: nowrap;
}

.table-wrap {
  overflow-x: auto;
}

.callout {
  border-left: 4px solid #0e807a;
  background: #e9f5f3;
  color: #31545b;
  padding: 12px 14px;
  border-radius: 5px;
  margin: 13px 0;
  line-height: 1.6;
}

.caution {
  border-left-color: #b9783f;
  background: #faf1e6;
  color: #6c4b2d;
}

.scenario {
  font-size: 12px;
  color: #36516b;
  padding: 10px 12px;
  background: #eef4f8;
  border-radius: 7px;
  margin-bottom: 16px;
}

.download-row {
  display: flex;
  gap: 8px;
  flex-wrap: wrap;
  margin: 12px 0;
}

.footnote {
  color: #60748a;
  font-size: 12px;
  line-height: 1.6;
  margin: 14px 0;
}

.method-list li {
  line-height: 1.65;
  margin-bottom: 6px;
}

@media(max-width:1000px) {
  .metric-grid.four {
    grid-template-columns: repeat(2,minmax(0,1fr));
  }
  .metric-value {font-size: 22px;}
}

@media(max-width:650px) {
  .tab-content {padding: 4px 7px 24px;}
  .metric-grid {grid-template-columns: 1fr;}
  .metric-grid.four {grid-template-columns: 1fr 1fr;}
  .page-heading h1 {font-size: 25px;}
  .analysis-panel {padding: 14px;}
}
"

# Application interface

ui <- navbarPage(
  title = tags$span(
    tags$span(class = "brand-mark"),
    "Actuarial Risk Analytics"
  ),
  windowTitle = "Actuarial Risk Analytics",
  header = tags$head(tags$style(HTML(css))),
  fluid = TRUE,
  
  # Premium Pricing Page
  
  tabPanel(
    "Premium Pricing",
    
    heading(
      "01 / Pricing",
      "Individual Insurance Risk",
      "Estimate annual frequency, severity and illustrative insurance premiums using fitted actuarial models."
    ),
    
    sidebarLayout(
      sidebarPanel(
        width = 3,
        
        h4("Policy Characteristics"),
        
        selectInput(
          "age", "Driver age (years)",
          c("18-24", "25-34", "35-44", "45-54",
            "55-64", "65-74", "75+")
        ),
        
        selectInput(
          "vehicle_age", "Vehicle age (years)",
          c("0-2", "3-5", "6-10", "11-20", "21+")
        ),
        
        selectInput(
          "power", "Vehicle power category",
          4:15, selected = 7
        ),
        
        selectInput(
          "density", "Population density (people/km²)",
          c("0-100", "101-500", "501-2000", "2001+")
        ),
        
        hr(),
        
        h4("Pricing Assumptions"),
        
        selectInput(
          "method", "Severity model",
          c("Combined", "Gamma", "Lognormal")
        ),
        
        sliderInput(
          "expenses", "Operating expenses (%)",
          0, 40, 20
        ),
        
        sliderInput(
          "margin", "Target profit margin (%)",
          0, 25, 10
        ),
        
        p(
          class = "footnote",
          "Expenses and margin are percentages of gross premium."
        )
      ),
      
      mainPanel(
        width = 9,
        
        div(
          class = "metric-grid",
          metric(
            "Annual Gross Premium", "premium",
            "Illustrative customer price", TRUE
          ),
          metric(
            "Annual Pure Premium", "pure_premium",
            "Expected claims cost only"
          ),
          metric(
            "Probability of a Claim", "claim_probability",
            "One-year negative binomial estimate"
          )
        ),
        
        div(
          class = "metric-grid",
          metric(
            "Expected Annual Claims", "frequency",
            "Claim count per insured year"
          ),
          metric(
            "Expected Claim Severity", "severity",
            "Conditional cost of a claim"
          ),
          metric(
            "Relative Annual Frequency", "relative_frequency",
            "Relative to training portfolio average"
          )
        ),
        
        panel(
          "Pricing Breakdown",
          subtitle = "Expected claims, operating expenses and target profit.",
          plotOutput("breakdown_plot", height = "175px")
        ),
        
        panel(
          "Compare Severity Models",
          subtitle = "Same policy characteristics and frequency model; different severity estimates.",
          plotOutput("premium_plot", height = "290px"),
          div(class = "table-wrap",
              tableOutput("comparison")),
          div(
            class = "download-row",
            downloadButton(
              "download_quote",
              "Download Pricing Comparison"
            )
          )
        ),
        
        p(
          class = "footnote",
          "Educational research using historical French automobile liability insurance data. Not a commercial insurance quote."
        )
      )
    )
  ),
  
  # Model Validation Page
  
  tabPanel(
    "Model Validation",
    
    heading(
      "02 / Validation",
      "Out-of-Sample Model Performance",
      "135,599 reserved policies | Calibration, probability fit and prediction error."
    ),
    
    div(
      class = "metric-grid four",
      
      metric(
        "Held-Out Policies", "validation_policies",
        "20% random policy split", TRUE
      ),
      
      metric(
        "Observed Claims", "validation_claims",
        "Frequency target"
      ),
      
      metric(
        "Observed Losses", "validation_losses",
        "Claims reported in EUR"
      ),
      
      metric(
        "Combined Model Bias", "validation_bias",
        "Aggregate prediction error"
      )
    ),
    
    fluidRow(
      column(
        6,
        panel(
          "Frequency Model Comparison",
          subtitle = "Lower negative log-likelihood is preferred.",
          div(
            class = "table-wrap",
            tableOutput("frequency_validation")
          ),
          downloadButton(
            "download_frequency",
            "Download Frequency Results"
          )
        )
      ),
      
      column(
        6,
        panel(
          "Pricing Model Comparison",
          subtitle = "Portfolio calibration and individual prediction errors.",
          div(
            class = "table-wrap",
            tableOutput("pricing_validation")
          ),
          downloadButton(
            "download_validation",
            "Download Pricing Results"
          )
        )
      )
    ),
    
    panel(
      "Risk Calibration by Predicted Decile",
      subtitle = "Observed versus predicted annual claims costs across ten risk groups.",
      plotOutput("calibration_plot", height = "370px"),
      div(
        class = "callout caution",
        "The combined model underestimated the highest-risk decile. Accurate aggregate predictions do not necessarily imply accurate individual or segment pricing."
      )
    ),
    
    panel(
      "Driver Age Calibration",
      subtitle = "Observed and predicted claims costs per insured year.",
      plotOutput("age_plot", height = "340px"),
      div(
        class = "table-wrap",
        tableOutput("age_validation")
      ),
      downloadButton(
        "download_age",
        "Download Age Group Results"
      )
    )
  ),
  
  # Portfolio Risk Page
  
  tabPanel(
    "Portfolio Risk",
    
    heading(
      "03 / Simulation",
      "Portfolio Risk and Reinsurance",
      "Simulate annual claims and investigate underwriting profitability and extreme financial losses."
    ),
    
    sidebarLayout(
      sidebarPanel(
        width = 3,
        
        h4("Simulation Assumptions"),
        
        selectInput(
          "sim_model", "Severity model",
          c("Combined", "Gamma", "Lognormal")
        ),
        
        sliderInput(
          "portfolio_n", "Insured drivers",
          1000, 10000, 10000, step = 1000
        ),
        
        selectInput(
          "sim_n", "Monte Carlo years",
          c(500, 1000, 2500, 5000),
          selected = 5000
        ),
        
        sliderInput(
          "retention", "Per-claim retention (EUR)",
          25000, 500000, 100000,
          step = 25000, sep = ","
        ),
        
        sliderInput(
          "sim_expense", "Operating expenses (%)",
          0, 40, 20
        ),
        
        sliderInput(
          "sim_margin", "Target profit margin (%)",
          0, 25, 10
        ),
        
        sliderInput(
          "reinsurance_load", "Reinsurance loading (%)",
          0, 50, 20
        ),
        
        numericInput(
          "sim_seed", "Random seed",
          2026, min = 1, max = 2147483646
        ),
        
        actionButton(
          "run_sim", "Run Simulation",
          class = "btn-primary",
          width = "100%"
        ),
        
        p(
          class = "footnote",
          "Changes take effect when Run Simulation is clicked. Initial results reproduce the saved research scenario."
        ),
        
        if (is.null(sim_inputs)) {
          div(
            class = "callout caution",
            "Generate simulation_inputs.rds to enable new simulations."
          )
        }
      ),
      
      mainPanel(
        width = 9,
        
        div(
          class = "scenario",
          textOutput("active_scenario")
        ),
        
        div(
          class = "metric-grid four",
          
          metric(
            "Expected Gross Loss", "gross_loss",
            "Simulated average", TRUE
          ),
          
          metric(
            "99% Gross VaR", "gross_var",
            "Annual loss threshold"
          ),
          
          metric(
            "99% Retained VaR", "retained_var",
            "Before reinsurance premium"
          ),
          
          metric(
            "Volatility Reduction", "volatility",
            "Reduction in loss standard deviation"
          )
        ),
        
        panel(
          "Annual Portfolio Loss Distribution",
          
          selectInput(
            "loss_type", "Distribution",
            c(
              "Without reinsurance" = "GrossLoss",
              "With reinsurance" = "RetainedLoss"
            ),
            width = "260px"
          ),
          
          plotOutput("loss_plot", height = "340px"),
          
          p(
            class = "muted",
            "Solid line: average loss. Dashed line: 99% Value at Risk."
          )
        ),
        
        panel(
          "Portfolio Risk Measures",
          subtitle = "Claims losses before operating expenses and reinsurance premiums.",
          div(
            class = "table-wrap",
            tableOutput("risk_table")
          )
        ),
        
        panel(
          "Underwriting Profitability",
          
          subtitle = "Reinsurance premiums are estimated using average transferred losses plus the selected loading.",
          
          plotOutput("profit_plot", height = "230px"),
          
          div(
            class = "table-wrap",
            tableOutput("profit_table")
          ),
          
          div(
            class = "download-row",
            downloadButton(
              "download_sims",
              "Download Simulation Results"
            )
          ),
          
          div(
            class = "callout caution",
            "Simulations assume independent policy claim counts and unlimited reinsurance above the selected per-claim retention. Results are not regulatory capital estimates or commercial reinsurance quotes."
          )
        )
      )
    )
  ),
  
  # Research Methodology Page
  
  tabPanel(
    "Methodology",
    
    heading(
      "04 / Research",
      "Research Methodology and Limitations",
      "Predictive Modeling of Automobile Insurance Claims: A Frequency-Severity Approach"
    ),
    
    fluidRow(
      column(
        8,
        
        panel(
          "Data and Research Design",
          
          p(
            "The French motor third-party liability datasets freMTPL2freq and freMTPL2sev were integrated by policy identifier. The project utilizes 677,991 policy records and 26,444 recorded claims."
          ),
          
          tags$ul(
            class = "method-list",
            
            tags$li(
              "Random policy-level training and testing split: 542,392 training policies and 135,599 reserved policies."
            ),
            
            tags$li(
              "Exposure adjusts claim predictions for insurance coverage duration."
            ),
            
            tags$li(
              "Driver age, vehicle age, vehicle power and population density are included in the predictive models."
            ),
            
            tags$li(
              "Bonus-malus was excluded because its measurement timing relative to observed claims was not established."
            )
          ),
          
          tags$a(
            href = "https://dutangc.github.io/CASdatasets/reference/freMTPL.html",
            target = "_blank",
            rel = "noopener noreferrer",
            "Original Dataset Documentation"
          )
        ),
        
        panel(
          "Mathematical Model Specification",
          
          h4("Frequency: Negative Binomial Regression"),
          
          p(
            "Expected claims = exposure × exp(linear predictor)."
          ),
          
          p(
            "Conditional variance = mean + mean² / theta."
          ),
          
          p(
            "The negative binomial model achieved the lowest held-out negative log-likelihood, while multivariate Poisson regression achieved slightly lower MAE and RMSE."
          ),
          
          h4("Severity: Competing Conditional Mean Models"),
          
          tags$ul(
            class = "method-list",
            
            tags$li(
              "Gamma regression with a logarithmic link function estimates conditional mean claim costs."
            ),
            
            tags$li(
              "Lognormal regression incorporates a variance correction when transforming log claim predictions into monetary means."
            ),
            
            tags$li(
              "The combined model estimates limited claim costs using Gamma regression with a €100,000 cap and incorporates a pooled excess-loss allowance."
            )
          ),
          
          h4("Premium Pricing"),
          
          p(
            "Annual pure premium = expected annual claim frequency × expected claim severity."
          ),
          
          p(
            "Gross premium = pure premium / (1 - expense ratio - target profit margin)."
          )
        ),
        
        panel(
          "Monte Carlo Simulation",
          
          p(
            "Independent negative binomial claim counts are generated for each policy profile in each simulated year."
          ),
          
          p(
            "Historical claim costs are sampled with replacement and scaled to the predicted conditional mean severity."
          ),
          
          p(
            "Retained losses are calculated by limiting individual claims to the selected reinsurance retention."
          ),
          
          p(
            "Value at Risk is calculated using empirical loss percentiles. Expected Shortfall at 99% represents the average loss among the worst 1% of simulated annual outcomes."
          )
        )
      ),
      
      column(
        4,
        
        panel(
          "Key Research Findings",
          
          tags$ul(
            class = "method-list",
            
            tags$li(
              "Negative binomial regression achieved the lowest held-out negative log-likelihood."
            ),
            
            tags$li(
              "The baseline pricing model achieved the smallest aggregate prediction bias: -0.31%."
            ),
            
            tags$li(
              "The combined pricing model achieved +0.66% aggregate prediction bias but underestimated the youngest age group's losses."
            ),
            
            tags$li(
              "Lognormal pricing underestimated aggregate claims costs by approximately 20.43%."
            ),
            
            tags$li(
              "Thirty extreme training claims generated excess losses accounting for approximately 17.78% of total training losses."
            )
          )
        ),
        
        panel(
          "Model Limitations",
          
          tags$ul(
            class = "method-list",
            
            tags$li(
              "Initial exploratory analysis used the full dataset before the training and testing split."
            ),
            
            tags$li(
              "The models have not been independently or temporally validated."
            ),
            
            tags$li(
              "Extreme financial losses are difficult to estimate because of limited tail observations."
            ),
            
            tags$li(
              "Both fitted unconditional severity distributions underestimate upper-tail quantiles."
            ),
            
            tags$li(
              "Residual overdispersion remains in the negative binomial model."
            ),
            
            tags$li(
              "Simulations do not account for correlated losses or unprecedented catastrophic events."
            ),
            
            tags$li(
              "The application is intended for actuarial research and education, not commercial underwriting."
            )
          )
        )
      )
    )
  )
)

# Portfolio risk functions

risk_summary <- function(label, loss) {
  
  worst <- head(
    sort(loss, decreasing = TRUE),
    ceiling(length(loss) * 0.01)
  )
  
  data.frame(
    Model = label,
    MeanLoss = mean(loss),
    StandardDeviation = sd(loss),
    VaR95 = unname(quantile(loss, 0.95)),
    VaR99 = unname(quantile(loss, 0.99)),
    ES99 = mean(worst)
  )
}

make_scenario <- function(
    losses, expected, model, n_driver,
    retention, expenses, margin,
    loading, seed, initial = FALSE) {
  
  gross_premium <- expected /
    (1 - expenses - margin)
  
  operating_expenses <- gross_premium * expenses
  
  ceded <- losses$GrossLoss -
    losses$RetainedLoss
  
  reinsurance_cost <- mean(ceded) *
    (1 + loading)
  
  profit_gross <- gross_premium -
    operating_expenses -
    losses$GrossLoss
  
  profit_retained <- gross_premium -
    operating_expenses -
    reinsurance_cost -
    losses$RetainedLoss
  
  list(
    losses = losses,
    expected = expected,
    model = model,
    n_driver = n_driver,
    retention = retention,
    expenses = expenses,
    margin = margin,
    loading = loading,
    seed = seed,
    initial = initial,
    gross_premium = gross_premium,
    reinsurance_cost = reinsurance_cost,
    
    risks = rbind(
      risk_summary(
        "Without reinsurance",
        losses$GrossLoss
      ),
      risk_summary(
        "With reinsurance",
        losses$RetainedLoss
      )
    ),
    
    profits = data.frame(
      Model = c(
        "Without reinsurance",
        "With reinsurance"
      ),
      
      ExpectedProfit = c(
        mean(profit_gross),
        mean(profit_retained)
      ),
      
      ProfitSD = c(
        sd(profit_gross),
        sd(profit_retained)
      ),
      
      ProbabilityOfLoss = c(
        mean(profit_gross < 0),
        mean(profit_retained < 0)
      )
    ),
    
    gross_profit = profit_gross,
    retained_profit = profit_retained
  )
}

# Server

server <- function(input, output, session) {
  
  # Individual policy pricing
  
  predictions <- reactive({
    
    driver <- data.frame(
      AgeGroup = input$age,
      VehicleAgeGroup = input$vehicle_age,
      VehPower = as.numeric(input$power),
      DensityGroup = input$density,
      Exposure = 1
    )
    
    frequency <- as.numeric(predict(
      models$frequency,
      newdata = driver,
      type = "response"
    ))
    
    gamma <- as.numeric(predict(
      models$gamma,
      newdata = driver,
      type = "response"
    ))
    
    lognormal <- as.numeric(exp(
      predict(models$lognormal, newdata = driver) +
        models$sigma^2 / 2
    ))
    
    combined <- as.numeric(predict(
      models$limited,
      newdata = driver,
      type = "response"
    )) + models$excess
    
    severity <- c(gamma, lognormal, combined)
    
    pure <- frequency * severity
    
    gross <- pure /
      (1 - input$expenses / 100 -
         input$margin / 100)
    
    data.frame(
      Model = c("Gamma", "Lognormal", "Combined"),
      Frequency = frequency,
      Severity = severity,
      PurePremium = pure,
      GrossPremium = gross
    )
  })
  
  chosen <- reactive({
    results <- predictions()
    
    results[
      results$Model == input$method,
      , drop = FALSE
    ]
  })
  
  output$premium <- renderText({
    money(chosen()$GrossPremium)
  })
  
  output$pure_premium <- renderText({
    money(chosen()$PurePremium)
  })
  
  output$frequency <- renderText({
    number(chosen()$Frequency, 4)
  })
  
  output$severity <- renderText({
    money(chosen()$Severity)
  })
  
  output$relative_frequency <- renderText({
    paste0(
      number(chosen()$Frequency / 0.0739515, 2),
      "×"
    )
  })
  
  output$claim_probability <- renderText({
    
    probability <- 1 - dnbinom(
      0,
      size = models$frequency$theta,
      mu = chosen()$Frequency
    )
    
    percent(100 * probability)
  })
  
  output$comparison <- renderTable({
    
    r <- predictions()
    
    data.frame(
      "Model" = r$Model,
      "Annual Frequency" = number(r$Frequency, 4),
      "Severity" = money(r$Severity),
      "Pure Premium" = money(r$PurePremium),
      "Gross Premium" = money(r$GrossPremium),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$premium_plot <- renderPlot({
    
    r <- predictions()
    
    r$Model <- factor(
      r$Model, levels = names(palette)
    )
    
    ggplot(r, aes(
      x = Model,
      y = GrossPremium,
      fill = Model
    )) +
      geom_col(width = 0.62) +
      geom_text(
        aes(label = money(GrossPremium, 0)),
        vjust = -0.5,
        size = 4,
        color = "#182C42"
      ) +
      scale_fill_manual(values = palette) +
      scale_y_continuous(
        labels = axis_money,
        expand = expansion(mult = c(0, 0.15))
      ) +
      labs(
        x = NULL,
        y = "Annual Gross Premium"
      ) +
      chart_theme() +
      theme(legend.position = "none")
    
  }, res = 100)
  
  output$breakdown_plot <- renderPlot({
    
    r <- chosen()
    
    pieces <- data.frame(
      Component = factor(
        c(
          "Expected Claims",
          "Expenses",
          "Target Profit"
        ),
        levels = c(
          "Expected Claims",
          "Expenses",
          "Target Profit"
        )
      ),
      
      Amount = c(
        r$PurePremium,
        r$GrossPremium * input$expenses / 100,
        r$GrossPremium * input$margin / 100
      )
    )
    
    ggplot(pieces, aes(
      x = "",
      y = Amount,
      fill = Component
    )) +
      geom_col(width = 0.48) +
      geom_text(
        aes(
          label = ifelse(
            Amount / sum(Amount) > 0.075,
            money(Amount, 0),
            ""
          )
        ),
        position = position_stack(vjust = 0.5),
        color = "white",
        fontface = "bold",
        size = 3.6
      ) +
      coord_flip() +
      scale_fill_manual(
        values = c(
          "Expected Claims" = "#365A82",
          "Expenses" = "#B9783F",
          "Target Profit" = "#0E807A"
        )
      ) +
      scale_y_continuous(labels = axis_money) +
      labs(x = NULL, y = NULL) +
      chart_theme() +
      theme(
        axis.text.y = element_blank(),
        axis.ticks = element_blank()
      )
    
  }, res = 100)
  
  output$download_quote <- downloadHandler(
    
    filename = function() {
      "insurance-pricing-comparison.csv"
    },
    
    content = function(file) {
      
      r <- predictions()
      
      write.csv(
        cbind(
          AgeGroup = input$age,
          VehicleAgeGroup = input$vehicle_age,
          VehPower = input$power,
          DensityGroup = input$density,
          ExpensePercent = input$expenses,
          MarginPercent = input$margin,
          r
        ),
        file,
        row.names = FALSE
      )
    }
  )
  
  # Model validation
  
  output$validation_policies <- renderText({
    number(sum(models$age_validation$Policies))
  })
  
  output$validation_claims <- renderText({
    number(models$frequency_validation$ActualClaims[1])
  })
  
  output$validation_losses <- renderText({
    money(models$pricing_validation$ActualLoss[1], 0)
  })
  
  output$validation_bias <- renderText({
    
    b <- models$pricing_validation$BiasPercent[
      models$pricing_validation$Model == "Combined"
    ]
    
    paste0(ifelse(b >= 0, "+", ""), percent(b))
  })
  
  output$frequency_validation <- renderTable({
    
    r <- models$frequency_validation
    
    data.frame(
      "Model" = r$Model,
      "Actual" = number(r$ActualClaims),
      "Predicted" = number(r$PredictedClaims, 1),
      "MAE" = number(r$MAE, 5),
      "RMSE" = number(r$RMSE, 5),
      "Neg. Log-Likelihood" =
        number(r$NegLogLikelihood, 1),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$pricing_validation <- renderTable({
    
    r <- models$pricing_validation
    
    data.frame(
      "Model" = r$Model,
      "Predicted Loss" = money(r$PredictedLoss, 0),
      "Bias" = percent(r$BiasPercent),
      "MAE" = money(r$MAE),
      "RMSE" = money(r$RMSE),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$calibration_plot <- renderPlot({
    
    ggplot(
      models$risk_validation,
      aes(x = RiskDecile)
    ) +
      geom_line(
        aes(y = ActualPremium, color = "Actual"),
        linewidth = 1.05
      ) +
      geom_point(
        aes(y = ActualPremium, color = "Actual"),
        size = 2.5
      ) +
      geom_line(
        aes(y = PredictedPremium, color = "Combined"),
        linewidth = 1.05
      ) +
      geom_line(
        aes(y = BaselinePremium, color = "Baseline"),
        linetype = "dashed",
        linewidth = 0.8
      ) +
      scale_color_manual(
        values = c(
          Actual = "#182C42",
          Combined = "#0E807A",
          Baseline = "#B9783F"
        )
      ) +
      scale_x_continuous(breaks = 1:10) +
      scale_y_continuous(labels = axis_money) +
      labs(
        x = "Predicted Risk Decile",
        y = "Annual Claims Cost per Insured Year"
      ) +
      chart_theme()
    
  }, res = 100)
  
  output$age_plot <- renderPlot({
    
    r <- models$age_validation
    
    age <- as.character(r$AgeGroup)
    
    long <- data.frame(
      
      Age = factor(
        rep(age, 4),
        levels = age
      ),
      
      Model = factor(
        rep(
          c("Actual", "Baseline", "Gamma", "Combined"),
          each = nrow(r)
        ),
        levels = c(
          "Actual", "Baseline", "Gamma", "Combined"
        )
      ),
      
      Premium = c(
        r$ActualPremium,
        r$BaselinePremium,
        r$GammaPremium,
        r$CombinedPremium
      )
    )
    
    ggplot(long, aes(
      x = Age, y = Premium, fill = Model
    )) +
      geom_col(position = "dodge", width = 0.78) +
      scale_fill_manual(
        values = c(
          Actual = "#182C42",
          Baseline = "#A8B6C3",
          Gamma = "#365A82",
          Combined = "#0E807A"
        )
      ) +
      scale_y_continuous(labels = axis_money) +
      labs(
        x = "Driver Age",
        y = "Annual Pure Premium"
      ) +
      chart_theme()
    
  }, res = 100)
  
  output$age_validation <- renderTable({
    
    r <- models$age_validation
    
    data.frame(
      "Age" = r$AgeGroup,
      "Policies" = number(r$Policies),
      "Actual" = money(r$ActualPremium),
      "Baseline" = money(r$BaselinePremium),
      "Gamma" = money(r$GammaPremium),
      "Combined" = money(r$CombinedPremium),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$download_frequency <- downloadHandler(
    
    filename = function() {
      "frequency-validation.csv"
    },
    
    content = function(file) {
      write.csv(
        models$frequency_validation,
        file,
        row.names = FALSE
      )
    }
  )
  
  output$download_validation <- downloadHandler(
    
    filename = function() {
      "pricing-validation.csv"
    },
    
    content = function(file) {
      write.csv(
        models$pricing_validation,
        file,
        row.names = FALSE
      )
    }
  )
  
  output$download_age <- downloadHandler(
    
    filename = function() {
      "age-validation.csv"
    },
    
    content = function(file) {
      write.csv(
        models$age_validation,
        file,
        row.names = FALSE
      )
    }
  )
  
  # Initialize saved portfolio simulation
  
  initial_expected <- if (!is.null(sim_inputs)) {
    
    sum(
      sim_inputs$frequency *
        sim_inputs$severity$Combined
    )
    
  } else {
    
    (
      mean(models$simulation$GrossLoss) +
        models$profit_summary$ExpectedProfit[1]
    ) * 0.70 / 0.80
  }
  
  scenario <- reactiveVal(
    
    make_scenario(
      models$simulation,
      initial_expected,
      "Combined",
      10000,
      100000,
      0.20,
      0.10,
      0.20,
      2026,
      initial = TRUE
    )
  )
  
  # Interactive Monte Carlo simulation
  
  observeEvent(input$run_sim, {
    
    if (is.null(sim_inputs)) {
      
      showNotification(
        "Generate simulation_inputs.rds first, then restart the app.",
        type = "error"
      )
      
      return()
    }
    
    n <- as.integer(input$portfolio_n)
    
    n_sim <- as.integer(input$sim_n)
    
    retention <- as.numeric(input$retention)
    
    method <- input$sim_model
    
    expense <- input$sim_expense / 100
    
    margin <- input$sim_margin / 100
    
    loading <- input$reinsurance_load / 100
    
    seed <- as.integer(input$sim_seed)
    
    if (is.na(seed) ||
        seed < 1 ||
        seed > 2147483646) {
      
      showNotification(
        "Choose a valid positive integer seed.",
        type = "error"
      )
      
      return()
    }
    
    set.seed(seed)
    
    pool_n <- length(sim_inputs$frequency)
    
    ids <- if (n == pool_n) {
      
      seq_len(pool_n)
      
    } else {
      
      sample.int(
        pool_n,
        n,
        replace = n > pool_n
      )
    }
    
    frequency <- sim_inputs$frequency[ids]
    
    severity <- sim_inputs$severity[[method]][ids]
    
    costs <- sim_inputs$claim_costs
    
    historical_mean <- mean(costs)
    
    losses <- data.frame(
      GrossLoss = numeric(n_sim),
      RetainedLoss = numeric(n_sim)
    )
    
    withProgress(
      
      message = "Simulating Annual Insurance Claims",
      
      value = 0,
      
      {
        
        for (i in seq_len(n_sim)) {
          
          counts <- rnbinom(
            n,
            size = sim_inputs$theta,
            mu = frequency
          )
          
          claim_ids <- rep(
            seq_len(n),
            times = counts
          )
          
          claim_losses <- sample(
            costs,
            length(claim_ids),
            replace = TRUE
          ) * severity[claim_ids] /
            historical_mean
          
          losses$GrossLoss[i] <- sum(claim_losses)
          
          losses$RetainedLoss[i] <- sum(
            pmin(claim_losses, retention)
          )
          
          if (
            i %% max(1, floor(n_sim / 40)) == 0 ||
            i == n_sim
          ) {
            
            setProgress(
              value = i / n_sim,
              detail = paste(
                number(i),
                "of",
                number(n_sim),
                "years"
              )
            )
          }
        }
      }
    )
    
    scenario(
      
      make_scenario(
        losses,
        sum(frequency * severity),
        method,
        n,
        retention,
        expense,
        margin,
        loading,
        seed
      )
    )
    
  }, ignoreInit = TRUE)
  
  output$active_scenario <- renderText({
    
    s <- scenario()
    
    paste(
      if (s$initial)
        "Saved Research Scenario"
      else
        "Active Custom Scenario",
      
      "|", s$model,
      "|", number(s$n_driver), "drivers",
      "|", number(nrow(s$losses)), "years",
      "|", money(s$retention, 0), "retention",
      "| Expenses:", percent(100 * s$expenses, 0),
      "| Margin:", percent(100 * s$margin, 0),
      "| Reinsurance Loading:",
      percent(100 * s$loading, 0),
      "| Seed:", s$seed
    )
  })
  
  output$gross_loss <- renderText({
    money(mean(scenario()$losses$GrossLoss), 0)
  })
  
  output$gross_var <- renderText({
    money(scenario()$risks$VaR99[1], 0)
  })
  
  output$retained_var <- renderText({
    money(scenario()$risks$VaR99[2], 0)
  })
  
  output$volatility <- renderText({
    
    r <- scenario()$risks$StandardDeviation
    
    if (r[1] > 0) {
      
      percent(100 * (1 - r[2] / r[1]), 1)
      
    } else {
      
      "N/A"
    }
  })
  
  output$loss_plot <- renderPlot({
    
    s <- scenario()
    
    loss <- s$losses[[input$loss_type]]
    
    ggplot(
      data.frame(Loss = loss),
      aes(x = Loss)
    ) +
      geom_histogram(
        bins = 60,
        fill = if (
          input$loss_type == "GrossLoss"
        ) "#365A82" else "#0E807A",
        color = "white",
        linewidth = 0.15
      ) +
      geom_vline(
        xintercept = mean(loss),
        color = "#182C42",
        linewidth = 1
      ) +
      geom_vline(
        xintercept = unname(quantile(loss, 0.99)),
        color = "#C66A43",
        linetype = "dashed",
        linewidth = 1
      ) +
      scale_x_continuous(
        labels = axis_millions
      ) +
      labs(
        x = "Annual Claims Loss",
        y = "Simulated Years"
      ) +
      chart_theme()
    
  }, res = 100)
  
  output$risk_table <- renderTable({
    
    r <- scenario()$risks
    
    data.frame(
      "Scenario" = r$Model,
      "Mean" = money(r$MeanLoss, 0),
      "SD" = money(r$StandardDeviation, 0),
      "VaR 95%" = money(r$VaR95, 0),
      "VaR 99%" = money(r$VaR99, 0),
      "ES 99%" = money(r$ES99, 0),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$profit_plot <- renderPlot({
    
    r <- scenario()$profits
    
    ggplot(r, aes(
      x = Model,
      y = ExpectedProfit,
      fill = Model
    )) +
      geom_col(width = 0.46) +
      geom_text(
        aes(label = money(ExpectedProfit, 0)),
        vjust = ifelse(
          r$ExpectedProfit >= 0,
          -0.5,
          1.4
        ),
        size = 4
      ) +
      scale_fill_manual(
        values = c(
          "Without reinsurance" = "#365A82",
          "With reinsurance" = "#0E807A"
        )
      ) +
      scale_y_continuous(
        labels = axis_money,
        expand = expansion(mult = c(0.15, 0.18))
      ) +
      labs(
        x = NULL,
        y = "Expected Underwriting Profit"
      ) +
      chart_theme() +
      theme(legend.position = "none")
    
  }, res = 100)
  
  output$profit_table <- renderTable({
    
    s <- scenario()
    
    r <- s$profits
    
    data.frame(
      "Scenario" = r$Model,
      "Gross Premium" = money(s$gross_premium, 0),
      "Reinsurance Cost" =
        money(c(0, s$reinsurance_cost), 0),
      "Expected Profit" = money(r$ExpectedProfit, 0),
      "Profit SD" = money(r$ProfitSD, 0),
      "Probability of Loss" =
        percent(100 * r$ProbabilityOfLoss),
      check.names = FALSE
    )
    
  }, striped = TRUE)
  
  output$download_sims <- downloadHandler(
    
    filename = function() {
      "portfolio-simulation.csv"
    },
    
    content = function(file) {
      
      s <- scenario()
      
      write.csv(
        
        cbind(
          Year = seq_len(nrow(s$losses)),
          s$losses,
          CededLoss = s$losses$GrossLoss -
            s$losses$RetainedLoss,
          GrossProfit = s$gross_profit,
          RetainedProfit = s$retained_profit,
          SeverityModel = s$model,
          Drivers = s$n_driver,
          Retention = s$retention,
          ExpenseRatio = s$expenses,
          TargetMargin = s$margin,
          ReinsuranceLoading = s$loading,
          Seed = s$seed
        ),
        
        file,
        
        row.names = FALSE
      )
    }
  )
}

shinyApp(ui = ui, server = server)