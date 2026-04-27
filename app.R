# ===============================
# AK CAPITAL VALUATION (FINAL FIXED)
# ===============================

library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(quantmod)
library(httr)
library(jsonlite)
library(forecast)
library(openxlsx)

options(download.file.method = "libcurl")
Sys.setenv(TZ = "UTC")

# ---------------- DEMO DATA ----------------
zse_demo <- data.frame(
  Company=rep(c("Delta","Econet","CBZ","Innscor"),each=5),
  Year=rep(2020:2024,4),
  Revenue=c(120,145,170,210,255,
            90,110,128,150,180,
            70,82,95,110,126,
            100,121,149,175,205),
  Cost=c(80,92,108,130,160,
         60,70,82,95,110,
         45,53,61,71,82,
         62,75,88,103,119)
)

# ---------------- UI ----------------
ui <- dashboardPage(
  dashboardHeader(title="AK Capital Valuation"),
  
  dashboardSidebar(
    selectInput("company","ZSE Company",choices=unique(zse_demo$Company)),
    selectInput("data_source","Data Source",
                choices=c("Manual Input","ZSE Demo","Stock Data")),
    textInput("symbol","Market Symbol","AAPL"),
    
    numericInput("revenue","Revenue",10000),
    numericInput("growth","Growth",0.10),
    numericInput("best","Best Case",0.15),
    numericInput("worst","Worst Case",0.05),
    numericInput("years","Years",5),
    numericInput("cost","Cost",3000),
    numericInput("discount","Discount Rate",0.10),
    numericInput("terminal_growth","Terminal Growth",0.03),
    numericInput("dividend","Dividend",2),
    numericInput("shares","Shares",1000000),
    numericInput("simulations","Monte Carlo Sims",500),
    numericInput("forecast_year","Forecast Until Year",2025),
    
    actionButton("run","Run Analysis"),
    actionButton("getStock","Live Market"),
    downloadButton("report","Download Report"),
    h3("AI-Powered Investment Decision Platform", style="color:gold;")
  ),

  dashboardBody(
    
    fluidRow(
      valueBoxOutput("npvBox"),
      valueBoxOutput("roiBox"),
      valueBoxOutput("riskBox")
    ),
    
    fluidRow(
      box(width=6,title="Revenue Forecast",plotOutput("revPlot")),
      box(width=6,title="Profit Trend",plotOutput("profitPlot"))
    ),
    
    fluidRow(
      box(width=6,title="Scenario Analysis",plotOutput("scenarioPlot")),
      box(width=6,title="Monte Carlo Risk",plotOutput("mcPlot"))
    ),
    
    fluidRow(
      box(width=6,title="ZSE Data",plotOutput("zsePlot")),
      box(width=6,title="Live Market",plotOutput("stockPlot"))
    ),
    
    fluidRow(
      box(width=6,title="Portfolio Frontier",plotOutput("frontierPlot")),
      box(width=6,title="Valuation Table",tableOutput("valuationTable"))
    ),
    
    fluidRow(
      box(width=12,title="ARIMA Forecast",plotOutput("forecastPlot"))
    ),
    
    fluidRow(
      box(width=12,title="AI Investment Insight",verbatimTextOutput("aiText"))
    )
  )
)

# ---------------- SERVER ----------------
server <- function(input,output,session){
  
  results <- eventReactive(input$run,{
    
    if(input$data_source=="ZSE Demo"){
      df <- subset(zse_demo,Company==input$company)
      revenue <- df$Revenue
      cost <- df$Cost
      years <- df$Year
      
    } else if(input$data_source=="Stock Data"){
      
      stock <- tryCatch({
        getSymbols(input$symbol,src="yahoo",
                   auto.assign=FALSE,from="2015-01-01")
      }, error=function(e) NULL)
      
      if(is.null(stock)){
        years <- 1:input$years
        revenue <- input$revenue*(1+input$growth)^years
        cost <- rep(input$cost,input$years)
      } else {
        prices <- na.omit(Cl(stock))
        revenue <- tail(as.numeric(prices),input$years)
        cost <- revenue*0.6
        years <- 1:length(revenue)
      }
      
    } else {
      years <- 1:input$years
      revenue <- input$revenue*(1+input$growth)^years
      cost <- rep(input$cost,input$years)
    }
    
    profit <- revenue - cost
    fcf <- profit
    
    terminal <- tail(fcf,1)*(1+input$terminal_growth)/
      (input$discount-input$terminal_growth)
    
    npv <- sum(fcf/(1+input$discount)^(1:length(fcf))) +
      terminal/(1+input$discount)^length(fcf)
    
    intrinsic_price <- npv/input$shares
    
    ddm_value <- (input$dividend*(1+input$growth))/
      (input$discount-input$growth)
    
    roi <- sum(profit)/sum(cost)*100
    
    sim <- replicate(input$simulations,{
      g <- rnorm(1,input$growth,0.05)
      sum(input$revenue*(1+g)^(1:input$years)-cost)
    })
    
    list(
      table=data.frame(Year=years,Revenue=revenue,Cost=cost,Profit=profit),
      npv=npv,
      roi=roi,
      sim=sim,
      prob=mean(sim>0)*100,
      intrinsic_price=intrinsic_price,
      ddm_value=ddm_value
    )
  })
  
  stockData <- eventReactive(input$getStock,{
    tryCatch(getSymbols(input$symbol,src="yahoo",auto.assign=FALSE),
             error=function(e) NULL)
  })
  
  # ✅ FIXED VALUE BOXES
  output$npvBox <- renderValueBox({
    shinydashboard::valueBox(
      value = round(results()$npv,2),
      subtitle = "DCF Value",
      icon = icon("chart-line"),
      color = "blue"
    )
  })
  
  output$roiBox <- renderValueBox({
    shinydashboard::valueBox(
      value = paste0(round(results()$roi,1),"%"),
      subtitle = "ROI",
      icon = icon("percent"),
      color = "green"
    )
  })
  
  output$riskBox <- renderValueBox({
    rec <- ifelse(results()$prob>70,"BUY",
                  ifelse(results()$prob>50,"HOLD","AVOID"))
    
    shinydashboard::valueBox(
      value = rec,
      subtitle = "Decision",
      icon = icon("balance-scale"),
      color = ifelse(rec=="BUY","green",
                     ifelse(rec=="HOLD","yellow","red"))
    )
  })
  
  # PLOTS
  output$revPlot <- renderPlot({
    ggplot(results()$table,aes(Year,Revenue))+
      geom_line()+geom_point()
  })
  
  output$profitPlot <- renderPlot({
    ggplot(results()$table,aes(Year,Profit))+
      geom_line(color="orange")+geom_point()
  })
  
  output$scenarioPlot <- renderPlot({
    y <- 1:input$years
    sc <- data.frame(
      Year=y,
      Base=input$revenue*(1+input$growth)^y,
      Best=input$revenue*(1+input$best)^y,
      Worst=input$revenue*(1+input$worst)^y
    )
    ggplot(sc,aes(Year))+
      geom_line(aes(y=Base))+
      geom_line(aes(y=Best),linetype=2)+
      geom_line(aes(y=Worst),linetype=3)
  })
  
  output$mcPlot <- renderPlot({
    hist(results()$sim,breaks=30,col="skyblue")
  })
  
  output$zsePlot <- renderPlot({
    sub <- subset(zse_demo,Company==input$company)
    ggplot(sub,aes(Year,Revenue))+
      geom_line()+geom_point()
  })
  
  output$stockPlot <- renderPlot({
    d <- stockData()
    if(is.null(d)){
      plot(1,type="n"); text(1,1,"No Market Data")
    } else plot(Cl(d))
  })
  
  output$frontierPlot <- renderPlot({
    risk <- c(6,9,12,7)
    ret <- c(11,16,19,13)
    plot(risk,ret,pch=19)
    text(risk,ret,c("Delta","Econet","CBZ","Innscor"),pos=4)
  })
  
  output$forecastPlot <- renderPlot({
    df <- results()$table
    h <- input$forecast_year - max(df$Year)
    if(h<=0) h <- 5
    fit <- auto.arima(ts(df$Revenue))
    plot(forecast(fit,h=h))
  })
  
  output$valuationTable <- renderTable({
    data.frame(
      Metric=c("DCF","Intrinsic Price","DDM"),
      Value=round(c(
        results()$npv,
        results()$intrinsic_price,
        results()$ddm_value
      ),2)
    )
  })
  
  # SMART AI (NO INTERNET NEEDED)
  output$aiText <- renderText({
    rec <- ifelse(results()$prob>70,"BUY",
                  ifelse(results()$prob>50,"HOLD","AVOID"))
    
    paste(
      "Recommendation:",rec,
      "\nNPV:",round(results()$npv,2),
      "\nROI:",round(results()$roi,2),"%",
      "\nProbability:",round(results()$prob,2),"%",
      "\nInsight:",
      if(rec=="BUY") "Strong growth potential and undervaluation.",
      if(rec=="HOLD") "Moderate returns with some uncertainty.",
      if(rec=="AVOID") "High risk and weak expected returns."
    )
  })
  
  output$report <- downloadHandler(
    filename=function(){"valuation.xlsx"},
    content=function(file){
      wb <- createWorkbook()
      addWorksheet(wb,"Data")
      writeData(wb,"Data",results()$table)
      saveWorkbook(wb,file,overwrite=TRUE)
    }
  )
}

shinyApp(ui,server)