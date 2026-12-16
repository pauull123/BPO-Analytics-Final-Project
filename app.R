# dashboard/app.R — run from project root with: shiny::runApp("dashboard")
library(shiny); library(ggplot2); library(dplyr)
agent <- read.csv("data/processed/bpo_agent_performance_cleaned.csv", na.strings=c("","NA"))
industry <- read.csv("data/philippines_contact_center_employment_2004_2013.csv")
ui <- fluidPage(
 titlePanel("BPO Industry Statistical Analytics Dashboard"),
 sidebarLayout(
  sidebarPanel(selectInput("site","Site",c("All",sort(unique(agent$site)))),
               selectInput("shift","Shift",c("All",sort(unique(agent$shift))))),
  mainPanel(
   fluidRow(column(3,wellPanel(h4("Agent records"),textOutput("n"))),
            column(3,wellPanel(h4("Mean CSAT"),textOutput("csat"))),
            column(3,wellPanel(h4("Mean calls/hour"),textOutput("calls"))),
            column(3,wellPanel(h4("Mean AHT"),textOutput("aht")))),
   plotOutput("shift_plot"), plotOutput("scatter_plot"),
   h3("Historical Philippine contact-center employment (BSP, 2004–2013)"),
   plotOutput("industry_plot"),
   p("The agent-level and national employment datasets are separate and are not joined.")
  )
 )
)
server <- function(input,output,session){
 filtered <- reactive({
  x<-agent
  if(input$site!="All") x<-filter(x,site==input$site)
  if(input$shift!="All") x<-filter(x,shift==input$shift)
  x
 })
 output$n<-renderText(nrow(filtered()))
 output$csat<-renderText(round(mean(filtered()$csat,na.rm=TRUE),2))
 output$calls<-renderText(round(mean(filtered()$calls_per_hour,na.rm=TRUE),2))
 output$aht<-renderText(round(mean(filtered()$aht_min,na.rm=TRUE),2))
 output$shift_plot<-renderPlot(ggplot(filtered(),aes(shift,csat,fill=shift))+geom_boxplot(na.rm=TRUE)+theme_minimal()+labs(x="Shift",y="CSAT"))
 output$scatter_plot<-renderPlot(ggplot(filtered(),aes(aht_min,csat))+geom_point()+geom_smooth(method="lm",se=TRUE)+theme_minimal()+labs(x="AHT (minutes)",y="CSAT"))
 output$industry_plot<-renderPlot(ggplot(industry,aes(year,contact_center_employment))+geom_line()+geom_point()+theme_minimal()+labs(x="Year",y="Employment"))
}
shinyApp(ui,server)
