# BBC app output
# Combining forest cover story and dumbbell plot
# Date: 2.11.22

# Libraries
library (shiny)
library (shinydashboard)
library (png)


# Define UI ----
ui <- fluidPage(
  titlePanel("BBC News : Environment"),
  sidebarLayout(position = "right",
                sidebarPanel(strong("References"),
                             br(),
                             br(),
                             p("1)  Amazon Forest code (2018) The Nature Conservancy.  Available", a(href= "https://www.nature.org/en-us/about-us/where-we-work/latin-america/brazil/stories-in-brazil/brazils-forest-code/.", "here.")),
                             p("2)  Cao, S. (2008) Why large-scale afforestation efforts in China have failed to solve the desertification problem. Environmental Science & amp; Technology, 42(6), pp. 1826–1831."),
                             p("3)  World Bank (2017) China: Afforestation project in Shandong improves environment and Farmers' incomes. World Bank Group. Available", a(href = "https://www.worldbank.org/en/results/2017/07/26/china-afforestation-project-in-shandong-improves-environment-and-farmers-incomes.", "here.")),
                             p("4)  CNBC (2022) Deforestation in Brazilian Amazon hits tragic record in 2022. CNBC. Available " , a(href= "https://www.cnbc.com/2022/07/13/deforestation-in-brazilian-amazon-hits-tragic-record-in-2022.html#:~:text=%E2%80%9CThe%20standing%20forest%20has%20no,relative%20to%20other%20Amazon%20regions", "here.")),
                             p("5)  Di Sacco, A. et al. (2021) Ten golden rules for reforestation to optimize carbon sequestration, Biodiversity Recovery and Livelihood Benefits. Global Change Biology, 27(7), pp. 1328–1348."),
                             p("6)  Malhi, Y. et al. (2008) Climate change, deforestation, and the fate of the Amazon, Science, 319(5860), pp. 169–172."),
                             p("7)  Rannard, G. (2022) Amazon deforestation: Record high destruction of trees in January, BBC News. BBC. Available", a(href= "https://www.bbc.co.uk/news/science-environment-60333422", "here.")),
                             p("8)  Staal, A. et al. (2020) Feedback between drought and deforestation in the Amazon, Environmental Research Letters, 15(4)."),
                             p("9)  Werth, D. and Avissar, R. (2002) The local and global effects of Amazon deforestation. Journal of Geophysical Research, 107(20).")),
                mainPanel(strong("Stories"),
                          h2("Brazil and China top list of countries with most dramatic forest cover change in the last three decades.

"),
                          h4(strong("Brazil has had the highest losses of forest area out of any country since 1992, according to a new analysis by the Food and Agriculture Organization.")),
                          h5("The latest analysis reveals the change in forest cover from 1992 to 2020, with Brazil having lost the largest area of forest out of any country globally."),
                          h5(tags$div(
                            HTML(paste("Since 1992, Brazil has experienced a net loss of ", strong("847,000 km"), tags$sup(2), sep = "", " of forest area, more than 3 times the amount of the second most deforested country, the Democratic Republic of the Congo.")), )),
                          h5(tags$div(
                            HTML(paste("Approximately", strong(" 62% of the Amazon Rainforest "), "lies within Brazil, which has been subjected to", strong("severe deforestation"), "in the last few decades", tags$sup(6), sep = " ", ".")), )),
                          br(),
                          img(src = "final_forest_plot.png", height = 650, width = 540),
                          br(),
                          br(),
                          h5(tags$div(
                            HTML(paste("Clearance of the Brazilian Amazon can be attributed to the development of " , strong("cattle ranching"), ", expansion of " , strong("soybean production"),", and " , strong("illegal timber "), " transactions", tags$sup(4,6), sep = "")), ".")),
                          h5(tags$div(
                            HTML(paste("This is problematic because the Amazon Rainforest hosts a tremendous range of biodiversity, including a ", strong("quarter"), " of all terrestrial species and over" , strong(" 15,000"), " species of trees", tags$sup(5,6), sep = "")), ".")),
                          h5("Moreover, forests offer economic sustainability by providing spaces for" , strong("recreational use"), ", extraction of ", strong("natural resources"), "and other amenities."),
                          h5("Preserving the integrity of the Amazon is crucial to humanity's plight against climate change."),
                          h5(tags$div(
                            HTML(paste("Forests offset anthropogenic emissions by acting as ", strong("reservoirs for carbon"), " and maintain the hydrologic balance of ecosystems by acting as a ", strong("buffer")," during drought periods", tags$sup(5,7,8), sep = "")), ".")),
                          h5(tags$div(
                            HTML(paste("Losses of" , strong(" old-growth, natural forest"), " are especially detrimental because they possess high resilience to fire and drought and host rare or endemic species, which cannot be conveniently replaced by reforestation efforts ", tags$sup(5), sep = "")), ".")),
                          hr(),
                          h5("Deforestation rates in the Brazilian Amazon have varied annually."),
                          h5(tags$div(
                            HTML(paste("The rate of deforestation was notably higher between 1988 to 2006, averaging 18,000 km2 year-1 while dropping to 11,000 km2 year-1 in 2007 due to" , strong(" government intervention"), " and decreases in", strong(" soy price"), tags$sup(6), sep = "")), ".")),
                            #HTML(paste("The rate of deforestation was notably higher between 1988 to 2006, averaging 18,000 km ", tags$sup(2), sep = "")), HTML(paste("year", tag$sup(-1), sep = "")), HTML(paste(", while dropping to 11,000 km", tag$sup(2), sep = "")), HTML(paste("year",tag$sup(-1), sep = "")), HTML(paste("in 2007 due to government intervention and decreases in soy price ", tag$sup(6), sep = "")),".")),
                          h5(tags$div(
                            HTML(paste("In 2010, Brazil implemented a government system called the" , strong(" Cadastro Ambiental Rural (CAR)"), " to register rural properties in the Amazon in efforts to prevent illegal farming practices ", tags$sup(1), sep = "")), ".")),
                          h5("However, preventative measures and restoration programs have not been able to slow the rate of deforestation."),
                          h5(tags$div(
                            HTML(paste("Under President Jair Bolsonaro of Brazil, more forest has been destroyed from January to June 2022 in the Brazilian Amazon than" , strong(" any six-month period in the last seven years"), tags$sup(4), sep = "")), ".")),
                          h5(tags$div(
                            HTML(paste("Although President Bolsonaro assured world leaders that the Brazil government would take initiative to address the issue of deforestation at the ", strong("COP26 summit"), " in Glasgow, legal protections for forest exploitation have eroded since taking office in 2019 ", tags$sup(7), sep = "")), ".")),
                          h5("This analysis of forest cover change reveals that despite the ", strong("change in political tone"), " of the Brazilian government, a lot of " , strong("progress needs to be made to protect the integrity of the Amazon rainforest.")),
                          hr(),
                          h5("Only " , strong("four countries"), " have improved forest cover by over 50,000 km2 from 1992-2020, with a majority of countries experiencing declines in forest area."),
                          h5("China has had the most dramatic change in forest cover since 1992, experiencing an addition of " , strong("588,000 km2"), " of forested area."),
                          h5(tags$div(
                            HTML(paste("Historically, natural forests in China have been ", strong("overexploited"), " for their resources and negatively impacted due to livestock overgrazing ", tags$sup(2), sep = "")), ".")),
                          h5(tags$div(
                            HTML(paste("In the 1970s, the Chinese government recognized that the degradation of natural forests was problematic due to the" , strong(" desertification"), " of land where they were absent ", tags$sup(2), sep = "")), ".")),
                          h5(tags$div(
                            HTML(paste("Projects such as the ", strong("Shandong Ecological Afforestation Project (2015-2016)"), " have targeted their primary focus to increasing forest cover, which has improved ", strong(" biodiversity"),", reduced ", strong("soil"), " and" , strong(" wind erosion"), ", and generated commercial value by providing ", strong("employment")," for local communities ", tags$sup(3), sep = "")), ".")),
                          h5("Afforestation initiatives that the Chinese government has undertaken have set the precedent for establishing the importance of maintaining ", strong("ecological balance")," and its effects on the ", strong("environment")," and the" , strong(" economy"), " as a whole."),
                          hr(),
                          )))


# Define server logic ----
server <- function(input, output) {
  
}

# Run the app ----
shinyApp(ui = ui, server = server)


