library(shiny)
library(bslib)
library(colourpicker)
library(ggplot2)
library(here)
library(dplyr)

city_temp <- read.csv(here::here("canada-daily-temp", "avg-temp-canada.csv"))
city_temp$Date.string <- as.Date(city_temp$Date.string)

# define UI for application that creates a plot of daily temperatures in the specified city for the given date range
# and allows user to choose a color

# uses layout from bslib within shiny
ui <- page_sidebar(

    # application title
    title = "Daily temperatures in your chosen Canadian city",

    sidebar = sidebar(
      bg = "white",
      # adding accordion sidebar that can be closed to view graph full screen
      accordion(
        open = TRUE,
        accordion_panel(
          # first nested accordion panel to choose city
          title = "City",
          varSelectInput("cityInput", # cityInput used in ggplot and table
                         label = NULL, # no label since accordion panel has label
                         city_temp[,-1]) # choose any column (any city) except for Date.string
          ),
        accordion_panel(
          title = "Date range",
          # second nested panel to choose date range
          sliderInput("dateInput", label = NULL, # dateInput used in ggplot
                      min = as.Date("2015-01-01", "%Y-%m-%d"), max = as.Date("2026-11-26", "%Y-%m-%d"),
                      # setting min and max values for date range to range of dataset
                      
                      value = as.Date(c("2026-01-01", "2026-11-01")), # default date range is 2026
                      timeFormat = "%Y-%m-%d") # formatted in year - month - day format
          ),
        accordion_panel(
          # third nested panel to choose line color of graph
          title = "Line Color",
          colourInput("line_colour", # choose line colour from square selector, used in ggplot
                      label = NULL,
                      value = "skyblue"
                      )
        ),
        accordion_panel(
          # fourth nested panel to choose a magic date to see the temperature for
          title = "Magic Date (YEAR-MONTH-DAY)", # specifies needed input format
          textInput("magicdate", # input magicdate used in table
                    label = NULL,
                    value = "2026-01-01")
          
        )
      )
    ),
    
    "Choose your city, date range, and line color to see a plot of average daily temperatures! 
    As a bonus, choose a Magic Date to see the temperature that day in your city of choice",
    
    card(
      textOutput("titleString"), # string output with city name
      plotOutput("tempPlot") # outputs line plot of temperature
    ),
    
    tableOutput("tempTable") # outputs temperature on chosen Magic Date
    
)

# Define server logic required to add a string with the city name, output a plot, and output a table
server <- function(input, output) {
  output$titleString <- renderText({ #input for text is chosen city
    input$cityInput 
  })

  output$tempPlot <- renderPlot({
    ggplot(city_temp, aes(x = Date.string, y = !!input$cityInput)) + # y is input city average daily temperatures
    geom_line(colour = input$line_colour, # geom_line using color input
              size = 1) + # line thickness
    labs(x = "Date", # set x and y acis labels
         y = "Average daily temperature (\u00B0C)") + # degree sign code
    scale_x_date(date_labels = "%m-%Y", # date labels using month - year format
                 limits = c(input$dateInput[1], input$dateInput[2])) + # sets limit of x-axis dates
    theme_bw() +
    theme(
      text=element_text(size=18) # sets all text sizes
    )
  })
  
  output$tempTable <- renderTable({ # creates a table with the chosen Magic Date and 
    #the temperature that day in the same city as plot
    city_temp |>
      filter(Date.string == as.Date(input$magicdate)) |> # filters for chosen date
      select(input$cityInput) |> # selects only column for chosen city
      mutate("Date" = input$magicdate, # adds column with date of chosen magic date before city
             .before = input$cityInput)
  },
  align = "l") # left aligns columns
  

}

# Run the application 
shinyApp(ui = ui, server = server)
