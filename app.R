library(shiny)
library(argonR)
library(argonDash)
library(leaflet)
library(waiter)
library(purrr)
library(bslib)
source("global.R")
# ------------------------------------------------
# UI
# ------------------------------------------------
ui <- argonDashPage(
 title = "Busoga Project",
  sidebar = argonDashSidebar(
    size = "md",background = "default",
    vertical = FALSE,skin = "light",
    id="my_sidebar",
    brand_logo = "Busoga Project logo.png"
    # argonSidebarMenu(
    #   argonSidebarItem(
    #     tabName = "DataCollection",
    #     icon = icon("map-location-dot"),
    #     "Data Collection"
    #   ),
    #   argonSidebarItem(
    #     tabName = "HistoricalData",
    #     icon = icon("map"),
    #     "Historical Data"
    #   )
    #   )
  ),
  body = argonDashBody(
    useWaiter(),
    
    waiterShowOnLoad(html = tags$div(
      tags$h1("Busoga Project Dashboard",style="color:white; font-size: 3.2rem !important;  font-weight: bold !important;")
      ,spin_flower(),tags$div("Loading...")),color = "#172b4d"),
    autoWaiter(html =spin_loaders(39,color = "#172b4d"),fadeout = TRUE,color = "white" ),
    
    tags$head(
      tags$style(HTML("
        /* custom CSS to align tabs horizontally */
        .flex-column {
    flex-direction: row !important;
                    }              
                      "))
      ),
      # argonTabItems(
      #                     argonTabItem(tabName = "DataCollection",
argonCard(width = 12,shadow = TRUE,status = 'default',
                                   argonRow(
                                     argonColumn(width = 12,
                                         
                                         # Toggle between maps
                                         radioButtons(
                                           inputId = "map_choice",
                                           label = "Select Map Level:",
                                           choices = c("Village" = "village", "Subcounty/Parish" = "subcounty"),
                                           inline = TRUE
                                         )
                                      )
                                     ),
                                     argonRow(
                                       argonColumn(width = 12,
                                                   
                                                   
                                         # Show Village map only when choice = village
                                         conditionalPanel(
                                           condition = "input.map_choice == 'village' ",
                                           leafletOutput("village_map", height = "600px")
                                         ),

                                         # Show Subcounty/Parish map only when choice = subcounty
                                         conditionalPanel(
                                           condition = "input.map_choice == 'subcounty'",
                                           leafletOutput("subcounty_paris_level_map", height = "600px")
                                         )
                                      )
                                     )
                                 
                                    
                          )
                         
  )
    
)
ui <- secure_app(# customizations for login page
  tags_top = tags$div(
    h1("Welcome", style = "text-align:center; color:#2c3e50;"),
  ),
  
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly",
    base_font = font_google("Poppins")
  ),ui)   
    

# ------------------------------------------------
# Server
# ------------------------------------------------
server <- function(input, output, session) {
  
   # check_credentials returns a function to authenticate users
  res_auth <- secure_server(
    check_credentials = check_credentials(credentials)
  )
  #hide the loading page 
  waiter_hide()
  
  
  output$subcounty_paris_level_map <- renderLeaflet({
    
      subcounty_paris_level
    
  })
  output$village_map <- renderLeaflet({

      village_level

  })
  
}

# ------------------------------------------------
# Run App
# ------------------------------------------------
shinyApp(ui, server)