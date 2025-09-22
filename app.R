#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    http://shiny.rstudio.com/
#

# Check for and install required packages if they are not already installed
required_packages <- c("shiny", "leaflet", "DT", "readr", "geosphere")
missing_packages <- required_packages[!(required_packages %in% installed.packages()[, "Package"])]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, dependencies = TRUE)
}

# Load the required libraries
library(shiny)
library(leaflet)
library(DT)
library(readr)
library(geosphere)

# Define the user interface (UI)
ui <- navbarPage(
  "Interactive Place Mapper",
  
  # Tab 1: Data Upload and Preview
  tabPanel("Data",
    sidebarLayout(
      sidebarPanel(
        h4("Upload Your Data"),
        fileInput("file_upload", 
                  "Choose CSV File",
                  multiple = FALSE,
                  accept = c("text/csv",
                             "text/comma-separated-values,text/plain",
                             ".csv")),
        tags$hr(),
        helpText("Note: The CSV should contain at least three columns: one for a place name, one for latitude, and one for longitude.")
      ),
      mainPanel(
        h4("First 10 Rows of Data"),
        DTOutput("data_table")
      )
    )
  ),
  
  # Tab 2: Map and Variable Selection
  tabPanel("Map",
    sidebarLayout(
      sidebarPanel(
        h4("Select Columns"),
        uiOutput("column_selectors"),
        helpText("Select the columns corresponding to the place name, latitude, and longitude from your uploaded file."),
        tags$hr(),
        actionButton("plot_button", "Plot Locations", class = "btn-primary"),
        tags$hr(),
        h4("Distance between Markers"),
        helpText("Click on two markers to calculate the geodesic distance."),
        textOutput("distance_output")
      ),
      mainPanel(
        h4("Map of Places"),
        leafletOutput("map_plot")
      )
    )
  )
)

# Define the server logic
server <- function(input, output, session) {
  
  # Reactive expression to read the uploaded CSV file
  uploaded_data <- reactive({
    req(input$file_upload)
    
    # Read the file
    df <- tryCatch(
      {
        read_csv(input$file_upload$datapath)
      },
      error = function(e) {
        # Error handling for invalid file format
        showNotification(paste("Error reading file:", e$message), type = "error")
        return(NULL)
      }
    )
    return(df)
  })
  
  # Reactive values to store the coordinates of clicked markers
  clicked_markers <- reactiveValues(
    points = data.frame(lat = numeric(0), lon = numeric(0), place = character(0))
  )
  
  # Render the data table with the first 10 rows
  output$data_table <- renderDT({
    df <- uploaded_data()
    req(df)
    head(df, 10)
  })
  
  # Dynamically render the column selection dropdowns
  output$column_selectors <- renderUI({
    df <- uploaded_data()
    req(df)
    
    col_names <- names(df)
    
    list(
      selectInput("place_col", "Select Place Name Column", choices = col_names),
      selectInput("lat_col", "Select Latitude Column", choices = col_names),
      selectInput("lon_col", "Select Longitude Column", choices = col_names)
    )
  })
  
  # Reactive expression to filter the data for plotting
  plotting_data <- eventReactive(input$plot_button, {
    df <- uploaded_data()
    req(df)
    
    place_name_col <- input$place_col
    lat_col <- input$lat_col
    lon_col <- input$lon_col
    
    # Check if the selected columns exist in the dataframe
    if (is.null(df[[place_name_col]]) || is.null(df[[lat_col]]) || is.null(df[[lon_col]])) {
      showNotification("Please select valid columns for plotting.", type = "warning")
      return(NULL)
    }
    
    # Rename columns for easier access
    df_plot <- df %>%
      select(
        place = !!sym(place_name_col),
        lat = !!sym(lat_col),
        lon = !!sym(lon_col)
      ) %>%
      filter(!is.na(lat) & !is.na(lon) & !is.na(place))
      
    if (nrow(df_plot) == 0) {
      showNotification("No valid data points found for plotting. Please check your selected columns and data.", type = "warning")
      return(NULL)
    }
    
    return(df_plot)
  })
  
  # Render the leaflet map
  output$map_plot <- renderLeaflet({
    
    df <- plotting_data()
    req(df)
    
    # Create the base map
    m <- leaflet(df) %>%
      addTiles() %>%
      setView(lng = mean(df$lon), lat = mean(df$lat), zoom = 4)
      
    # Add markers with labels for tooltips
    m %>%
      addMarkers(
        lng = ~lon, 
        lat = ~lat,
        label = ~place,
        options = markerOptions(
          opacity = 0.8,
          riseOnHover = TRUE
        )
      )
  })
  
  # Observe marker clicks to store coordinates and calculate distance
  observeEvent(input$map_plot_marker_click, {
    
    # Get the clicked marker's data
    click_data <- input$map_plot_marker_click
    
    # Get the data point corresponding to the clicked marker
    df <- plotting_data()
    clicked_point <- df[df$lat == click_data$lat & df$lon == click_data$lng, ]
    
    if (nrow(clicked_markers$points) == 0) {
      # First click
      clicked_markers$points <- rbind(clicked_markers$points, clicked_point)
      output$distance_output <- renderText("First point selected. Click on a second point.")
      
      # Add a specific icon for the first clicked marker
      leafletProxy("map_plot") %>%
        addCircleMarkers(
          lng = clicked_point$lon,
          lat = clicked_point$lat,
          radius = 10,
          color = "red",
          fillOpacity = 0.8,
          layerId = "marker_1"
        )
      
    } else if (nrow(clicked_markers$points) == 1) {
      # Second click
      clicked_markers$points <- rbind(clicked_markers$points, clicked_point)
      
      # Get the coordinates
      p1 <- c(clicked_markers$points$lon[1], clicked_markers$points$lat[1])
      p2 <- c(clicked_markers$points$lon[2], clicked_markers$points$lat[2])
      
      # Calculate the distance using the Haversine formula (geodesic distance)
      distance <- distHaversine(p1, p2) / 1000 # Convert meters to kilometers
      
      # Update the distance output text
      output$distance_output <- renderText({
        paste0("The distance between ", 
               clicked_markers$points$place[1], 
               " and ", 
               clicked_markers$points$place[2], 
               " is ", 
               round(distance, 2), 
               " km.")
      })
      
      # Add a specific icon for the second clicked marker and a line
      leafletProxy("map_plot") %>%
        addCircleMarkers(
          lng = clicked_point$lon,
          lat = clicked_point$lat,
          radius = 10,
          color = "blue",
          fillOpacity = 0.8,
          layerId = "marker_2"
        ) %>%
        addPolylines(
          lng = c(p1[1], p2[1]),
          lat = c(p1[2], p2[2]),
          color = "black",
          weight = 3,
          layerId = "line"
        )
        
      # Clear the stored points after a short delay
      # This allows the user to see the result before the app resets for the next calculation
      Sys.sleep(3)
      clicked_markers$points <- data.frame(lat = numeric(0), lon = numeric(0), place = character(0))
      
      # Clear the temporary markers and line
      leafletProxy("map_plot") %>%
        removeShape(layerId = c("marker_1", "marker_2", "line"))
      
    }
    
  })
}

# Run the application
shinyApp(ui = ui, server = server)
