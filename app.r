###2024 MSA occupation breakdown
 
library(shiny)
library(leaflet)
library(dplyr)
library(sf)
library(bslib)
library(shinyWidgets)
library(plotly)

# html tag: nothing
# period: class
# #: output id/input  id

r_shiny_bls_data <- readRDS("r_shiny_bls_data.rds")
occupations_major <- unique(r_shiny_bls_data$OCC_TITLE[r_shiny_bls_data$OCC_GROUP == 'major'])

ui <- page_fluid(

  tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "styles.css")
  ),

  sidebarLayout(
    fluidRow(
      column(width=12, class = 'card-col',
      leafletOutput(outputId = "map")),
    ),
    
    #side panel
    absolutePanel(   
      class = "myPanel",
      fixed = TRUE,
      draggable = TRUE, top = 14, left = 62, right = 'auto', bottom = "auto",
      width = 330, height = 500,
      
      h3("Employment per 1,000, by MSA"),
      h5("Employment per 1,000 jobs is a ratio showing how many people in each occupation/occupation group work per 1,000 total jobs in the same metropolitican statistical area."),
      

      selectInput(
        inputId = "metric",
        label = "Select Occupation Group:",
        choices = c(setNames(unlist(occupations_major), unlist(occupations_major)))
      ),
      

      
      h4(textOutput("dynamic_h4")),
      
      plotlyOutput(outputId = "chart", height = "250px", width = "80%"),
      verbatimTextOutput("result"),
      verbatimTextOutput("click_info")),
  )
)

# --- SERVER LOGIC ---
server <- function(input, output, session) {
  
  #base layer
  base_map <- paste0(switch(
    'CartoDB.Positron',
    'CartoDB'="https://basemaps.cartocdn.com/rastertiles/voyager/{z}/{x}/{y}.png",
    'CartoDB.Positron'="https://basemaps.cartocdn.com/rastertiles/light_all/{z}/{x}/{y}.png")
    ,'?key=cb1_30r9_1_53870c6197c8ba2546c66893')
  
  #base map - what is rendered
  output$map <- renderLeaflet({
    
    leaflet(r_shiny_bls_data) %>%
      addTiles(
        urlTemplate = base_map,
        attribution = paste(
          '&copy; <a href="https://carto.com/attributions">CARTO</a>,',
          '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors'
        )) %>%
      setView(lng = -105, lat = 39.7, zoom = 4) 
    
  })
  
  
  #Drop down input 
  
  observe({
    selected_metric <- r_shiny_bls_data %>%
      filter(OCC_TITLE == input$metric) %>%
      st_drop_geometry() %>%
      select(JOBS_1000) %>%
      unlist() %>%
      as.numeric()
      
      occupation <- input$metric
      
    #Define color palette

    pal <- colorNumeric(
      palette = 'GnBu',
      reverse = FALSE,
      domain = selected_metric
    )
    
    #Build interactive dynamic labels
    labels <-
      if (occupation == ''){
        'LABELS'
      } else {
        sprintf(
          "<strong>%s</strong><br/>%s: %s employed per 1,000 jobs",
          r_shiny_bls_data$AREA_TITLE[r_shiny_bls_data$OCC_TITLE == occupation],
          occupation,
          round(selected_metric, 2)) %>%
          lapply(htmltools::HTML)}
    
    
    #Update the existing map instance using proxy
    leafletProxy("map",
                 data =  r_shiny_bls_data %>%
                   filter(OCC_TITLE == occupation)) %>%
      clearShapes() %>%  # Clear older polygons before drawing new colors
      clearControls() %>% # Clear older legends
      addPolygons(
        fillColor = ~pal(selected_metric),
        weight = .3,
        opacity = .5,
        color = "gray",
        dashArray = "",
        fillOpacity = .8,
        
        highlightOptions = highlightOptions(
          weight = 1.3,
          opacity = 1,
          color = "gray",
          dashArray = "",
          fillOpacity = .8,
          bringToFront = TRUE
        ),
        layerId = ~GEOID,
        label = labels,
        labelOptions = labelOptions(
          style = list( "font-family" = "Franklin Gothic", "font-weight" = "normal", padding = "3px 8px"),
          textsize = "15px",
          direction = "auto"
        )
      ) %>%
      addLegend(
        pal = pal,
        values = ~selected_metric %>% na.omit(),
        opacity = 0.7,
        title = input$metric,
        position = "bottomright",
      )})
  
  
  ####PLOTLY MAP
  observeEvent(list(input$map_shape_click, input$metric), {
    # 
    click <- input$map_shape_click
    clicked_polygon_geoid = click$id %||% '35620'

    #find the occupation code
    code <- r_shiny_bls_data %>%
      st_drop_geometry() %>%
      filter(OCC_TITLE == input$metric) %>%
      select(OCC_CODE) %>%
      unique() %>%
      substr(1, 3)
    
    r_shiny_bls_data_plot <-
      r_shiny_bls_data %>%
      st_drop_geometry() %>%
      filter(GEOID == clicked_polygon_geoid) %>%
      filter(OCC_GROUP == 'detailed') %>%
      filter(grepl(code, OCC_CODE)) %>%
      arrange(TOT_EMP)
    
    ###FIX THIS
      
    pal_func <- colorRampPalette(c("#072A5F", "#DAE8F6"))(nrow(r_shiny_bls_data_plot))
    r_shiny_bls_data_plot$color <- pal_func
    print(r_shiny_bls_data_plot)
    
  output$chart <- renderPlotly({
    
    plotly_empty()
    
    plot_ly(data = r_shiny_bls_data_plot, 
            labels = ~OCC_TITLE,
            values = ~TOT_EMP, 
            #texttemplate='%{percent:.1%}',
            texttemplate='%{percent}', #without hovering
            hovertemplate=~color,
            hole=.4,
            type = 'pie',
            marker = list(colors = ~color,
                          line = list(color = "#FFFFFF, width = 2")),
            textposition='inside',
            showlegend=FALSE,
            insidetextorientation = 'radial') 
    # 

  })
  
  output$dynamic_h4 <- renderText({
    area_name <- r_shiny_bls_data_plot$AREA_TITLE[1]
  })
  
  
  })
  }
  

shinyApp(ui = ui, server = server)




