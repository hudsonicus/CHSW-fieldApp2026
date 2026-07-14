##==================== Shiny App for Chimney swifts ============================
#======================= Camille B?gin Marchand ================================
# First version created May 31st 2022 ==========================================
# Version 2024

# install packages if needed

list.of.packages <- c("sf", "dplyr", "readxl", "ggplot2", "plotly", "scales", "shiny", "leaflet")
new.packages <- list.of.packages[!(list.of.packages %in% installed.packages()[,"Package"])]
if(length(new.packages)) install.packages(new.packages)

# packages
library(sf)
library(dplyr)
library(readxl)
library(ggplot2)
library(plotly)
library(scales)
library(shiny)
library(leaflet)
library(lubridate)
library(shiny)
library(conflicted)
library(readr)

# clear working environment to release memory
rm(list = ls())

tags <- c(328:334, 342:359, 467:476)

app.file <- readRDS("app.file.rds")
#app.file <- readRDS("C:/Users/BeginMarchandC/OneDrive - EC-EC/4_Martinets/Nidification en milieu naturel/Motus/field_app_2026/app.file.rds")
stations_shp <- st_read("station_shp.shp")
#stations_shp <- st_read("C:/Users/BeginMarchandC/OneDrive - EC-EC/4_Martinets/Nidification en milieu naturel/Motus/field_app_2026/station_shp.shp")
stations_shp$bearing <- ifelse(is.na(stations_shp$bearing), "omni", stations_shp$bearing)
# create a vector for dates and tags ID
dates <- sort(unique(as.Date(app.file$time - (4*3600), origin = "1970-01-01")))
#tags <- sort(unique(app.file$mfgID))

# receivers' deployment ID for project 195
#recvDeps <- readRDS("recvDeployID2024.rds")

# create receivers table
recv.table <- app.file %>%
  #dplyr::filter(recvDeployID %in% recvDeps) %>%
  select(name, latitude, longitude) %>%
  distinct()

# time series (might not be necessary - keeping them for now)
app.file$time_EDT <- app.file$time - (4*3600)
app.file$date<- as.Date(as_datetime(app.file$time_EDT))
app.file$hour <- format(plyr::round_any(as_datetime(app.file$time_EDT), 3600), "%b-%d %H:%M")
#app.file$sixhours <- as.POSIXct(format(plyr::round_any(as_datetime(app.file$time_EDT), 3600*6), "%Y-%m-%d %H:%M"), tz = "UTC")
app.file$onehour <- as.POSIXct(format(plyr::round_any(app.file$time_EDT, 3600), "%Y-%m-%d %H:%M"), tz = "UTC")
#app.file$week <- week(app.file$date)
#app.file$month <- month(app.file$date, label=T)



# bearings
app.file$bearing <- ifelse(is.na(as.numeric(app.file$bearing)), "omni", as.character(round(as.numeric(app.file$bearing))))
bearings <- unique(app.file$bearing)
app.file$recv_ant <- paste0(app.file$name, "_", app.file$bearing)

# summarize data by daily observation for mapping
app.file.daily <- app.file %>% # limit false detections at fixed stations but keep all detections for local stations
  group_by(mfgID, name, latitude, longitude, bearing, date) %>%
  summarise(hits = as.numeric(n()),
            #runs = (length(unique(runID))),
            sig = ((mean(sig))),
            #runLen = (mean(runLen))
            ) %>%
  arrange(date)

# for radio buttons in shiny app (heat map)
choices1 <- names(app.file.daily[7:8])
# should be: "hits"   "runs"   "sig"#not anymore   "runLen"




# summarize local data (6 hr) for bar plots
app.file.summary <- app.file %>%
  #dplyr::filter(recvDeployID %in% recvDeps) %>%
  group_by(mfgID, onehour, name, bearing) %>%
  #group_by(mfgID, onehour, recvDeployName, ant) %>%
  summarise(hits = n(),
            #runs = length(unique(runID)),
            #meanRunLen = mean(runLen),
            sig = mean(sig)
            )

# select input for barplot
choices2 <- names(app.file.summary[5:6])
# shold be: "hits"       "runs"       "meanRunLen"

##### BUILD SHINY APPP ####

ui <- fluidPage(
  shiny::tags$h1("Natural habitat of the Chimney swift"),
  #shiny::tags$h5("run lengths <= 8 omitted except for the project's stations"),
  sidebarLayout(
    sidebarPanel(
      shiny::tags$h3("Field season 2026"),
      selectInput(inputId = "id", "Motus Tag ID",
                                          choices = tags),
      # uiOutput("dateUI"),
     # textOutput("last_detection"),
      dateRangeInput(inputId="date1", label="Specific period to analyze for heatmap", min=min(dates),
                           max=max(dates)),
      uiOutput("dateInput"),
                width = 2),
    mainPanel(
      fluidRow(
        column(5,
               shiny::tags$h3("Time map: Maps of detections within the Motus array"),
               shiny::tags$h5("Date: last day detected at the Motus Station"),
               leafletOutput("timemap", height = 510)),
        column(6,
               shiny::tags$h3("Heatmap: Orientation of detections"),
               radioButtons(inputId = "color",
                            label = "Select variable",
                            choices = choices1,
                            inline = TRUE),
               leafletOutput("heatmap", height = 500),
               shiny::tags$h5("rank = standardized value (between 0 and 1) for the selected period, from blue to red"),
               shiny::tags$h5("Estimated antenna's range = ~500 m for omnidirectional, ~ 3 km for Yagi 5-elements and~ 10 km for Yagi 9-elements"))),
      fluidRow(
        column(12,
               shiny::tags$h3("Local detection frequency among time (EDT) - 1-hr periods"),
               shiny::tags$h4("Only includes project 195 receiving stations"),
               # selectInput(inputId = "xax", "x axis",
               #             choices = c("hour", "sixhours", "date", "week", "month")),
               radioButtons(inputId = "yax", "Select variable",
                           choices = choices2,
                           inline = T),
               plotlyOutput("timeline", height = 700))),
      fluidRow(
        column(12,
               shiny::tags$h3("Detection patterns (signal strength ~ time)"),
               shiny::tags$h5("run lengths <= 8 omitted except for mobile receivers"),
               plotlyOutput("plot4", height = 900))),
    width = 10),
    fluid = F))


# server interface (code for plots and maps)

server <- function(input, output, session) {
  
  #create the base leaflet map
  output$timemap <- renderLeaflet({

    #filter data depending on selected date
    t2 <- app.file.daily[app.file.daily$mfgID == input$id, ]
    t2$first <- c(1, rep(0,nrow(t2)-1))

leaflet(t2) %>%
      addTiles() %>%
      addCircleMarkers(lat = t2$latitude,
                       lng = t2$longitude,
                       radius = 3, color = first,
                       label = paste0(t2$name, "\n", t2$date),
                       labelOptions = labelOptions(noHide = T, textsize="15px")) %>%
      addPolylines(lat = t2$latitude,
                   lng = t2$longitude, color = "red")

  })


  m <- reactive({
    req(input$id)
    req(input$date1[1])
    req(input$date1[2])
    
    # 1. Compute the pipeline step before calculating ranks
    df <- app.file.daily %>%
      dplyr::filter(mfgID == input$id & date >= input$date1[1] & date <= input$date1[2]) %>%
      dplyr::group_by(name, bearing) %>%
      dplyr::summarise(
        hits = sum(hits),
        sig = mean(sig),
        .groups = "drop" # Good practice to specify drop
      )
    
    # 2. Safely grab total rows using 'df' instead of calling 'm()'
    n_rows <- nrow(df)
    
    # 3. Finish mutating and join spatial data
    df %>%
      dplyr::mutate(
        rank_hits = case_when(n_rows > 1 ~ (hits - min(hits)) / (max(hits) - min(hits)), .default = 1),
        rank_sig  = case_when(n_rows > 1 ~ (sig - min(sig)) / (max(sig) - min(sig)), .default = 1)
      ) %>%
      left_join(stations_shp, by = c("name", "bearing")) %>%
      st_as_sf() # Wrap at the end to make it a spatial object
  })

  color_spoke <- reactive({
    dat <- req(m())
    switch(input$color,
           "hits" = dat$rank_hits,
           #"runs"=  dat$rank_runs,
           "sig" = dat$rank_sig,
           #"runLen" = dat$rank_runLen
    )
  })

  output$heatmap <- renderLeaflet({

    pal <- colorNumeric(c("blue", "red"),(0:1))
    leaflet() %>%
      addProviderTiles(provider="OpenTopoMap") %>%
      addPolygons(data=m(),
                  color = ~pal(color_spoke()),
                  opacity = 1,
                  fillOpacity = 0.5,
                  weight = 0.5,
                  label = paste0(m()$name),
                  labelOptions = labelOptions(noHide = T, textsize="15px")) %>%
      addLegend("bottomright", title = "Variable rank from blue to red", pal=pal, values = color_spoke(),
                opacity = 1
      )


    })

  t <- dplyr::filter(app.file, mfgID== 328)
  
  output$timeline <- renderPlotly({
    
    t <- reactive({
      req(input$id)
      #req(input$date1[1])
      #req(input$date1[2])
      
     app.file%>%
        dplyr::filter(mfgID == input$id #& date >= input$date1[1] & date <= input$date1[2]
                      )
      
    })
    
    
    plot_ly(
      data = t(), 
      x = ~time_EDT, 
      y = ~recv_ant, 
      #color = ~sig,
      type = 'scatter', 
      mode = 'markers'
    ) %>%
      plotly::layout(
        xaxis = list(
          title = "Time",
          type = 'date',
          dtick = 3600000, # Forces tick marks every 1 hour (1 hour = 3,600,000 milliseconds)
          tickformat = "%H:%M\n%b %d" # Formats ticks to look clean when zoomed out
        ),
        yaxis = list(
          title = "Receiver",
          type = "category" # Ensures categorical station IDs handle zoom scaling perfectly
        ),
        dragmode = "zoom", # Sets the default mouse behavior to box/marquee zoom
        hovermode = "closest"
      )
  }) 

   }

## Launch app ##
shinyApp(ui, server)

