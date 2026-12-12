library(shiny)
library(tidyverse)
library(sf)
library(leaflet)
library(leaflet.extras)

#############################
# Claude was used in the following capacity: helping facilitate the functionality of our ideas, visual enhancement, and code documentation/merging

# ---- data ----

# shared by everyone
police <- read.csv("SB_PoliceData.csv") %>%
  mutate(year = substr(date, 1, 4))

# ==================== Gray ====================================

# census tracts with police incidents counted per tract
tracts <- st_read("2020_CensusData/2020_CensusData.shp", quiet = TRUE) %>%
  st_transform(4326)

counts <- st_as_sf(police, coords = c("lon", "lat"), crs = 4326) %>%
  st_join(tracts["GEOID"]) %>%
  st_drop_geometry() %>%
  count(GEOID, name = "incidents")

# tracts with no incidents are outside the police data, not zero
tracts <- tracts %>%
  left_join(counts, by = "GEOID") %>%
  mutate(
    in_city = !is.na(incidents),
    med_income = A14006_1,
    poverty_rate = 100 * B13004_2 / B13004_1,
    renter_share = 100 * A10060_3 / A10060_1,
    density = A00002_2,
    senior_share = 100 * (A01001_11 + A01001_12 + A01001_13) / A01001_1,
    incidents_per_1000 = 1000 * incidents / A00001_1
  )

n_city <- sum(tracts$in_city)

# rank city tracts by incident rate and split into thirds
tracts <- tracts %>%
  mutate(
    incident_rank = rank(-incidents_per_1000, ties.method = "min", na.last = "keep"),
    incident_level = case_when(incident_rank <= n_city / 3 ~ "High",
                               incident_rank <= 2 * n_city / 3 ~ "Medium",
                               !is.na(incident_rank) ~ "Low")
  )

tract_df <- st_drop_geometry(tracts)

measures <- c("Median household income" = "med_income",
              "Poverty rate" = "poverty_rate",
              "Renter-occupied share" = "renter_share",
              "Population density" = "density",
              "Share age 65+" = "senior_share",
              "Police incidents per 1,000 residents" = "incidents_per_1000")

# ==================== Matthew =================================

# only incidents inside South Bend
police_sb <- police %>%
  filter(lat > 41.6, lat < 41.75, lon > -86.36, lon < -86.19) %>%
  mutate(month = as.Date(paste0(substr(date, 1, 7), "-01")))

facilities <- read.csv("Public_Facilities.csv") %>%
  filter(!is.na(Lat), !is.na(Lon))

# ==================== Joseph ==================================

# abandoned parcels as points
abandoned <- st_read("Abandoned_Property_Parcels/Abandoned_Property_Parcels.shp", quiet = TRUE) %>%
  st_transform(4326) %>%
  st_centroid() %>%
  st_coordinates() %>%
  as.data.frame()

# ==================== Lisa ====================================

street_lights <- read.csv("Street_Lights.csv")


# ---- ui ----

ui <- navbarPage(
  "South Bend Dashboard",

  # ==================== Gray ====================================
  tabPanel("Gray",
    sidebarLayout(
      sidebarPanel(
        selectInput("census_measure", "Choose a measure", choices = measures),
        selectInput("census_tract", "Highlight a tract (or click one on the map)",
                    choices = tracts$GEOID)
      ),
      mainPanel(
        leafletOutput("census_map", height = 400),
        fluidRow(
          column(6, plotOutput("census_rank", height = 260)),
          column(6, plotOutput("census_hist", height = 260))
        ),
        plotOutput("census_incident_hist", height = 240)
      )
    )
  ),

  # ==================== Matthew =================================
  tabPanel("Matthew",
    sidebarLayout(
      sidebarPanel(
        selectInput("m_type", "Facility type:", choices = sort(unique(facilities$POPL_TYPE))),
        selectInput("m_year", "Year:", choices = c("All", sort(unique(police_sb$year)))),
        p("Circles show a half-mile radius around each facility.")
      ),
      mainPanel(
        leafletOutput("m_map", height = 450),
        plotOutput("m_trend")
      )
    )
  ),

  # ==================== Joseph ==================================
  tabPanel("Joseph",
    h2("South Bend Crime Map"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        radioButtons("j_view", "Crime view", choices = c("Heatmap", "Points"))
      ),
      mainPanel(
        width = 9,
        leafletOutput("j_map", height = "80vh")
      )
    )
  ),

  # ==================== Lisa ====================================
  tabPanel("Lisa",
    sidebarLayout(
      sidebarPanel(
        h3("Crime and Street Lights"),
        p("Explore the geographic relationship between reported crime and recorded street light locations."),
        selectInput("lisa_year", "Select Year:",
                    choices = c("All Years", "2022", "2023", "2024", "2025"))
      ),
      mainPanel(
        leafletOutput("lisa_map", height = "600px")
      )
    )
  )
)


# ---- server ----

server <- function(input, output, session) {

  # ==================== Gray ====================================
  observeEvent(input$census_map_shape_click, {
    updateSelectInput(session, "census_tract", selected = input$census_map_shape_click$id)
  })

  census_label <- reactive(names(measures)[measures == input$census_measure])

  output$census_map <- renderLeaflet({
    vals <- tracts[[input$census_measure]]
    pal <- colorNumeric("YlOrRd", vals)

    popup_text <- paste0(
      "<b>Tract ", tracts$GEOID, "</b><br>",
      census_label(), ": ", round(vals, 1), "<br>",
      "Police incidents per 1,000 residents: ",
      ifelse(tracts$in_city, round(tracts$incidents_per_1000, 1), "No data"), "<br>",
      ifelse(tracts$in_city,
             paste0("Incident rate rank: ", tracts$incident_rank, " of ", n_city,
                    " (1 = highest)<br><b>Incident level: ", tracts$incident_level, "</b>"),
             "Outside the police data coverage area")
    )

    leaflet() %>%
      addTiles() %>%
      addPolygons(data = tracts, layerId = ~GEOID, fillColor = ~pal(vals),
                  fillOpacity = 0.7, color = "white", weight = 1, popup = popup_text) %>%
      addLegend(pal = pal, values = vals, title = "Value") %>%
      setView(lng = -86.25, lat = 41.68, zoom = 11)
  })

  output$census_rank <- renderPlot({
    tract_df %>%
      mutate(value = .data[[input$census_measure]],
             picked = ifelse(GEOID == input$census_tract, "yes", "no")) %>%
      filter(!is.na(value)) %>%
      arrange(value) %>%
      mutate(GEOID = factor(GEOID, levels = GEOID)) %>%
      ggplot(aes(x = GEOID, y = value, fill = picked)) +
      geom_col() +
      scale_fill_manual(values = c(no = "grey70", yes = "red")) +
      labs(title = "Tracts ranked", x = "Census tracts, lowest to highest", y = census_label()) +
      theme_minimal(base_size = 12) +
      theme(axis.text = element_text(size = 10, color = "grey20"),
            axis.text.x = element_blank(),
            legend.position = "none")
  })

  output$census_hist <- renderPlot({
    tract_df %>%
      mutate(value = .data[[input$census_measure]]) %>%
      filter(!is.na(value)) %>%
      ggplot(aes(x = value)) +
      geom_histogram(bins = 15, fill = "grey70", color = "white") +
      geom_vline(xintercept = tract_df[[input$census_measure]][tract_df$GEOID == input$census_tract],
                 color = "red", linewidth = 1) +
      labs(title = "Distribution across tracts", x = census_label(), y = "Number of tracts") +
      theme_minimal(base_size = 12) +
      theme(axis.text = element_text(size = 10, color = "grey20"))
  })

  # always incident rate, regardless of the measure picked
  output$census_incident_hist <- renderPlot({
    chosen <- tract_df$incidents_per_1000[tract_df$GEOID == input$census_tract]

    tract_df %>%
      filter(!is.na(incidents_per_1000)) %>%
      ggplot(aes(x = incidents_per_1000)) +
      geom_histogram(bins = 25, fill = "grey70", color = "white") +
      geom_vline(xintercept = chosen, color = "red", linewidth = 1) +
      labs(title = "Police incidents per 1,000 residents across city tracts",
           subtitle = ifelse(is.na(chosen),
                             "Highlighted tract is outside the police data coverage area",
                             "Red line marks the highlighted tract"),
           x = "Incidents per 1,000 residents", y = "Number of tracts") +
      theme_minimal(base_size = 12) +
      theme(axis.text = element_text(size = 10, color = "grey20"))
  })

  # ==================== Matthew =================================
  m_police <- reactive({
    if (input$m_year == "All") police_sb else filter(police_sb, year == input$m_year)
  })

  m_facilities <- reactive(filter(facilities, POPL_TYPE == input$m_type))

  output$m_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      addCircleMarkers(data = m_police(), lng = ~lon, lat = ~lat,
                       radius = 2, stroke = FALSE, color = "red", fillOpacity = 0.3) %>%
      addCircles(data = m_facilities(), lng = ~Lon, lat = ~Lat,
                 radius = 805, color = "blue", weight = 1, fillOpacity = 0.05) %>%
      addCircleMarkers(data = m_facilities(), lng = ~Lon, lat = ~Lat,
                       radius = 6, color = "blue", fillOpacity = 1, label = ~POPL_NAME)
  })

  output$m_trend <- renderPlot({
    pol <- m_police()
    fac <- m_facilities()

    # incidents within half a mile of each facility (rough miles)
    near <- lapply(seq_len(nrow(fac)), function(i) {
      dist <- 69 * sqrt((pol$lat - fac$Lat[i])^2 +
                        ((pol$lon - fac$Lon[i]) * cos(fac$Lat[i] * pi / 180))^2)
      pol[dist <= 0.5, ] %>% mutate(facility = fac$POPL_NAME[i])
    }) %>% bind_rows()

    top5 <- near %>% count(facility, sort = TRUE) %>% head(5) %>% pull(facility)

    near %>%
      filter(facility %in% top5) %>%
      count(facility, month) %>%
      complete(facility, month = seq(min(pol$month), max(pol$month), by = "month"),
               fill = list(n = 0)) %>%
      ggplot(aes(x = month, y = n, color = facility)) +
      geom_line(linewidth = 1) +
      geom_point(size = 1.5) +
      labs(title = paste("Monthly police incidents within 1/2 mile:",
                         "top 5 locations of type", tolower(input$m_type)),
           x = NULL, y = "Incidents per month", color = NULL) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom") +
      guides(color = guide_legend(ncol = 2))
  })

  # ==================== Joseph ==================================
  # map is drawn once so the toggle doesn't reset the zoom
  output$j_map <- renderLeaflet({
    leaflet() %>%
      addTiles() %>%
      setView(lng = -86.25, lat = 41.68, zoom = 12) %>%
      addCircleMarkers(data = abandoned, lng = ~X, lat = ~Y, radius = 4,
                       color = "black", weight = 1, fillColor = "yellow", fillOpacity = 0.9) %>%
      addHeatmap(data = police, lng = ~lon, lat = ~lat,
                 radius = 15, blur = 20, group = "crime")
  })

  # swap the crime layer when the toggle changes (heatmap is already there at start)
  observeEvent(input$j_view, ignoreInit = TRUE, {
    proxy <- leafletProxy("j_map") %>% clearGroup("crime")

    if (input$j_view == "Heatmap") {
      proxy %>% addHeatmap(data = police, lng = ~lon, lat = ~lat,
                           radius = 15, blur = 20, group = "crime")
    } else {
      proxy %>% addCircleMarkers(data = police, lng = ~lon, lat = ~lat, radius = 3,
                                 stroke = FALSE, color = "red", fillOpacity = 0.6, group = "crime")
    }
  })

  # ==================== Lisa ====================================
  output$lisa_map <- renderLeaflet({
    crimes <- if (input$lisa_year == "All Years") police else filter(police, year == input$lisa_year)

    leaflet() %>%
      addTiles() %>%
      setView(lng = -86.25, lat = 41.67, zoom = 12) %>%
      addCircleMarkers(data = street_lights, lng = ~Lon, lat = ~Lat, radius = 1.5,
                       color = "blue", stroke = FALSE, fillOpacity = 0.4, group = "Street Lights") %>%
      addCircleMarkers(data = crimes, lng = ~lon, lat = ~lat, radius = 2,
                       color = "red", stroke = FALSE, fillOpacity = 0.5, group = "Reported Crime") %>%
      addLayersControl(overlayGroups = c("Reported Crime", "Street Lights"),
                       options = layersControlOptions(collapsed = FALSE)) %>%
      addLegend(position = "bottomright", colors = c("red", "blue"),
                labels = c("Reported Crime", "Recorded Street Lights"),
                title = "Map Legend", opacity = 1)
  })
}

shinyApp(ui, server)
