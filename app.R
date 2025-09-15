#------------------------
# Title: Sydney Swim Sites-Water Quality Dashboard
# Author: Zhiyuan
# Date: 15/09/2025

# Description:
# A Shiny web application that visualises daily water quality
# at Sydney swim sites (2019-2022) using Leaflet maps.


#------------------------


library(shiny)
library(leaflet)
library(sf)
library(dplyr)
library(lubridate)
library(rmapshaper)

# ----------------------------
# Load data
# ----------------------------
weather_water <- read.csv('weather_water.csv')

# distinct site list
sites_master <- weather_water |> distinct(swim_site, latitude, longitude)

lga_path <- "LGA_2025_simple.geojson"

lga <- tryCatch({
  lga_raw <- st_read(lga_path, quiet = TRUE)
# If CRS missing, assign manually
  if (is.na(st_crs(lga_raw))) {
    lga_raw <- st_set_crs(lga_raw, 7844)
  }
# Always transform to WGS80 for Leaflet
  st_transform(lga_raw, 4326)
}, error = function(e) {
  NULL
})


# coastline and rivers from NSW Spatial Services
get_bbox_string <- function(df_sites) {
  bb <- st_as_sf(df_sites, coords = c("longitude","latitude"), crs = 4326) |> st_bbox()
  paste(bb["xmin"] - 0.25, bb["ymin"] - 0.25, bb["xmax"] + 0.25, bb["ymax"] + 0.25, sep = ",")
}
bbox_str <- get_bbox_string(sites_master)
base_fs <- "https://portal.spatial.nsw.gov.au/server/rest/services/NSW_Water_Theme/FeatureServer"
coast_url <- paste0(base_fs, "/4/query?where=1%3D1&outFields=*&geometry=", URLencode(bbox_str),
                    "&geometryType=esriGeometryEnvelope&inSR=4326&spatialRel=esriSpatialRelIntersects&outSR=4326&f=geojson")
rivers_url <- paste0(base_fs, "/2/query?where=1%3D1&outFields=*&geometry=", URLencode(bbox_str),
                     "&geometryType=esriGeometryEnvelope&inSR=4326&spatialRel=esriSpatialRelIntersects&outSR=4326&f=geojson")
coast <- tryCatch(sf::read_sf(coast_url), error = function(e) NULL)
rivers <- tryCatch(sf::read_sf(rivers_url), error = function(e) NULL)

# ----------------------------
# Daily summaries (2019–2022 only)
# ----------------------------
daily_sites <- weather_water |>
  mutate(date = as.Date(date)) |>
  filter(year(date) >= 2019, year(date) <= 2022) |>
  group_by(date, swim_site, latitude, longitude) |>
  summarise(ecoli_med = median(enterococci_cfu_100ml, na.rm = TRUE), .groups = "drop")

daily_weather <- weather_water |>
  mutate(date = as.Date(date), tavg = (max_temp_C + min_temp_C) / 2) |>
  filter(year(date) >= 2019, year(date) <= 2022) |>
  group_by(date) |>
  summarise(rain_sum = sum(precipitation_mm, na.rm = TRUE),
            tavg = mean(tavg, na.rm = TRUE), .groups = "drop")

# ----------------------------
# Risk categories + palette
# ----------------------------
assign_risk <- function(val) {
  if (is.na(val)) return("Missing")
  else if (val <= 40) return("Safe")
  else if (val <= 200) return("Moderate")
  else return("Dangerous")
}

risk_palette <- colorFactor(
  palette = c("grey", "green", "orange", "red"),
  levels = c("Missing", "Safe", "Moderate", "Dangerous")
)

date_levels <- sort(unique(daily_sites$date))

# ----------------------------
# UI
# ----------------------------
ui <- fluidPage(
  titlePanel("Sydney swim sites — daily water quality with coastline & rivers"),

  fluidRow(
    column(6,
           selectInput("date_sel", "Choose date:",
                       choices = as.character(date_levels),
                       selected = as.character(max(date_levels)))
    ),
    column(6,
           uiOutput("weather_stats")
    )
  ),

  leafletOutput("map", height = 750)
)

# ----------------------------
# Server
# ----------------------------
server <- function(input, output, session){

  output$map <- renderLeaflet({
    leaflet() |>
      addProviderTiles(providers$CartoDB.Positron, group = "Light") |>
      setView(lng = 151.2, lat = -33.86, zoom = 11) |>
      addLayersControl(
        baseGroups = c("Light"),
        overlayGroups = c("Water quality", "LGAs", "Coastline", "Rivers"),
        options = layersControlOptions(collapsed = FALSE, position = "topright")
      ) |>
      addLegend("bottomleft",
                pal = risk_palette,
                values = c("Missing", "Safe", "Moderate", "Dangerous"),
                title = "Water Quality Risk")
  })

  # Weather summary on the side
  output$weather_stats <- renderUI({
    sel_date <- as.Date(input$date_sel)
    row <- daily_weather |> filter(date == sel_date)
    if (nrow(row) == 0) return(tags$div(style="color:#a00;", "⚠ No data for this date"))
    tags$div(style="font-size:14px; line-height:1.4; padding:5px;",
             tags$b(format(sel_date, "%Y-%m-%d")), tags$br(),
             "Rain: ", round(row$rain_sum,1), " mm", tags$br(),
             "Avg temp: ", round(row$tavg,1), " °C"
    )
  })

  # Update map when date changes
  observe({
    sel_date <- as.Date(input$date_sel)
    dat <- sites_master |>
      left_join(daily_sites |> filter(date == sel_date),
                by = c("swim_site","latitude","longitude")) |>
      mutate(risk_cat = sapply(ecoli_med, assign_risk))

    # Top 5 polluted sites
    top5 <- dat |> arrange(desc(ecoli_med)) |> slice_head(n=5)
    top5_html <- paste0(
      "<b>Top 5 most polluted sites</b><br>",
      paste0(seq_len(nrow(top5)), ". ", top5$swim_site,
             " (", ifelse(is.na(top5$ecoli_med), "NA", round(top5$ecoli_med,1)), ")", collapse="<br>")
    )

    proxy <- leafletProxy("map", data = dat)

    proxy %>% clearControls() %>%
      addControl(html = top5_html, position = "bottomright") %>%
      addLegend("bottomleft",
                pal = risk_palette,
                values = dat$risk_cat,
                title = "Water Quality Risk")

    # update polygons & polylines
    proxy %>% clearGroup("LGAs")
    if (!is.null(lga)) {
      proxy %>% addPolygons(data = lga, group = "LGAs",
                            color = "#666", weight = 1, fill = FALSE)
    }
    proxy %>% clearGroup("Coastline")
    if (!is.null(coast)) {
      proxy %>% addPolylines(data = coast, group = "Coastline",
                             color = "#333333", weight = 2, opacity = 0.9)
    }
    proxy %>% clearGroup("Rivers")
    if (!is.null(rivers)) {
      proxy %>% addPolylines(data = rivers, group = "Rivers",
                             color = "#1f78b4", weight = 1, opacity = 0.8)
    }

    # update markers
    proxy %>% clearGroup("Water quality") %>%
      addCircleMarkers(
        data = dat, lng = ~longitude, lat = ~latitude, group = "Water quality",
        radius = 8, stroke = TRUE, weight = 1, color = "#2b2b2b",
        fillColor = ~risk_palette(risk_cat), fillOpacity = 0.9,
        label = ~paste0(swim_site, " — ", sel_date,
                        "\nRisk: ", risk_cat,
                        "\nMedian Enterococci: ",
                        ifelse(is.na(ecoli_med), "NA", round(ecoli_med, 1))),
        popup = ~paste0("<b>", swim_site, "</b><br/>Date: ",
                        sel_date,
                        "<br/>Risk: ", risk_cat,
                        "<br/>Median Enterococci: ",
                        ifelse(is.na(ecoli_med), "NA", round(ecoli_med, 1)),
                        " CFU/100ml")
      )
  })
}

# ----------------------------
# Run app
# ----------------------------
shinyApp(ui, server)

