Sydney Swim Sites – Water Quality Dashboard
=================================================

This repository contains a Shiny application for visualising **daily water quality at Sydney swim sites (2019–2022)**, with additional context from weather data, NSW coastline, rivers, and Local Government Areas (LGAs).  

-------------------------------------------------

Features
--------
- Interactive **Leaflet map** with multiple layers:  
  - **Swim site markers** coloured by Enterococci-based risk category (Safe, Moderate, Dangerous, Missing).  
  - **LGA boundaries** (polygons).  
  - **Coastline and rivers** (polylines).  
- **Date selector** to explore water quality by day.  
- **Top 5 most polluted sites** displayed dynamically.  
- **Daily weather summary** (rainfall, average temperature).  

-------------------------------------------------

Data sources
------------
Because of file size, data are **not included in this repository**. You can download them from:  

- **Swim site & weather data**: TidyTuesday dataset (2025-05-20)  
  https://github.com/rfordatascience/tidytuesday/tree/main/data/2025/2025-05-20  

- **LGA boundaries (GeoJSON)**: NSW Government open data portal  
  Search for “LGA boundaries NSW” on NSW Spatial Services: https://portal.spatial.nsw.gov.au/  

-------------------------------------------------
