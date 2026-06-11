county_data <- read.csv("media_list.csv")
county_data <- county_data %>% 
  mutate(county = ifelse(county == "Muranga", "Murang'a",
                         ifelse(county == "Tharaka-Nithi", "Tharaka-nithi", county)))

library(reshape2)
library(rgdal)
cnt<-county_data %>% melt(id.vars="county")
#loading county shapefile
county_shp<-readOGR("ke_county.shp")

# create a basic leaflet object to visualize county borders
leaflet() %>% 
  addProviderTiles(providers$Esri.WorldGrayCanvas, group="Default Maptile", options=providerTileOptions(noWrap=TRUE)) %>%
  fitBounds(33.97, -4.471, 41.85688, 3.93726) %>%
  setMaxBounds(32, -3.9, 43, 4.5) %>%
  setView(lng=37.9062, lat=1.00, zoom=6) %>% 
  addPolygons(data=county_shp, col="blue", weight=1, layerId = ~gid, label=~county)

county_shp@data$gid <- rownames(county_shp@data)

county_shp@data <- left_join(county_shp@data, county_data, by = "county")

pal3<-colorBin("YlOrBr", county_shp$pop.2009)

# create text for county labels
mylabels <- paste(
  "County: ", county_shp$county,"<br/>",
  "Media Enterprises: ", county_shp$Name
) %>% lapply(htmltools::HTML)

# FINAL MAP
leaflet() %>%
  addProviderTiles(providers$Esri.WorldGrayCanvas, group="Default Maptile", options=providerTileOptions(noWrap=TRUE)) %>%
  fitBounds(33.97, -4.471, 41.85688, 3.93726) %>%
  setMaxBounds(32, -3.9, 43, 4.5) %>%
  setView(lng=37.9062, lat=1.00, zoom=6) %>%
  addPolygons(
    data=county_shp, 
   # color = ~pal3(Category),
    #col="whitesmoke", 
    weight=1,
    label=mylabels,
    labelOptions = labelOptions(
      style=list("font-weight"="bold", padding="3px 8px"),
      direction="auto"
    ),
    layerId = ~gid, 
    fillOpacity=1, 
    #fillColor=~qpal(number),
    highlightOptions = highlightOptions(
      color="#000000", weight=2,
      bringToFront=TRUE, sendToBack = TRUE
    )
  )


# Create a leaflet map
map <- leaflet(county_shp) %>%
  addTiles() %>%
  addPolygons(
    fillColor = "lightblue",
    weight = 2,
    opacity = 1,
    color = "white",
    dashArray = "3",
    fillOpacity = 0.7,
    highlight = highlightOptions(
      weight = 5,
      color = "#666",
      dashArray = "",
      fillOpacity = 0.7,
      bringToFront = TRUE
    )
  ) %>%
  addLegend("bottomright", pal = "lightblue", values = ~enterprises, title = "Media Enterprises") %>%
  addPopups(
    kenya_counties$geometry,
    content = ~paste("<strong>County: </strong>", kenya_counties$County, "<br>",
                     "<strong>Enterprises: </strong>", kenya_counties$enterprises)
  )
