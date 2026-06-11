library(maptools)
library(raster)
library(plyr)
library(ggplot2)
library(rgdal)
library(dplyr)

Kenya<-getData("GADM", country="KE", level=0)
Kenya1<-getData("GADM", country="KE", level=1)


# importing data

data <- read.csv("media_list.csv")

Kenya1_UTM<-spTransform(Kenya1, CRS("+init=EPSG:32737"))

Kenya1_UTM@data$NAME_1

data <- data %>% 
  mutate(county = ifelse(county == "Muranga", "Murang'a",
                         ifelse(county == "Tharaka-Nithi", "Tharaka-nithi", 
                                ifelse(county =="Homabay", "Homa Bay",county))))

# option 2 per counties

library(sf)

KenyaSHP <- read_sf("ke_county.shp", quiet = TRUE, stringsAsFactors = FALSE,as_tibble = TRUE)

colnames(KenyaSHP)

merged_df <- left_join(KenyaSHP, data, by = "county")

mm <- full_join(KenyaSHP, data, by = "county")

leaflet() %>% 
  addProviderTiles(providers$Esri.WorldGrayCanvas, group="Default Maptile", options=providerTileOptions(noWrap=TRUE)) %>%
  fitBounds(33.97, -4.471, 41.85688, 3.93726) %>%
  setMaxBounds(32, -3.9, 43, 4.5) %>%
  setView(lng=37.9062, lat=1.00, zoom=6) %>% 
  addPolygons(data=mm, col="blue", weight=1, layerId = ~gid, label=~county)


# Group media enterprises by county

content  <- paste(mm$county, sep = "<br/>",
                 mm$Name)

# Create a leaflet map
map <- leaflet(mm) %>%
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
  #addLegend("bottomright", pal = "lightblue", values = ~Name, title = "Media Enterprises") %>%
  addPopups(mm$geometry,content
  )

# Display the map
map







map1 <- ggplot(data = merged_df)+
  geom_sf(aes(geometry = geometry, fill = number))+
  #geom_sf(fill = "red")+
  theme_void()+
  labs(title = "", fill = "Media Enterprises")+
  theme(plot.title = element_text(family = "URW Palladio L, Italic",size = 16, hjust = 0.5),
        
        plot.caption = element_text(family = "URW Palladio L, Italic",size = 12))+
  scale_fill_gradient(low = "darkblue", high = "red")#+
  #scale_fill_viridis_c()

map1



# per province

KenyaPRO <- read_sf("kenya_administrative_province_boundaries.shp", quiet = TRUE, stringsAsFactors = FALSE,as_tibble = TRUE)

# province

province <- read.csv("Province.csv")

newdata <- data.frame(KenyaPRO$province,province)

newdata <- newdata %>% 
  rename(province = KenyaPRO.province)

merged_df2 <- left_join(KenyaPRO,newdata, by = "province")

map2 <- ggplot(data = merged_df2)+
  geom_sf(aes(geometry = geometry, fill = count))+
  theme_void()+
  labs(title = "", fill = "Media Enterprises")+
  theme(plot.title = element_text(family = "URW Palladio L, Italic",size = 16, hjust = 0.5),
        
        plot.caption = element_text(family = "URW Palladio L, Italic",size = 12))+
  scale_fill_gradient(low = "darkblue", high = "red")
  #scale_fill_viridis_c()

map2
