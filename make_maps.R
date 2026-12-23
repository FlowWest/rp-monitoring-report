library(leaflet)
library(sf)
library(leaflegend)
library(mapview)
library(readr)
library(dplyr)
library(ggplot2)
library(htmlwidgets)

CARTO_API_KEY <- Sys.getenv("CARTO_API_KEY")

# data ---------------------
latlon <- read_csv(here::here("gis/monitoring_sites.csv"))

## sac river line --------------
california_hydro <- sf::st_read(here::here("gis/shapefiles/ca_hydro_sf/ca_hydro.shp")) 

wr_hydro <- california_hydro |> 
  filter(NAME == "Sacramento River") |> 
  mutate(center = st_centroid(geometry), X = st_coordinates(center)[, 1], Y = st_coordinates(center)[, 2]) |> 
  select(-center) |> 
  arrange(X, Y) |> 
  mutate(Section = case_when(FID %in% c(720, 830) ~ "Upper Sacramento Above Shasta",
                             FID %in% c(886, 889, 891, 895, 898, 903, 904) ~ "Upper Sacramento",
                             FID %in% c(838, 843, 848, 874, 855, 856, 906, 907, 909, 912, 914, 837) ~ "Upper Mid Sacramento",
                             FID %in% c(147, 151, 150, 153, 83) ~ "Lower Mid Sacramento",
                             FID %in% c(100) ~ "Delta"))|> 
  filter(FID != 720, 
         !Section %in% c("Upper Sacramento Above Shasta", "Delta")) |> 
  mutate(Section = if_else(is.na(Section), NAME, Section ))

sr <- wr_hydro |> filter(NAME == "Sacramento River") |> 
  st_transform(crs = 4326)

## floodplain -------------
fp_sites <- latlon |> filter(Project == "Floodplain")
fp_mon_sites <- st_as_sf(latlon, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE)  |> 
  filter(Project != "Side Channel",
         Site!="Hamilton City",
         `Site Code` !="RCMon2")

## side channel -------------
sch_sites <- latlon |> filter(Project == "Side Channel")
sch_mon_sites <- st_as_sf(latlon, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE) |> 
  filter(Project != "Floodplain")

# make map in leaflet --------------------

make_site_map <- function(df, sitetype, x_mult=4, y_mult=1.5) {
  sites_sf <- st_as_sf(df, coords = c("Longitude", "Latitude"), crs = 4326, remove = FALSE) |> 
    filter(Type == "Project")
  
  bbox <- st_bbox(sites_sf)
  x_pad <- (bbox[["xmax"]] - bbox[["xmin"]]) * x_mult
  y_pad <- (bbox[["ymax"]] - bbox[["ymin"]]) * y_mult
  
  bbox_padded <- st_bbox(
    c(xmin = bbox[["xmin"]] - x_pad,
      xmax = bbox[["xmax"]] + x_pad,
      ymin = bbox[["ymin"]] - y_pad,
      ymax = bbox[["ymax"]] + y_pad),
    crs = st_crs(4326)
  )
  
  
  map <- leaflet(sites_sf, options = leafletOptions(zoomControl = FALSE)) |>
    addPolylines(data = sr, color = "#BDEDE0", weight = 2, opacity = 1) |> 
    addTiles(
      urlTemplate = paste0(
        "https://{s}.basemaps.cartocdn.com/rastertiles/light_all/{z}/{x}/{y}{r}.png?key=",
        CARTO_API_KEY
      ),
      attribution = '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors &copy; <a href="https://carto.com/attributions">CARTO</a>',
      options = tileOptions(subdomains = "abcd", maxZoom = 20, detectRetina = TRUE)
    ) |> 
    addCircleMarkers(radius = 5, color = "black", fillOpacity = 1, stroke = FALSE,
                     label = ~`Site Name`,
                     labelOptions = labelOptions(
                       noHide = TRUE,
                       direction = "right",
                       offset = c(12,0),
                       textOnly = TRUE,
                       style = list("font-size" = "13px", "font-weight" = "bold", "color" = "black"))) |>
    addScaleBar(
      position = "bottomleft",
      options = scaleBarOptions(metric = TRUE, imperial = FALSE, maxWidth = 150)
    ) |> 
    addControl(
      html = "<div style='background:white; padding:4px 8px; border-radius:4px;
                        text-align:center; font-weight:bold; line-height:1;'>
              <div style='font-size:22px;'>&#9650;</div>N
            </div>",
      position = "topright"
    ) |> 
    fitBounds(bbox_padded[["xmin"]], bbox_padded[["ymin"]],
              bbox_padded[["xmax"]], bbox_padded[["ymax"]])
  
  map <- map |>
    onRender("function(el, x) { el.style.border = '2px solid black'; el.style.boxSizing = 'border-box'; }")
  
  # Create snapshot of the leaflet map
  mapshot2(map, file = paste0("images/", sitetype, "_map.png"), vwidth = 500, vheight = 600,
           zoom = 4, delay = 3, remove_controls = NULL)
  
}

make_monitoring_map <- function(df, sitetype, x_mult=2, y_mult=1.1) {
  sites_wq_sf <- df |> filter(Type != "Project")
  bbox <- st_bbox(sites_wq_sf)
  x_pad <- (bbox[["xmax"]] - bbox[["xmin"]]) * x_mult
  y_pad <- (bbox[["ymax"]] - bbox[["ymin"]]) * y_mult
  
  bbox_padded <- st_bbox(
    c(xmin = bbox[["xmin"]] - x_pad,
      xmax = bbox[["xmax"]] + x_pad,
      ymin = bbox[["ymin"]] - y_pad,
      ymax = bbox[["ymax"]] + y_pad),
    crs = st_crs(4326)
  )
  
  types  <- sort(unique(sites_wq_sf$Type))
  shapes <- c("circle", "diamond", "triangle")[seq_along(types)]
  cols   <- c("black", "firebrick", "goldenrod")[seq_along(types)]
  
  shape_pal <- setNames(shapes, types)
  color_pal <- colorFactor(cols, domain = types)
  
  sites_wq_sf <- sites_wq_sf |>
    mutate(sym_shape = unname(shape_pal[Type]),
           sym_color = color_pal(Type))
 
   icons <- makeSymbolIcons(
    shape = sites_wq_sf$sym_shape,
    color = sites_wq_sf$sym_color, fillColor = sites_wq_sf$sym_color,
    opacity = 1, fillOpacity = 1, strokeWidth = 1,
    width = 12, height = 12
   )
  
     map <- leaflet(sites_wq_sf, options = leafletOptions(zoomControl = FALSE)) |>
    addPolylines(data = sr, color = "#bbdbd1", weight = 2, opacity = 1) |> 
    addTiles(
      urlTemplate = paste0(
        "https://{s}.basemaps.cartocdn.com/rastertiles/light_all/{z}/{x}/{y}{r}.png?key=",
        CARTO_API_KEY
      ),
      attribution = '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors &copy; <a href="https://carto.com/attributions">CARTO</a>',
      options = tileOptions(subdomains = "abcd", maxZoom = 20, detectRetina = TRUE)
    ) |> 
    addMarkers(
      lng = ~Longitude, lat = ~Latitude,
      icon = icons
    ) |>
    addLegendSymbol(
      values = types,
      shape = shapes,
      color = cols, fillColor = cols,
      width = 12, height = 12,
      title = "Site type", position = "bottomright"
    ) |> 
  addLabelOnlyMarkers(lng = ~Longitude, lat = ~Latitude,
                      label = ~Site,
                      labelOptions = labelOptions(
                        noHide = TRUE, direction = "right", offset = c(12, 0), textOnly = TRUE,
                        style = list("font-size" = "13px", "font-weight" = "bold", "color" = "black")
    
  )
  ) |>
    addScaleBar(
      position = "bottomleft",
      options = scaleBarOptions(metric = TRUE, imperial = FALSE, maxWidth = 150)
    ) |> 
    addControl(
      html = "<div style='background:white; padding:4px 8px; border-radius:4px;
                        text-align:center; font-weight:bold; line-height:1;'>
              <div style='font-size:22px;'>&#9650;</div>N
            </div>",
      position = "topright"
    ) |> 
    fitBounds(bbox_padded[["xmin"]], bbox_padded[["ymin"]],
              bbox_padded[["xmax"]], bbox_padded[["ymax"]])
     
    map <- map |>
       onRender("function(el, x) { el.style.border = '2px solid black'; el.style.boxSizing = 'border-box'; }")
  
  # Create snapshot of the leaflet map
  mapshot2(map, file = paste0("images/", sitetype, "_monitoring_map.png"), vwidth = 500, vheight = 600,
           zoom = 4, delay = 3, remove_controls = NULL)
  
}

## make maps -----------
make_site_map(df = fp_sites, sitetype = "floodplain", y_mult = 5.1)
make_site_map(df = sch_sites, sitetype = "sidechannel")
make_monitoring_map(df = fp_mon_sites, sitetype = "floodplain", y_mult = 5)
make_monitoring_map(df = sch_mon_sites, sitetype = "sidechannel")








# ggplot(sf_latlon) + 
#   annotation_map_tile(type = "carto_light_2x", forcedownload = TRUE, zoomin = 2) + 
#   # geom_sf(data = flow, color = "#2b7bba", linewidth = 0.6) +
#   geom_sf(aes(col = Site.Name), color = "black", size = 4) +
#   coord_sf(
#     xlim = c(bbox["xmin"] - x_pad, bbox["xmax"] + x_pad),
#     ylim = c(bbox["ymin"] - y_pad, bbox["ymax"] + y_pad),
#     expand = FALSE
#   )