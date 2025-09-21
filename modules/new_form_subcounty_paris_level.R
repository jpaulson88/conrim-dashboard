
# Map: Subcounty and Parish level data, new form
##################################################

# --------------------------
# 1. Helper function to aggregate and enrich spatial data
# --------------------------
aggregate_and_enrich <- function(data, group_var, drop_geo_lookup = NULL) {
  # Aggregate numeric variables by group
  agg <- data %>%
    group_by({{ group_var }}) %>%
    summarise(
      mPop2020 = sum(mPop2020, na.rm = TRUE),
      fPop2020 = sum(fPop2020, na.rm = TRUE),
      Pop2020  = sum(Pop2020,  na.rm = TRUE),
      births   = sum(births,   na.rm = TRUE),
      fever    = sum(fever,    na.rm = TRUE),
      fevrefs  = sum(fevrefs,  na.rm = TRUE),
      referrals= sum(referrals,na.rm = TRUE),
      mm       = sum(mm,       na.rm = TRUE)
    ) %>%
    # dissolve geometries for each group
    st_union(by_feature = TRUE) %>%
    # add area columns
    mutate(
      area_m2  = as.numeric(st_area(.)),
      area_km2 = area_m2 / 1e6,
      # fevers / births and log
      fbratio  = ifelse(births > 0, fever / births, NA_real_),
      logfb    = log(fbratio),
      # population density (births per km²)
      pop_density = ifelse(area_km2 > 0, births / area_km2, NA_real_)
    )
  
  # Add back lookup info (only needed for Parish)
  if (!is.null(drop_geo_lookup)) {
    agg <- merge(agg, drop_geo_lookup, by = "Parish", all.x = TRUE)
  }
  
  return(agg)
}

# --------------------------
# 2. Apply to Subcounty
# --------------------------
jinja_sp_clean_merged_new_scty <- aggregate_and_enrich(jinja_sp_clean_merged_new, Subcounty)

# Split into discrete/continuous for births and fever
dispoly_scty    <- filter(jinja_sp_clean_merged_new_scty, births == 0)
conpoly_scty    <- filter(jinja_sp_clean_merged_new_scty, births > 0)
dispoly_fb_scty <- filter(jinja_sp_clean_merged_new_scty, fever == 0)
conpoly_fb_scty <- filter(jinja_sp_clean_merged_new_scty, fever > 0)

# --------------------------
# 3. Apply to Parish
# --------------------------
drop_geo <- jinja_sp_clean_merged_total %>%
  st_drop_geometry() %>%
  select(Subcounty, Parish) %>%
  distinct()

jinja_sp_clean_merged_new_par <- aggregate_and_enrich(
  jinja_sp_clean_merged_new,
  Parish,
  drop_geo_lookup = drop_geo
)

# Split into discrete/continuous for births and fever
dispoly_par    <- filter(jinja_sp_clean_merged_new_par, births == 0)
conpoly_par    <- filter(jinja_sp_clean_merged_new_par, births > 0)
dispoly_fb_par <- filter(jinja_sp_clean_merged_new_par, fever == 0)
conpoly_fb_par <- filter(jinja_sp_clean_merged_new_par, fever > 0)


# create continuous color palettes
pal_villages_6 <- colorNumeric(palette = "Blues", 
                               domain = conpoly_scty$births)
pal_villages_6p <- colorNumeric(palette = "Blues", 
                                domain = conpoly_par$births)

pal_villages_6d <- colorNumeric(palette = "Blues", 
                                domain = conpoly_scty$pop_density)
pal_villages_6dp <- colorNumeric(palette = "Blues", 
                                 domain = conpoly_par$pop_density)

pal_villages_7 <- colorNumeric(palette = "Oranges", 
                               domain = conpoly_scty$fever)
pal_villages_7p <- colorNumeric(palette = "Oranges", 
                                domain = conpoly_par$fever)

pal_villages_9 <- colorNumeric(palette = "Oranges", 
                               domain = conpoly_fb_scty$logfb)
pal_villages_9p <- colorNumeric(palette = "Oranges", 
                                domain = conpoly_fb_par$logfb)

pal_villages_12 <- colorNumeric(palette = "Oranges", 
                                domain = conpoly_scty$fevrefs)
pal_villages_12p <- colorNumeric(palette = "Oranges", 
                                 domain = conpoly_par$fevrefs)

pal_villages_13 <- colorNumeric(palette = "Reds", 
                                domain = conpoly_scty$referrals)
pal_villages_13p <- colorNumeric(palette = "Reds", 
                                 domain = conpoly_par$referrals)


subcounty_paris_level <- leaflet() %>% 
  addTiles() %>%
  addScaleBar(options = list(imperial = FALSE)) %>%
  addLayersControl(baseGroups = c("Recorded Births since 2025-06-01 - Subcounties","Recorded Births since 2025-06-01 - Parishes","Population Density (Births / km2) - Subcounties","Population Density (Births / km2) - Parishes","Fever Counts - Subcounties","Fever Counts - Parishes","Fevers/Births (Log Scale) - Subcounties","Fevers/Births (Log Scale) - Parishes","Referrals with Fever - Subcounties","Referrals with Fever - Parishes","Total Referrals - Subcounties","Total Referrals - Parishes"), position = "topleft", options = layersControlOptions(collapsed = FALSE)) %>%
  addMapPane(name = "data", zIndex = 410) %>% 
  addMapPane(name = "borders", zIndex = 420) %>%
  addMapPane(name = "borders2", zIndex = 430) %>%
  htmlwidgets::onRender("
    function(el, x) {
      var initialLegend = 'Recorded Births since 2025-06-01 - Subcounties' // Set the initial legend to be displayed by layerId
      var myMap = this;
      for (var legend in myMap.controls._controlsById) {
        var el = myMap.controls.get(legend.toString())._container;
        if(legend.toString() === initialLegend) {
          el.style.display = 'block';
        } else {
          el.style.display = 'none';
        };
      };
    myMap.on('baselayerchange',
      function (layer) {
        for (var legend in myMap.controls._controlsById) {
          var el = myMap.controls.get(legend.toString())._container;
          if(legend.toString() === layer.name) {
            el.style.display = 'block';
          } else {
            el.style.display = 'none';
          };
        };
      });
    }") %>%
  addMiniMap(width = 150, height = 150) %>%
  
  addLegend(layerId= "Recorded Births since 2025-06-01 - Subcounties",
            data = conpoly_scty,
            position = "topright",
            pal = pal_villages_6,
            values = ~births,
            title = paste0("Total Recorded Births: ", nrow(vht_data_new)),
            opacity = 1) %>%
  
  addLegend(layerId= "Recorded Births since 2025-06-01 - Parishes",
            data = conpoly_par,
            position = "topright",
            pal = pal_villages_6p,
            values = ~births,
            title = paste0("Total Recorded Births: ", nrow(vht_data_new)),
            opacity = 1) %>%
  
  addLegend(layerId= "Population Density (Births / km2) - Subcounties",
            data = conpoly_scty,
            position = "topright",
            pal = pal_villages_6d,
            values = ~pop_density,
            title = "Population Density (Births / km2) - Subcounties",
            opacity = 1) %>%
  
  addLegend(layerId= "Population Density (Births / km2) - Parishes",
            data = conpoly_par,
            position = "topright",
            pal = pal_villages_6dp,
            values = ~pop_density,
            title = "Population Density (Births / km2) - Parishes",
            opacity = 1) %>%
  
  addLegend(layerId= "Fever Counts - Subcounties",
            data = conpoly_scty,
            position = "topright",
            pal = pal_villages_7,
            values = ~fever,
            title = paste0("Total Fever Counts: ", sum(conpoly_scty$fever)),
            opacity = 1) %>%
  
  addLegend(layerId= "Fever Counts - Parishes",
            data = conpoly_par,
            position = "topright",
            pal = pal_villages_7p,
            values = ~fever,
            title = paste0("Total Fever Counts: ", sum(conpoly_par$fever)),
            opacity = 1) %>%
  

  addLegend(layerId= "Fevers/Births (Log Scale) - Subcounties",
            data = conpoly_fb_scty,
            position = "topright",
            pal = pal_villages_9,
            values = ~logfb,
            title = "Fevers/Births (Log Scale) - Subcounties",
            opacity = 1) %>%
  
  addLegend(layerId= "Fevers/Births (Log Scale) - Parishes",
            data = conpoly_fb_par,
            position = "topright",
            pal = pal_villages_9p,
            values = ~logfb,
            title = "Fevers/Births (Log Scale) - Parishes",
            opacity = 1) %>%
  
  addLegend(layerId= "Referrals with Fever - Subcounties",
            data = conpoly_scty,
            position = "topright",
            pal = pal_villages_12,
            values = ~fevrefs,
            title = "Referrals with Fever - Subcounties",
            opacity = 1) %>%
  
  addLegend(layerId= "Referrals with Fever - Parishes",
            data = conpoly_par,
            position = "topright",
            pal = pal_villages_12p,
            values = ~fevrefs,
            title = "Referrals with Fever - Parishes",
            opacity = 1) %>%
  
  addLegend(layerId= "Total Referrals - Subcounties",
            data = conpoly_scty,
            position = "topright",
            pal = pal_villages_13,
            values = ~referrals,
            title = "Total Referrals - Subcounties",
            opacity = 1) %>%
  
  addLegend(layerId= "Total Referrals - Parishes",
            data = conpoly_par,
            position = "topright",
            pal = pal_villages_13p,
            values = ~referrals,
            title = "Total Referrals - Parishes",
            opacity = 1) %>%
  
  # Group 1: Recorded Births 01Nov24 - Present 
  
  addPolygons(data = conpoly_scty, group = "Recorded Births since 2025-06-01 - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6(conpoly_scty$births), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_scty$Subcounty, "<br>",
                "Recorded Births since November 2024:", conpoly_scty$births)) %>%
  
  addPolygons(data = conpoly_par, group = "Recorded Births since 2025-06-01 - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6p(conpoly_par$births), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_par$Subcounty, "<br>",
                "Parish Name:", conpoly_par$Parish, "<br>",
                "Recorded Births since November 2024:", conpoly_par$births),
              label = paste("Parish:", conpoly_par$Parish)) %>%
  
  # Group 2: Population Density
  
  addPolygons(data = conpoly_scty, group = "Population Density (Births / km2) - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6d(conpoly_scty$pop_density), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_scty$Subcounty, "<br>",
                "Population Density:", conpoly_scty$pop_density)) %>%
  
  addPolygons(data = conpoly_par, group = "Population Density (Births / km2) - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6dp(conpoly_par$pop_density), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_par$Subcounty, "<br>",
                "Parish Name:", conpoly_par$Parish, "<br>",
                "Population Density:", conpoly_par$pop_density),
              label = paste("Parish:", conpoly_par$Parish)) %>%
  
  # Group 3: Fever Counts
  
  addPolygons(data = conpoly_scty, group = "Fever Counts - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_7(conpoly_scty$fever), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_scty$Subcounty, "<br>",
                "Fever Counts:", conpoly_scty$fever)) %>%
  
  addPolygons(data = conpoly_par, group = "Fever Counts - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_7p(conpoly_par$fever), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_par$Subcounty, "<br>",
                "Parish Name:", conpoly_par$Parish, "<br>",
                "Fever Counts:", conpoly_par$fever),
              label = paste("Parish:", conpoly_par$Parish)) %>%
  

  
  # Group 4: Fevers/Births (Log Scale)
  
  # Discrete color palette
  
  addPolygons(data = dispoly_fb_scty, group = "Fevers/Births (Log Scale) - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = "white", color = "gray", popup = paste
              ("Subcounty Name:", dispoly_fb_scty$Subcounty, "<br>",
                "Fevers/Births (Log Scale): NA")) %>%
  
  addPolygons(data = dispoly_fb_par, group = "Fevers/Births (Log Scale) - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = "white", color = "gray", popup = paste
              ("Subcounty Name:", dispoly_fb_par$Subcounty, "<br>",
                "Parish Name:", dispoly_fb_par$Parish, "<br>",
                "Fevers/Births (Log Scale): NA"),
              label = paste("Parish:", dispoly_fb_par$Parish)) %>%

  # Continuous color palette
  
  addPolygons(data = conpoly_fb_scty, group = "Fevers/Births (Log Scale) - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_9(conpoly_fb_scty$logfb), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_fb_scty$Subcounty, "<br>",
                "Fevers/Births (Log Scale):", conpoly_fb_scty$logfb)) %>%
  
  addPolygons(data = conpoly_fb_par, group = "Fevers/Births (Log Scale) - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_9p(conpoly_fb_par$logfb), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_fb_par$Subcounty, "<br>",
                "Parish Name:", conpoly_fb_par$Parish, "<br>",
                "Fevers/Births (Log Scale):", conpoly_fb_par$logfb),
              label = paste("Parish:", conpoly_fb_par$Parish)) %>%
  
  # Group 5: Referrals with Fever
  
  addPolygons(data = conpoly_scty, group = "Referrals with Fever - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_12(conpoly_scty$fevrefs), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_scty$Subcounty, "<br>",
                "Referrals with Fever:", conpoly_scty$fevrefs)) %>%
  
  addPolygons(data = conpoly_par, group = "Referrals with Fever - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_12p(conpoly_par$fevrefs), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_par$Subcounty, "<br>",
                "Parish Name:", conpoly_par$Parish, "<br>",
                "Referrals with Fever:", conpoly_par$fevrefs),
              label = paste("Parish:", conpoly_par$Parish)) %>%
  
  # Group 6: Total Referrals
  
  addPolygons(data = conpoly_scty, group = "Total Referrals - Subcounties", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_13(conpoly_scty$referrals), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_scty$Subcounty, "<br>",
                "Total Referrals:", conpoly_scty$referrals)) %>%
  
  addPolygons(data = conpoly_par, group = "Total Referrals - Parishes", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_13p(conpoly_par$referrals), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_par$Subcounty, "<br>",
                "Parish Name:", conpoly_par$Parish, "<br>",
                "Total Referrals:", conpoly_par$referrals),
              label = paste("Parish:", conpoly_par$Parish))

# --- Optimized leaflet borders code with explanation comments ---

# Function to add subcounty polygons
# Iterates over each element in subcounty_borders list and adds them to the leaflet map.
# Keeps visual consistency (black borders, thick lines) and handles the special case
# where the 7th subcounty uses a different pane ("borders2").
add_subcounty_polygons <- function(map, subcounty_borders) {
  for (i in seq_along(subcounty_borders)) {
    map <- map %>% addPolygons(
      data   = subcounty_borders[[i]],                # Subcounty polygon data
      options = leafletOptions(pane = ifelse(i == 7,  # Use alternate pane for 7th subcounty
                                             "borders2", 
                                             "borders")),
      fill   = FALSE,                                 # No fill, only borders
      color  = "black",                               # Border color
      opacity= 1,                                     # Border visibility
      weight = 6,                                     # Border thickness
      label  = paste("Subcounty: ", names(subcounty_borders)[i]), # Hover label
      highlightOptions = highlightOptions(            # Highlight when hovering
        color = "red", 
        weight = 8, 
        bringToFront = TRUE
      )
    )
  }
  return(map)
}
  
# Function to add parish polygons
# Iterates over parish_borders list and applies the same styling across all layers.
# Each polygon group is labeled under thematic categories (e.g., "Fever Counts - Parishes").
add_parish_polygons <- function(map, parish_borders) {
  # Define descriptive group names for legends/layer controls
  groups <- c(
    "Recorded Births since 2025-06-01 - Parishes",
    "Population Density (Births / km2) - Parishes",
    "Fever Counts - Parishes",
    "Fevers/Births (Log Scale) - Parishes",
    "Referrals with Fever - Parishes",
    "Total Referrals - Parishes"
  )
  
  for (i in seq_along(parish_borders)) {
    map <- map %>% addPolygons(
      data   = parish_borders[[i]],      # Parish polygon data
      group  = groups,                   # Group names for layer control
      options = leafletOptions(pane = "borders"),
      fill   = FALSE,                    # Keep polygons transparent
      color  = "black",                  # Border color
      opacity= 1,                        # Fully visible borders
      weight = 2                         # Thinner borders compared to subcounties
    )
  }
  return(map)
}
  
  # --- Usage inside leaflet pipeline ---
  # The main leaflet pipeline stays clean and simple.
  # Just call the helper functions to add polygons for subcounties and parishes.
  subcounty_paris_level<-subcounty_paris_level%>%
    add_subcounty_polygons(subcounty_borders) %>%   # Add subcounty layers
    add_parish_polygons(parish_borders) %>%         # Add parish layers
    setView(lng = 33.22921, lat = 0.5724458, zoom = 11)  # Set default map view

  
#********** leaflet plot (end) ************#



#cleaning ----
rm(dispoly_scty)
rm(conpoly_scty)
rm(dispoly_fb_scty)
rm(conpoly_fb_scty)
rm(dispoly_par)
rm(conpoly_par)
rm(dispoly_fb_par)
rm(conpoly_fb_par)