
# Map 3: New form data
######################

# discrete polygons for overall map
dispoly_new <- jinja_sp_clean_merged_new[jinja_sp_clean_merged_new$continuous == FALSE,]

# continuous polygons for overall map
conpoly_new <- jinja_sp_clean_merged_new[jinja_sp_clean_merged_new$continuous == TRUE,]

#--------------------------------------------------
# Helper function: Creates both discrete and continuous polygon datasets
# - df: input dataframe
# - zero_var: logical column indicating if zero condition is met (e.g., zerofever)
# - new_color_col: name of new color column to assign (e.g., zero_fever_colors)
# - value_col: optional column name used for further coloring conditions (e.g., referrals count)
#--------------------------------------------------
make_polygons <- function(df, zero_var, new_color_col, value_col = NULL) {
  # Build discrete polygons dataset
  discrete <- df %>%
    # Keep only rows where zero_var is TRUE and polygon is continuous
    filter(.data[[zero_var]] == TRUE, continuous == TRUE) %>%
    mutate(
      # Assign colors:
      # - If value_col is given, copy base 'colors' column, then overwrite specific condition with 4
      # - Otherwise, assign 4 where zero_var is TRUE, else 0
      !!new_color_col := if (!is.null(value_col)) {
        # copy existing colors, then overwrite condition
        replace(colors, .data[[zero_var]] | (.data[[value_col]] == 0), 4)
      } else {
        ifelse(.data[[zero_var]], 4, 0)
      },
      # Convert Village to factor for discrete color palette building
      Village = as.factor(Village)
    )
  
  # Build continuous polygons dataset
  continuous <- df %>%
    # Keep only rows where zero condition is FALSE
    filter(.data[[zero_var]] == FALSE)
  
  # Return both datasets as a list
  list(discrete = discrete, continuous = continuous)
}


#--------------------------------------------------
# Apply helper function to different scenarios
#--------------------------------------------------

# Overall polygons (without applying zero conditions)
dispoly_new       <- jinja_sp_clean_merged_new %>% filter(continuous == FALSE) 
conpoly_new      <- jinja_sp_clean_merged_new %>% filter(continuous == TRUE) 

#--------------------------------------------------
# Accessing results:
# Each result is a list with $discrete and $continuous components.
# Example: fever_polys$discrete, fever_polys$continuous
#--------------------------------------------------

# Fevers polygons (zerofever flag)
fever_polys       <- make_polygons(jinja_sp_clean_merged_new, "zerofever", "zero_fever_colors") 
# Maternal mortality polygons (zeromm flag)
mm_polys          <- make_polygons(jinja_sp_clean_merged_new, "zeromm", "zero_mm_colors")
# Log fevers/births polygons (zero_log_fb flag)
log_fb_polys      <- make_polygons(jinja_sp_clean_merged_new, "zero_log_fb", "zero_log_fb_colors")
# Log maternal mortality/births polygons (zero_log_mmb flag)
log_mmb_polys     <- make_polygons(jinja_sp_clean_merged_new, "zero_log_mmb", "zero_log_mmb_colors")
# Fever referrals polygons (zerofevrefs flag, uses value_col = fevrefs)
fevrefs_polys     <- make_polygons(jinja_sp_clean_merged_new, "zerofevrefs", "zero_fevrefs_colors", "fevrefs")
# Total referrals polygons (zerorefs flag, uses value_col = referrals)
referrals_polys   <- make_polygons(jinja_sp_clean_merged_new, "zerorefs", "zero_referrals_colors", "referrals")


#--------------------------------------------------
# Helper function: Aggregate colors per village and build palettes
# - df: dataframe with Village and color column
# - color_col: the column that contains colors to aggregate
# - palette_type: "factor" for discrete palettes, "numeric" for continuous
# - domain: domain values for numeric palettes (e.g., range of population)
# - palette_name: color palette name (e.g., "Blues", "Oranges")
#--------------------------------------------------
make_palette <- function(df, color_col, palette_type = "factor", domain = NULL, palette_name = NULL) {
  villages_colors <- aggregate(df[[color_col]], list(df$Village), vht_colors)
  colnames(villages_colors) <- c("Village", "Color")
  
  if (palette_type == "factor") {
    return(colorFactor(villages_colors$Color, levels = levels(df$Village)))
  } else if (palette_type == "numeric") {
    return(colorNumeric(palette = palette_name, domain = domain))
  }
}



#--------------------------------------------------
# Discrete palettes (factor-based)
#--------------------------------------------------
pal_villages_1 <- make_palette(jinja_sp_clean_merged_new, "colors", palette_type = "factor")
pal_villages_2 <- make_palette(fever_polys$discrete, "zero_fever_colors", palette_type = "factor")
pal_villages_3 <- make_palette(mm_polys$discrete, "zero_mm_colors", palette_type = "factor")
pal_villages_4 <- make_palette(log_fb_polys$discrete, "zero_log_fb_colors", palette_type = "factor")
pal_villages_5 <- make_palette(log_mmb_polys$discrete, "zero_log_mmb_colors", palette_type = "factor")
pal_villages_5b <- make_palette(fevrefs_polys$discrete, "zero_fevrefs_colors", palette_type = "factor")
pal_villages_5c <- make_palette(referrals_polys$discrete, "zero_referrals_colors", palette_type = "factor")

#--------------------------------------------------
# Continuous palettes (numeric-based)
#--------------------------------------------------
mm_polys$continuous$mm <- as.factor(mm_polys$continuous$mm)

pal_villages_6  <- make_palette(conpoly_new, "births", palette_type = "numeric", domain = conpoly_new$births, palette_name = "Blues")
pal_villages_6d <- make_palette(conpoly_new, "pop_density", palette_type = "numeric", domain = conpoly_new$pop_density, palette_name = "Blues")
pal_villages_7  <- make_palette(fever_polys$continuous, "fever", palette_type = "numeric", domain = fever_polys$continuous$fever[!is.na(fever_polys$continuous$fever)], palette_name = "Oranges")
pal_villages_8  <- colorFactor(palette = "Purples", domain = 0:3) # kept separate since domain is fixed
pal_villages_9  <- make_palette(log_fb_polys$continuous, "log_fever_over_births", palette_type = "numeric", domain = log_fb_polys$continuous$log_fever_over_births[!is.na(log_fb_polys$continuous$log_fever_over_births)], palette_name = "Oranges")
pal_villages_10 <- make_palette(log_mmb_polys$continuous, "log_mm_over_births", palette_type = "numeric", domain = log_mmb_polys$continuous$log_mm_over_births[!is.na(log_mmb_polys$continuous$log_mm_over_births)], palette_name = "Purples")
pal_villages_11 <- make_palette(jinja_sp_clean_merged_new, "Pop2020", palette_type = "numeric", domain = jinja_sp_clean_merged_new$Pop2020, palette_name = "Blues")
pal_villages_12 <- make_palette(fevrefs_polys$continuous, "fevrefs", palette_type = "numeric", domain = fevrefs_polys$continuous$fevrefs[!is.na(fevrefs_polys$continuous$fevrefs)], palette_name = "Oranges")
pal_villages_13 <- make_palette(referrals_polys$continuous, "referrals", palette_type = "numeric", domain = referrals_polys$continuous$referrals[!is.na(referrals_polys$continuous$referrals)], palette_name = "Reds")



add_borders <- function(map, borders, pane = "borders", weight = 2,show_label=FALSE, highlight = FALSE) {
  reduce(seq_along(borders), function(m, i) {
    m %>% addPolygons(
      data = borders[[i]],
      options = leafletOptions(pane = pane),
      fill = FALSE,
      color = "black",
      opacity = 1,
      weight = weight,
      label = if(show_label) paste("Subcounty:", names(borders)[i]) else NULL,
      highlightOptions = if (highlight) highlightOptions(color = "red", weight = 8, bringToFront = TRUE) else NULL
    )
  }, .init = map)
}

village_level <- leaflet() %>%
  addTiles() %>%
  addScaleBar(options = list(imperial = FALSE)) %>%
  addLayersControl(baseGroups = c("Recorded Births since 2025-06-01","Population Density (Births / km2)","Fever Counts","Spinal Defect Counts","Fevers/Births (Log Scale)", "Referrals with Fever","Total Referrals"), position = "topleft", options = layersControlOptions(collapsed = FALSE)) %>%
  addMapPane(name = "data", zIndex = 410) %>%
  addMapPane(name = "borders", zIndex = 420) %>%
  addMapPane(name = "borders2", zIndex = 430) %>%
  addMapPane(name = "circles", zIndex = 440) %>%
  addMapPane(name = "circles2", zIndex = 450) %>%
  htmlwidgets::onRender("
    function(el, x) {
      var initialLegend = 'Recorded Births since 2025-06-01' // Set the initial legend to be displayed by layerId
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
  addDrawToolbar() %>%
  addMeasurePathToolbar(options = measurePathOptions(imperial = FALSE,
                                                     minPixelDistance = 100,
                                                     showDistances = FALSE,
                                                     showOnHover = TRUE)) %>%
  addLegend(data = dispoly_new,
            position = "topright",
            colors = c("darkgreen","gray","black","white"),
            labels = c("Forest reserve", "No data collected yet", "Persistent mismatch in village name or boundaries", "Recorded count = zero"),
            title = "No data entry",
            opacity = 1) %>%

  addLegend(layerId= "Recorded Births since 2025-06-01",
            data = conpoly_new,
            position = "topright",
            pal = pal_villages_6,
            values = ~births,
            title = paste0("Total Recorded Births: ", nrow(vht_data_new[vht_data_new$Newborn == "Yes",])),
            opacity = 1) %>%

  addLegend(layerId= "Population Density (Births / km2)",
            data = conpoly_new,
            position = "topright",
            pal = pal_villages_6d,
            values = ~pop_density,
            title = "Population Density (Births / km2)",
            opacity = 1) %>%

  addLegend(layerId= "Fever Counts",
            data = fever_polys$continuous[!is.na(fever_polys$continuous$fever),],
            position = "topright",
            pal = pal_villages_7,
            values = ~fever,
            title = paste("Total Fever Counts:", sum(fever_polys$continuous$fever[complete.cases(fever_polys$continuous$fever)]), "<br>",
                          "Total Fever Incidence:", round(sum(fever_polys$continuous$fever[complete.cases(fever_polys$continuous$fever)]) / nrow(vht_data_new), digits = 4)),
            opacity = 1) %>%

  addLegend(layerId= "Spinal Defect Counts",
            data = mm_polys$continuous[!is.na(mm_polys$continuous$mm),],
            position = "topright",
            pal = pal_villages_8,
            values = 0:3,
            title = paste0("Total Spinal Defect Count: ", sum(as.numeric(mm_polys$continuous$mm[complete.cases(mm_polys$continuous$mm)]))),
            opacity = 1) %>%

  addLegend(layerId= "Fevers/Births (Log Scale)",
            data = log_fb_polys$continuous[!is.na(log_fb_polys$continuous$log_fever_over_births),],
            position = "topright",
            pal = pal_villages_9,
            values = ~log_fever_over_births,
            title = "Fevers/Births (Log Scale)",
            opacity = 1) %>%

  addLegend(layerId= "Referrals with Fever",
            data = fevrefs_polys$continuous[!is.na(fevrefs_polys$continuous$fevrefs),],
            position = "topright",
            pal = pal_villages_12,
            values = ~fevrefs,
            title = "Referrals with Fever",
            opacity = 1) %>%

  addLegend(layerId= "Total Referrals",
            data = referrals_polys$continuous[!is.na(referrals_polys$continuous$referrals),],
            position = "topright",
            pal = pal_villages_13,
            values = ~referrals,
            title = "Total Referrals",
            opacity = 1) %>%

  # All groups: display polygons with no data entry (discrete color palette)

  addPolygons(data = dispoly_new, options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_1(dispoly_new$Village), color = "gray", popup = paste
              ("Subcounty Name:", dispoly_new$Subcounty, "<br>",
                "Parish Name:", dispoly_new$Parish, "<br>",
                "Village Name:", dispoly_new$Village, "<br>",
                "Recorded Births since 2025-06-01:", dispoly_new$births),
              label = paste("Parish:", dispoly_new$Parish)) %>%

  # Group 1: Recorded Births

  addPolygons(data = conpoly_new, group = "Recorded Births since 2025-06-01", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6(conpoly_new$births), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_new$Subcounty, "<br>",
                "Parish Name:", conpoly_new$Parish, "<br>",
                "Village Name:", conpoly_new$Village, "<br>",
                "Recorded Births since 2025-06-01:", conpoly_new$births),
              label = paste("Parish:", conpoly_new$Parish)) %>%

  # Group 2: Population Density

  addPolygons(data = conpoly_new, group = "Population Density (Births / km2)", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_6d(conpoly_new$pop_density), color = "gray", popup = paste
              ("Subcounty Name:", conpoly_new$Subcounty, "<br>",
                "Parish Name:", conpoly_new$Parish, "<br>",
                "Village Name:", conpoly_new$Village, "<br>",
                "Population Density (Births / km2):", conpoly_new$pop_density),
              label = paste("Parish:", conpoly_new$Parish)) %>%

  # Group 2: Fever Counts

  # Continuous color palette

  addPolygons(data = fever_polys$continuous, group = "Fever Counts", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_7(fever_polys$continuous$fever), color = "gray", popup = paste
              ("Subcounty Name:", fever_polys$continuous$Subcounty, "<br>",
                "Parish Name:", fever_polys$continuous$Parish, "<br>",
                "Village Name:", fever_polys$continuous$Village, "<br>",
                "Fever Counts:", fever_polys$continuous$fever),
              label = paste("Parish:", fever_polys$continuous$Parish)) %>%

  # Discrete color palette

  addPolygons(data = fever_polys$discrete, group = "Fever Counts", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_2(fever_polys$discrete$Village), color = "gray", popup = paste
              ("Subcounty Name:", fever_polys$discrete$Subcounty, "<br>",
                "Parish Name:", fever_polys$discrete$Parish, "<br>",
                "Village Name:", fever_polys$discrete$Village, "<br>",
                "Fever Counts:", fever_polys$discrete$fever),
              label = paste("Parish:", fever_polys$discrete$Parish)) %>%



  # Group 4: Spinal Defect Counts Since Birth

  # Continuous color palette

  addPolygons(data = mm_polys$continuous, group = "Spinal Defect Counts", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_8(mm_polys$continuous$mm), color = "gray", popup = paste
              ("Subcounty Name:", mm_polys$continuous$Subcounty, "<br>",
                "Parish Name:", mm_polys$continuous$Parish, "<br>",
                "Village Name:", mm_polys$continuous$Village, "<br>",
                "Spinal Defect Counts:", mm_polys$continuous$mm),
              label = paste("Parish:", mm_polys$continuous$Parish)) %>%

  # Discrete color palette

  addPolygons(data = mm_polys$discrete, group = "Spinal Defect Counts", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_3(mm_polys$discrete$Village), color = "gray", popup = paste
              ("Subcounty Name:", mm_polys$discrete$Subcounty, "<br>",
                "Parish Name:", mm_polys$discrete$Parish, "<br>",
                "Village Name:", mm_polys$discrete$Village, "<br>",
                "Spinal Defect Counts:", mm_polys$discrete$mm),
              label = paste("Parish:", mm_polys$discrete$Parish)) %>%

  # Group 5: Fevers/Births (Log Scale)

  # Continuous color palette

  addPolygons(data = log_fb_polys$continuous, group = "Fevers/Births (Log Scale)", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_9(log_fb_polys$continuous$log_fever_over_births), color = "gray", popup = paste
              ("Subcounty Name:", log_fb_polys$continuous$Subcounty, "<br>",
                "Parish Name:", log_fb_polys$continuous$Parish, "<br>",
                "Village Name:", log_fb_polys$continuous$Village, "<br>",
                "Fevers/Births (Log Scale):", log_fb_polys$continuous$log_fever_over_births),
              label = paste("Parish:", log_fb_polys$continuous$Parish)) %>%

  # Discrete color palette

  addPolygons(data = log_fb_polys$discrete, group = "Fevers/Births (Log Scale)", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_4(log_fb_polys$discrete$Village), color = "gray", popup = paste
              ("Subcounty Name:", log_fb_polys$discrete$Subcounty, "<br>",
                "Parish Name:", log_fb_polys$discrete$Parish, "<br>",
                "Village Name:", log_fb_polys$discrete$Village, "<br>",
                "Fevers/Births (Log Scale):", "NA"),
              label = paste("Parish:", log_fb_polys$discrete$Parish)) %>%

  # Group 6: Referrals with Fever

  # Continuous color palette

  addPolygons(data = fevrefs_polys$continuous, group = "Referrals with Fever", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_12(fevrefs_polys$continuous$fevrefs), color = "gray", popup = paste
              ("Subcounty Name:", fevrefs_polys$continuous$Subcounty, "<br>",
                "Parish Name:", fevrefs_polys$continuous$Parish, "<br>",
                "Village Name:", fevrefs_polys$continuous$Village, "<br>",
                "Referrals with Fever:", fevrefs_polys$continuous$fevrefs),
              label = paste("Parish:", fevrefs_polys$continuous$Parish)) %>%

  # Discrete color palette

  addPolygons(data = fevrefs_polys$discrete, group = "Referrals with Fever", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_5b(fevrefs_polys$discrete$Village), color = "gray", popup = paste
              ("Subcounty Name:", fevrefs_polys$discrete$Subcounty, "<br>",
                "Parish Name:", fevrefs_polys$discrete$Parish, "<br>",
                "Village Name:", fevrefs_polys$discrete$Village, "<br>",
                "Referrals with Fever:", "NA"),
              label = paste("Parish:", fevrefs_polys$discrete$Parish)) %>%

  # Group 7: Total Referrals

  # Continuous color palette

  addPolygons(data = referrals_polys$continuous, group = "Total Referrals", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_13(referrals_polys$continuous$referrals), color = "gray", popup = paste
              ("Subcounty Name:", referrals_polys$continuous$Subcounty, "<br>",
                "Parish Name:", referrals_polys$continuous$Parish, "<br>",
                "Village Name:", referrals_polys$continuous$Village, "<br>",
                "Total Referrals:", referrals_polys$continuous$referrals),
              label = paste("Parish:", referrals_polys$continuous$Parish)) %>%

  # Discrete color palette

  addPolygons(data = referrals_polys$discrete, group = "Total Referrals", options = leafletOptions(pane = "data"), fillOpacity = 1, weight = 1.5, stroke = TRUE, fillColor = pal_villages_5b(referrals_polys$discrete$Village), color = "gray", popup = paste
              ("Subcounty Name:", referrals_polys$discrete$Subcounty, "<br>",
                "Parish Name:", referrals_polys$discrete$Parish, "<br>",
                "Village Name:", referrals_polys$discrete$Village, "<br>",
                "Total Referrals:", "NA"),
              label = paste("Parish:", referrals_polys$discrete$Parish)) %>%

    # Add subcounty and parish borders 
    { add_borders(., subcounty_borders[1:6], pane = "borders", weight = 6,show_label = TRUE, highlight = TRUE) } %>%
    { add_borders(., subcounty_borders[7:9], pane = "borders2", weight = 6,show_label = TRUE, highlight = TRUE) } %>%
    { add_borders(., parish_borders, pane = "borders", weight = 2) } %>%
  setView( lng = 33.22921, lat = 0.5724458, zoom = 11)
#*
#*#cleaning ----
