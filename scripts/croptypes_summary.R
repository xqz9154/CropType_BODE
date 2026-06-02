# summary crop type data (2017-2024)


library(pacman)
p_load(tidyverse,here, terra, sf)

# crop type classification table
crop_classification <- data.frame(
  code = c(0, 11, 12, 13, 14, 21, 22, 23, 30, 40, 50, 60, 71, 81, 82, 83, 90, 100, 111),
  de_name = c("no data", "Winterweizen", "Wintergerste", "Winterroggen", 
              "Sonstiges Wintergetreide", "Sommerweizen", "Sommergerste", 
              "Sommerhafer", "Mais", "Bohnen/Lupinen/Erbsen", "Kartoffeln",
              "Zuckerrüben", "Raps", "Klee/Luzerne", "Ackergras", "Grünland",
              "Wein", "Obst- und Feldgehölz", "Sonstige landwirtschaftliche Nutzung"),
  en_name = c("no data", "winter wheat", "winter barley", "winter rye",
              "other winter cereals", "spring wheat", "spring barley",
              "spring oat", "maize", "legumes", "potato", "sugar beet",
              "rapeseed", "clover/alfalfa", "arable grass", "permanent grassland",
              "vineyard", "fruit trees and other woody vegetation", 
              "other agricultural use")
)
# Function to process crop type data for a given year
process_crop_data <- function(year) {
  cat("Processing crop data for year:", year, "\n")
    
  # Read the pre-processed crop data 
  output_file <- here(paste0("data/processed/bode_cropType_10m_proj_", year, ".tif"))
  if (!file.exists(output_file)) {
    warning(paste("File does not exist:", output_file))
    return(NULL)
  }
  crop_types <- rast(output_file)
  # plot(crop_types)
  # Read lowland area
  lowland <- st_read(here("data/raw/lowland.shp"))
  # Ensure CRS match
  lowland <- st_transform(lowland, crs(crop_types))
  # Crop to lowland area with masking
  crop_types_lowland <- crop(crop_types, lowland, ext=TRUE)
  crop_types_lowland <- mask(crop_types_lowland, lowland)
  cat("Cropped and masked to lowland area\n")
  
  # Create spatial distribution plot
  jpeg(filename = here(paste0("outputs/figures/spatial_distribution_crops_", year, ".jpg")) , 
      width = 10, height = 8, units = "in", res = 300)
  plot(crop_types_lowland, main = paste("Spatial Distribution of Crop Types -", year))
  dev.off()
  cat("Created crop type spatial distribution plot for year", year, "\n")
  
  # Summarize crop types
  crop_values <- values(crop_types_lowland)
  crop_values <- na.omit(crop_values)
  crop_summary <- as.data.frame(table(crop_values))
  colnames(crop_summary) <- c("crop_type", "count")
  
  # Calculate area statistics for 25m × 25m pixels
  crop_summary <- crop_summary %>%
    mutate(
      crop_type = as.integer(as.character(crop_type)),
      # 25m × 25m = 625 m² = 0.0625 ha per pixel
      area_ha = count * 0.0625,
      percent_area = area_ha / sum(area_ha) * 100
    ) %>% 
    arrange(desc(area_ha))
  
  # Add crop classification information
  crop_summary <- crop_summary %>%
    left_join(crop_classification, by = c("crop_type" = "code"))
  # Add year column
  crop_summary$year <- year
   # Reorder columns
  crop_summary <- crop_summary %>%
    select(year, crop_type, de_name, en_name, count, area_ha, percent_area)

  print(paste("Summary for", year, ":"))
  print(crop_summary)
  # Write to CSV
  csv_output <- here(paste0("outputs/tables/crop_type_summary_lowland_", year, ".csv"))
  write_csv(crop_summary, csv_output)
  cat("Saved summary to:", csv_output, "\n\n")
   
  return(crop_summary)
}

# Process data for 2017-2024
years <- 2017:2024
all_summaries <- map_dfr(years, process_crop_data)

# save annual summary to csv file-------------------------------------------------------
annual_summary <- all_summaries %>%
    select(year, crop_type, de_name, en_name, area_ha, percent_area) %>%
    pivot_wider(
      id_cols = c(crop_type, de_name, en_name),
      names_from = year,
      values_from = c(area_ha, percent_area),
      names_glue = "{.value}_{year}"
    ) %>%
    arrange(desc(rowSums(select(., starts_with("area_ha")), na.rm = TRUE)))
annual_summary
write_csv(annual_summary, here("outputs/tables/crop_type_summary_combined_2017_2024.csv"))
cat("Combined summary saved to: outputs/tables/crop_type_summary_combined_2017_2024.csv\n")




# Create plot----------------------------------------------------------------------
# Convert crop_type to factor for proper coloring
# all_summaries$crop_type <- as.factor(all_summaries$crop_type)

# # Grouped bar plot
# Grouped_bar <- ggplot(all_summaries, aes(x = factor(year), y = area_ha, fill = crop_type)) +
#   geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
#   labs(
#     title = "Crop Type Area by Year (2020-2024)",
#     x = "Year",
#     y = "Area (ha)",
#     fill = "Crop Type"
#   ) +
#   theme_minimal() +
#   scale_fill_discrete(
#     labels = crop_classification$en_name[match(levels(as.factor(all_summaries$crop_type)), 
#                                                crop_classification$code)]
#   ) +
#   scale_y_continuous(labels = scales::comma)

# Calculate top 8 crops by total area across all years
top_8_crops_total <- all_summaries %>%
  group_by(crop_type) %>%
  summarise(total_area = sum(area_ha, na.rm = TRUE)) %>%
  arrange(desc(total_area)) %>%
  slice_head(n = 8) %>%
  pull(crop_type)

# Filter and create factor with proper ordering
all_summaries_top8 <- all_summaries %>%
  filter(crop_type %in% top_8_crops_total) %>%
  mutate(
    crop_type = factor(crop_type, levels = top_8_crops_total)
  )

# Create plot
Grouped_bar_top8 <- ggplot(all_summaries_top8, aes(x = factor(year), y = area_ha, fill = crop_type)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.7) +
  labs(
    title = "Top 8 Crop Types by Total Area (2020-2024)",
    subtitle = "Based on sum of area across all years",
    x = "Year",
    y = "Area (ha)",
    fill = "Crop Type"
  ) +
  theme_minimal() +
  scale_fill_discrete(
    labels = crop_classification$en_name[match(levels(all_summaries_top8$crop_type), 
                                               crop_classification$code)]
  ) +
  scale_y_continuous(labels = scales::comma) +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 9)
  )

print(Grouped_bar_top8)
 
ggsave(here("outputs/figures/crop_types_2017_2024_bar.jpeg"), 
       Grouped_bar_top8, width = 14, height = 8, dpi = 300)
cat("Grouped bar plot saved\n")


# Calculate year-to-year changes for top 8 crops
yearly_changes_top8 <- all_summaries_top8 %>%
  # Ensure data is sorted by crop_type and year
  arrange(crop_type, year) %>%
  group_by(crop_type) %>%
  mutate(
    # Absolute change from previous year
    area_change_abs = area_ha - lag(area_ha),
    
    # Percentage change from previous year
    area_change_pct = ifelse(lag(area_ha) != 0, 
                           (area_ha - lag(area_ha)) / lag(area_ha) * 100,
                           NA),
    
    # Cumulative change from first year
    cum_change_abs = area_ha - first(area_ha),
    
    # Cumulative percentage change from first year
    cum_change_pct =  cum_change_abs / first(area_ha) * 100
  ) %>%
  ungroup()


# Reorder columns
yearly_changes_top8 <- yearly_changes_top8 %>%
  select(year, crop_type, en_name, area_ha, 
         area_change_abs, area_change_pct,
         cum_change_abs, cum_change_pct)

# Print the results
cat("Year-to-year changes for top 8 crop types:\n")
print(yearly_changes_top8, n = Inf)

# Save to CSV
write_csv(yearly_changes_top8, 
          here("outputs/tables/top8_crops_yearly_changes_2020_2024.csv"))
 

cat("Processing complete for years 2017_2024!\n")