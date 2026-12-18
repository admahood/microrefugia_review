# Code from K Theunissen to generate figures 
# for the part "identifying microrefugia 
library(readxl)
library(tidyr)
library(ggplot2)
library(dplyr)
library(tidyverse)

# Stacked bar chart of climate metrics / variables / resolution / spatial extent / resolution  --------------------------------------------
#15.12.26

dat = read.csv("data/cleaned_and_merged_data___preliminary.csv")



## take only studies for microclimate refugia and exclude only review studies  -------------------------------
data_base = dat |> 
  separate_rows(refugia_term, sep = ",\\s*") |> 
  mutate(
    refugia_term = str_remove_all(refugia_term, "\\\""),
    refugia_term = str_trim(refugia_term),
    refugia_term = na_if(refugia_term, "NA")
  ) |> 
  filter(refugia_term %in% c(
    "microclimate refugia",
    "microrefugia",
    "microclimatic refugia",
    "climatic microrefugia",
    "hydrologic microrefugia",
    "climate microrefugia",
    "thermal microrefugia"
  )) |> 
  filter(framework != "Conceptual | Review")

unique(data_base$refugia_term)
# [1] "microclimate refugia"    "microrefugia"            "microclimatic refugia"  
# [4] "climatic microrefugia"   "climate microrefugia"    "hydrologic microrefugia"
# [7] "thermal microrefugia"
unique(data_base$framework)
# [1] "Empirical"                                     
# [2] "Modelling (empirical)"                         
# [3] "Modelling (theoretical)"                       
# [4] "Modelling (empirical), Empirical"              
# [5] "Conceptual | Review, Modelling (theoretical)"  
# [6] "Empirical, Modelling (empirical)"              
# [7] "Modelling (empirical), Modelling (theoretical)"

#data temporal aspect --------------------
temp_aspect = data_base |> 
  dplyr::select(article_id, framework,
                refugia_term,
                temporal_aspects)|>
  dplyr::mutate(
    temporal_cat = dplyr::case_when(
    is.na(temporal_aspects) ~ 'NA',
    temporal_aspects == "Future projections: forecasted microrefugia potential" ~ "Future",
    .default = "Present"
  )) #articles with micro and other  
unique(temp_aspect$temporal_cat)


#data spatial extent ----------------------

spatial_ext = data_base |> 
  dplyr::select(article_id, framework,
                refugia_term,
                spatial_extent)|> 
  separate_rows(spatial_extent, sep = ",\\s*") |> 
  # Remove escaped quotes
  mutate(spatial_extent = str_remove_all(spatial_extent, "\\\""),
         # remove white space
         spatial_extent = str_trim(spatial_extent),
         spatial_extent = ifelse(spatial_extent == "NA", NA, spatial_extent)) |> 
  filter(
    spatial_extent != "Not relevant" |
      is.na(spatial_extent)
  ) #remove "not relevant" but keep NA
  

#data spatial_res ---------------
spatial_res = data_base |> 
  dplyr::select(article_id, framework,
                refugia_term,
                spatial_resolution_modelling_rs_new) |> 
  separate_rows(spatial_resolution_modelling_rs_new, sep = ",\\s*") |> 
  # Remove escaped quotes
  mutate(resolution = str_remove_all(spatial_resolution_modelling_rs_new, "\\\""),
         # remove white space
         resolution = str_trim(spatial_resolution_modelling_rs_new),
         resolution = ifelse(spatial_resolution_modelling_rs_new == "NA", NA, spatial_resolution_modelling_rs_new)) |> 
  filter(
    resolution != "Not relevant" |
      is.na(resolution)
  ) #remove "not relevant" but keep NA
unique(spatial_res$resolution)

#data climate res ---------------------
clim_res <- data_base |> 
  dplyr::select(article_id, framework,
                refugia_term,
                temporal_aspects,
                climate_data_resolution_new)|> 
  separate_rows(climate_data_resolution_new, sep = ";\\s*") |> 
  # Remove escaped quotes
  mutate(resolution = str_remove_all(climate_data_resolution_new, "\\\""),
         # remove white space
         resolution = str_trim(climate_data_resolution_new),
         resolution = ifelse(climate_data_resolution_new == "NA", NA, climate_data_resolution_new)) |> 
  filter(
    resolution != "Not relevant" |
      is.na(resolution)
  ) |> 
  mutate(
    resolution = case_when(
      resolution %in% c("point measurement", "1 cm","50 cm","0.6 m") ~ "< 1 m",
      resolution %in% c("1 m","5 m") ~ "1-10 m",
      resolution %in% c("25 m","30 m") ~ "11-30 m",
      resolution %in% c("50 m", "100 m") ~ "31-100 m",
      resolution %in% c("180 m","250 m") ~ "101-500 m",
      resolution %in% c("800 m", "1000 m", "501-1000 m") ~ "501-1000 m",
      resolution %in% c("4000 m","5000 m") ~ "1001-5000 m",
      resolution %in% c("27 000 m","55 000 m") ~ "> 5001 m",
      TRUE ~ "NA"
    )
  )
 unique(clim_res$resolution) 
 
 
#data climate variables -------------------
 clim_var = data_base |> 
   dplyr::select(article_id, framework,
                 refugia_term,
                 climate_variable_recoded) |> 
   separate_rows(climate_variable_recoded, sep = ",\\s*") |> 
   # Remove escaped quotes
   mutate(climate_variable_recoded = str_remove_all(climate_variable_recoded, "\\\""),
          # remove white space
          climate_variable_recoded = str_trim(climate_variable_recoded),
          climate_variable_recoded = ifelse(climate_variable_recoded == "NA", NA, climate_variable_recoded))
 
#data climate metric ------------------------
 clim_metr = data_base |> 
   dplyr::select(article_id, framework,
                 refugia_term,
                 exposure_considered)|> 
   separate_rows(exposure_considered, sep = ",\\s*") |> 
   # Remove escaped quotes
   mutate(exposure_considered = str_remove_all(exposure_considered, "\\\""),
          # remove white space
          exposure_considered = str_trim(exposure_considered),
          exposure_considered = ifelse(exposure_considered == "NA", NA, exposure_considered))
 

#plot partim microrefugia---------------------

df_tempo_aspect <- temp_aspect |>
   mutate(temporal_cat = replace_na(as.character(temporal_cat), "NA")) |>
   count(temporal_cat, name = "n") |>
   mutate(prop = n / sum(n))

ordered_temp_asp <- c("Present","Future")

df_tempo_aspect <- df_tempo_aspect |>
   mutate(temporal_cat = factor(temporal_cat,
                              levels = c(ordered_temp_asp, "NA")))
 colors_temp_asp <- c(
   "Present" = "#93393E",
   "Future" = "#C66C71",
   "NA" = "grey70"
 )
 
 ##############################################
df_sp_ext <-  spatial_ext |>
  mutate(spatial_extent = replace_na(as.character(spatial_extent), "NA")) |>
  count(spatial_extent, name = "n") |>
  mutate(prop = n / sum(n))
 
ordered_sp_ext <- df_sp_ext |> 
  filter(spatial_extent != "NA") |>
  arrange(desc(prop)) |>
  pull(spatial_extent)

df_sp_ext <- df_sp_ext |>
  mutate(spatial_extent = factor(spatial_extent,
                                 levels = c(ordered_sp_ext, "NA")))
 
colors_spa_extent <- c(
  "local"       = "#006D2C",
  "regional"    = "#31A354",
  "continental" = "#78C679",
  "NA" = "grey70"
)
 

 #####################################
df_spa_res <- spatial_res|>
  mutate(resolution = replace_na(as.character(resolution), "NA")) |>
  count(resolution, name = "n") |>
  mutate(prop = n / sum(n))

ordered_spa_res <- c("< 1 m",
                     "1-10 m",
                     "11-30 m",
                     "31-100 m",
                     "101-500 m",
                     "501-1000 m",
                     "1001-5000 m",
                     "> 5001 m")

df_spa_res <- df_spa_res |>
  mutate(resolution = factor(resolution,
                      levels = c(ordered_spa_res, "NA")))

colors_res <- c(
  "< 1 m"        = "#08306B",
  "1-10 m"       = "#2171B5",
  "11-30 m"      = "#4292C6",
  "31-100 m"     = "#6BAED6",
  "101-500 m"    = "#9ECAE1",
  "501-1000 m"   = "#C6DBEF",
  "1001-5000 m"  = "#DEEBF7",
  "> 5001 m"     = "#F7FBFF",
  "NA"           = "grey70"
)

##################################################
df_clim_res <- clim_res |>
  mutate(resolution = replace_na(as.character(resolution), "NA")) |>
  count(resolution, name = "n") |>
  mutate(prop = n / sum(n))


ordered_clim_res <- c("< 1 m",
                     "1-10 m",
                     "11-30 m",
                     "31-100 m",
                     "101-500 m",
                     "501-1000 m",
                     "1001-5000 m",
                     "> 5001 m")

df_clim_res <- df_clim_res |>
  mutate(resolution = factor(resolution,
                            levels = c(ordered_clim_res, "NA")))

###############################################
df_clim_var <- clim_var |>
  mutate(climate_variable_recoded = replace_na(as.character(climate_variable_recoded), "NA")) |>
  count(climate_variable_recoded, name = "n") |>
  mutate(prop = n / sum(n))


ordered_clim_var <- df_clim_var |> 
  filter(climate_variable_recoded != "NA") |>
  arrange(desc(prop)) |>
  pull(climate_variable_recoded)

df_clim_var <- df_clim_var |>
  mutate(climate_variable_recoded = factor(climate_variable_recoded,
                                           levels = c(ordered_clim_var, "NA")))


colors_variables <- c(
  "Temperature" = "#454153",
  "Humidity" = "#615B7A",
  "Precipitation" = "#7D75A1",
  "Soil moisture"= "#998FC7",
  "Other" = "#B7A9E2",
  "Snow" = "#D4C2FC",
  "NA" = "grey70"
)


 ######################################################################
df_clim_me <- clim_metr |>
  mutate(
    exposure_considered = replace_na(as.character(exposure_considered), "NA"), #to put the NA on the right of the graph
    #merge microclimatic offset and modulation - buffering, amplification, decoupling
    exposure_considered = case_when(
      exposure_considered %in% c("Microclimate offset or buffering",
                                 "Microclimate offset (buffering",
                                 "amplification",
                                 "decoupling)") ~
        "Microclimate offset, buffering, amplification, decoupling",
      TRUE ~ exposure_considered
    )
  ) |>
  count(exposure_considered, name = "n") |>
  mutate(prop = n / sum(n))


ordered_metr <- df_clim_me |> 
  filter(exposure_considered != "NA") |>
  arrange(desc(prop)) |>
  pull(exposure_considered)

df_clim_me <- df_clim_me |>
  mutate(exposure_considered = factor(exposure_considered,
                                      levels = c(ordered_metr, "NA")))

colors_metric <- c(
  "CC magnitude" = "#7F3100",
  "Microclimate variability" = "#9A3B00",
  "Microclimate offset, buffering, amplification, decoupling" = "#A3452D",
  "Microclimate decoupling" = "#A05B4A",
  "CC velocity" = "#A06A5C",
  "Macroclimate variability" = "#B48F86",
  "NA" = "grey70"
)

panel_levels <- c("Temporal aspect",
                  "Spatial extent",
                  "Spatial resolution",
                  "Climate resolution",
                  "Climate variable", 
                  "Climate metric")


df_tempo_aspect <- df_tempo_aspect |> mutate(panel = factor("Temporal aspect",levels = panel_levels))
df_sp_ext <- df_sp_ext |> mutate(panel = factor("Spatial extent", levels = panel_levels))
df_spa_res <- df_spa_res |> mutate(panel = factor("Spatial resolution", levels = panel_levels))
df_clim_res <- df_clim_res |> mutate(panel = factor("Climate resolution",    levels = panel_levels))
df_clim_var <- df_clim_var |> mutate(panel = factor("Climate variable",  levels = panel_levels))
df_clim_me <- df_clim_me |> mutate(panel = factor("Climate metric",  levels = panel_levels))


library(scales)
library(ggnewscale)

p <- ggplot () + 
  
  #temporal aspect 
  geom_col(
    data = df_tempo_aspect, 
    aes(x= prop, y=" ", fill = temporal_cat),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_temp_asp, name = "Temporal aspect",
                    guide = guide_legend(reverse = F, order = 1)) +
  new_scale_fill() +
  
  #spatial extent
  geom_col(
    data = df_sp_ext, 
    aes( x= prop, y=" ", fill = spatial_extent),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_spa_extent, name = "Spatial extent",
                    guide = guide_legend(reverse = F, order = 1)) +
  new_scale_fill() +
  
  #spatial resolution 
  geom_col(
    data = df_spa_res, 
    aes( x= prop, y=" ", fill = resolution),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  
  #climate resolution 
  geom_col(
    data = df_clim_res, 
    aes( x= prop, y=" ", fill = resolution),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution",
                    guide = guide_legend(reverse = F, order = 2)) +
  new_scale_fill() +
  
  #climate metric
  
  geom_col(
    data = df_clim_me, 
    aes( x= prop, y=" ", fill = exposure_considered),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_metric, name = "Climate metrics",
                    guide = guide_legend(reverse = F, order = 4)) +
  new_scale_fill() +
  
  #climate variables 
  geom_col(
    data = df_clim_var,
    aes(x = prop, y =" ", fill = climate_variable_recoded),
    position = position_stack(reverse = T),
    width = 0.6,
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_variables, name = "Climate variables",
                    guide = guide_legend(reverse = F, order = 5)) +
  
  #all 
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.01))
  ) +
  labs(#title = "Climate metric and variables proportion",
    x = "Proportion (%)", y = NULL
  ) +
  theme_minimal(base_size = 8
  ) +
  theme(
    #plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    strip.text       = element_text(face = "bold", size = 8, hjust = 0.5),  # titres des panneaux
    legend.title     = element_text(face = "bold", size = 7),               # titres des légendes
    legend.text      = element_text(size = 6),                              # texte des légendes
    legend.key.size  = unit(0.3, "cm"),                                     # carrés de couleur
    legend.spacing.y = unit(0.1, "cm"),                                     # espace entre légendes
    axis.title.x     = element_text(size = 8),
    axis.text.x      = element_text(size = 7),
    axis.text.y      = element_blank(),
    axis.ticks.y     = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )



windows()
p
ggsave("out/figure_outline_GCB_partima.pdf", dpi = 700)


#data_future ------------------------------------
 
#plot partim future ------------------------------

  
dat_future = data_base |> 
  mutate(
    temporal_aspects = str_remove_all(temporal_aspects, "\\\""),
    temporal_aspects = str_trim(temporal_aspects),
    temporal_aspects = na_if(temporal_aspects, "NA")
  ) |> 
  filter(temporal_aspects %in% c(
    "Future projections: forecasted microrefugia potential"
  )) #nrow = 30


fut_spa_ext = dat_future |> 
  dplyr::select(article_id, framework,
                refugia_term,
                temporal_aspects,
                spatial_extent)|> 
  separate_rows(spatial_extent, sep = ",\\s*") |> 
  # Remove escaped quotes
  mutate(spatial_extent = str_remove_all(spatial_extent, "\\\""),
         # remove white space
         spatial_extent = str_trim(spatial_extent),
         spatial_extent = ifelse(spatial_extent == "NA", NA, spatial_extent)) |> 
  filter(
    spatial_extent != "Not relevant" |
      is.na(spatial_extent)
  ) #remove "not relevant" but keep NA


fut_spa_res = dat_future |> 
  dplyr::select(article_id, framework,
                refugia_term,
                temporal_aspects,
                spatial_resolution_modelling_rs_new) |> 
  separate_rows(spatial_resolution_modelling_rs_new, sep = ",\\s*") |> 
  # Remove escaped quotes
  mutate(resolution = str_remove_all(spatial_resolution_modelling_rs_new, "\\\""),
         # remove white space
         resolution = str_trim(spatial_resolution_modelling_rs_new),
         resolution = ifelse(spatial_resolution_modelling_rs_new == "NA", NA, spatial_resolution_modelling_rs_new)) |> 
  filter(
    resolution != "Not relevant" |
      is.na(resolution)
  ) #remove "not relevant" but keep NA
#unique(spatial_res$resolution)

fut_clim_res = dat_future |> 
  dplyr::select(article_id, framework,
                refugia_term,
                temporal_aspects,
                climate_data_resolution_new)  |> 
  mutate(
        resolution = replace(
          climate_data_resolution_new,
          climate_data_resolution_new %in% c("1000 m;25 m;50 cm",
                                         "1000 m;50 m;point measurement",
                                         "100 m;1000 m"),
        "501-1000 m"
    )  
  ) |>
  separate_rows(resolution, sep = ";\\s*") |> 
  # Remove escaped quotes
  mutate(resolution = str_remove_all(resolution, "\\\""),
         # remove white space
         resolution = str_trim(resolution),
         resolution = ifelse(resolution == "NA", NA, resolution)) |> 
  filter(
    resolution != "Not relevant" |
      is.na(resolution)
  )  |> 
  mutate(
    resolution = case_when(
      resolution %in% c("point measurement", "50 cm") ~ "<1 m",
      resolution %in% c("25 m","30 m") ~ "11-30 m",
      resolution %in% c("50 m", "100 m") ~ "31-100 m",
      resolution %in% c("250 m") ~ "101-500 m",
      resolution %in% c("800 m", "1000 m", "501-1000 m") ~ "501-1000 m",
      TRUE ~ NA_character_
    )
  )


#plot b_ future aspect ---------------
df_fu_sp_ext <- fut_spa_ext |>
  mutate(spatial_extent = replace_na(as.character(spatial_extent), "NA")) |>
  count(spatial_extent, name = "n") |>
  mutate(prop = n / sum(n))


ordered_fu_sp_ext <- c("local","regional","continental")

df_fu_sp_ext <- df_fu_sp_ext |>
  mutate(spatial_extent = factor(spatial_extent,
                                 levels = c(ordered_fu_sp_ext, "NA")))

colors_spa_extent <- c(
  "local"       = "#006D2C",
  "regional"    = "#31A354",
  "continental" = "#78C679",
  "NA" = "grey70"
)

#######################################################################-

df_fu_sp_res <- fut_spa_res |>
  mutate(resolution = replace_na(as.character(resolution), "NA")) |>
  count(resolution, name = "n") |>
  mutate(prop = n / sum(n))

ordered_spa_res <- c("< 1 m",
                      "1-10 m",
                      "11-30 m",
                      "31-100 m",
                      "101-500 m",
                      "501-1000 m",
                      "1001-5000 m",
                      "> 5001 m")

df_fu_sp_res <- df_fu_sp_res |>
  mutate(resolution = factor(resolution,
                      levels = c(ordered_spa_res, "NA")))

colors_res <- c(
  "< 1 m"        = "#08306B",
  "1-10 m"       = "#2171B5",
  "11-30 m"      = "#4292C6",
  "31-100 m"     = "#6BAED6",
  "101-500 m"    = "#9ECAE1",
  "501-1000 m"   = "#C6DBEF",
  "1001-5000 m"  = "#DEEBF7",
  "> 5001 m"     = "#F7FBFF",
  "NA"           = "grey70"
)

############################################################

df_fu_clim_res <- fut_clim_res|>
  mutate(resolution = replace_na(as.character(resolution), "NA")) |>
  count(resolution, name = "n") |>
  mutate(prop = n / sum(n))


df_fu_clim_res <- df_fu_clim_res |>
  mutate(resolution = factor(resolution,
                      levels = c(ordered_spa_res, "NA")))

##############################################################"-
panel_levels <- c("Spatial extent",
                  "Spatial resolution",
                  "Climate resolution")


df_fu_sp_ext <- df_fu_sp_ext |> mutate(panel = factor("Spatial extent",levels = panel_levels))
df_fu_sp_res <- df_fu_sp_res |> mutate(panel = factor("Spatial resolution", levels = panel_levels))
df_fu_clim_res <- df_fu_clim_res |> mutate(panel = factor("Climate resolution", levels = panel_levels))

library(ggnewscale)
library(scales)
p <- ggplot () + 
  
  #spatial extent
  geom_col(
    data = df_fu_sp_ext, 
    aes( x= prop, y=" ", fill = spatial_extent),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_spa_extent, name = "Spatial extent",
                    guide = guide_legend(reverse = F, order = 1)) +
  new_scale_fill() +
  
  #spatial resolution 
  geom_col(
    data = df_fu_sp_res, 
    aes( x= prop, y=" ", fill = resolution),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  
  #climate resolution 
  geom_col(
    data = df_fu_clim_res, 
    aes( x= prop, y=" ", fill = resolution),
    position = position_stack(reverse = T),
    width = 0.6, 
    colour = "grey30",
    linewidth = 0.3
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution",
                    guide = guide_legend(reverse = F, order = 2)) +
  new_scale_fill() +
  
  #all 
  facet_wrap(~panel, ncol = 1) +
  scale_x_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.01))
  ) +
  labs(#title = "Climate metric and variables proportion",
    x = "Proportion (%)", y = NULL
  ) +
  theme_minimal(base_size = 8
  ) +
  theme(
    #plot.title = element_text(face = "bold", size = 16, hjust = 0.5),
    strip.text       = element_text(face = "bold", size = 8, hjust = 0.5),  # titres des panneaux
    legend.title     = element_text(face = "bold", size = 7),               # titres des légendes
    legend.text      = element_text(size = 6),                              # texte des légendes
    legend.key.size  = unit(0.3, "cm"),                                     # carrés de couleur
    legend.spacing.y = unit(0.1, "cm"),                                     # espace entre légendes
    axis.title.x     = element_text(size = 8),
    axis.text.x      = element_text(size = 7),
    axis.text.y      = element_blank(),
    axis.ticks.y     = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )



windows()
p
ggsave("out/figure_outline_GCB_partimb.pdf", dpi = 700)


#article identifying future microrefugia with several resolution 
ids <- c("WOS:000394668800007",
         "WOS:001037783900001",
         "WOS:000406971800010")

test <- dat[dat$article_id %in% ids, ]

#OLD VERSION --------------------------
# read in xlsx - Adam: spatial extent and temporal 
d <-
  readxl::read_xlsx('Microrefugia literature review table - data collection.xlsx',
                    sheet = 1,
                    skip = 1) |>
  janitor::clean_names() |>
  dplyr::slice(2:999) |>
  dplyr::select(-2)

# create a vector of articles to exclude
post_hoc_exclusions <-
  d |>
  dplyr::filter(!is.na(exclude)) |>
  dplyr::pull(article_id)

# filter out both conceptual and post-hoc excluded articles
d_clean <- d |>
  dplyr::filter(!str_detect(framework, 'Concept'),
                !article_id %in% post_hoc_exclusions)


#deal with the multirow article 
nrow(d_clean) - length(unique(d_clean$article_id)) #8 rows with duplicate WOS  

n_occur <- data.frame(table(d_clean$article_id))
n_occur[n_occur$Freq > 1,] # 7 WOS with more than one row

#separate microrefugia term from the other terms 
term <- d_clean |>
  dplyr::select(refugia_term, article_id) |>
  tidyr::separate(refugia_term, into = c('w','x', 'y', 'z', 'a', 'b'), sep = '\\, ') |>
  tidyr::pivot_longer( c('w','x', 'y', 'z', 'a', 'b'))|>
  na.omit()|>
  mutate(value = str_to_lower(value)) |>
  dplyr::select(-name, refugia_term=value, article_id) |>
  dplyr::mutate(refugia_term = case_when(
    refugia_term == 'microrefugia' ~ 'micro\n(climate)\nrefugia',
    refugia_term == 'climate refugia' ~ 'climate\n(change)\nrefugia',
    refugia_term == 'climate change refugia' ~ 'climate\n(change)\nrefugia',
    refugia_term == 'microclimate refugia' ~ 'micro\n(climate)\nrefugia',
    refugia_term == 'microclimatic refugia' ~ 'micro\n(climate)\nrefugia',
    # refugia_term == 'thermal refugia' ~ 'thermal refugia',
    # refugia_term == 'thermal refuge' ~ 'thermal refugia',
    # refugia_term == 'thermal microrefugia' ~ 'thermal refugia',
    TRUE ~ 'Other'
  )) #articles with micro and other  

#article having 'micro\n(climate)\nrefugia' and "other -> just put 'micro\n(climate)\nrefugia'
#having one term per article but be careful while some articles have the same DOI 

term_summary <- term |>
  dplyr::group_by(article_id) |>
  dplyr::summarise(
    refugia_term = if (any(refugia_term == 'micro\n(climate)\nrefugia')) {
      'micro\n(climate)\nrefugia'
    } else if (any(refugia_term == "climate\n(change)\nrefugia")) {
      "climate\n(change)\nrefugia" 
    } else {
      'Other'
    },
    .groups = "drop"
  )

unique(term_summary$refugia_term)

#creating 3 categories for the temporal aspect 
temporal <- d_clean |>
  dplyr::select(temporal_aspects, article_id) |>
  tidyr::separate(temporal_aspects, into = c('w','x', 'y', 'z', 'a', 'b'), sep = '\\, ') |>
  tidyr::pivot_longer( c('w','x', 'y', 'z', 'a', 'b'))|>
  na.omit()|>
  mutate(value = str_to_lower(value)) |>
  dplyr::select(-name, temporal_aspects=value, article_id) |>
  dplyr::mutate(temporal_aspects = case_when(
    temporal_aspects == 'future projections: forecasted microrefugia potential' ~ 'future',
    temporal_aspects == 'na' ~ 'NA',
    temporal_aspects == 'future projections: forecasted climate refugia potential' ~ 'future',
    TRUE ~ 'present\ntrend\nevent'
  )) #articles with micro and other  


unique(temporal$temporal_aspects)
sum(is.na(temporal$temporal_aspects))
identical(as.character(d_clean$article_id),as.character(temporal$article_id))

d_clean2 <- cbind.data.frame(d_clean,"temporal" = temporal$temporal_aspects)
d_clean_maj <- merge(d_clean2, term_summary, by= "article_id", all= F) #more rows than term_summary while same WOS correspond to multiple article 


d_clean_maj <- d_clean_maj %>% 
  select(article_id,spatial_extent,temporal,"refugia" = refugia_term.y)

#  spatial and climate resolution 
d_res_clean <-   readxl::read_xlsx('Microrefugia literature review table - data collection.xlsx',
                                   sheet = "resolution_modelling+climate",
                                   skip = 1) |>
  janitor::clean_names() |>
  dplyr::slice(2:999) 
  

d_res_clean <- data.frame(
  article_id = d_res_clean$article_id,
  res_climate_clean = d_res_clean$climate_data_resolution_new, 
  res_spatial_clean = d_res_clean$spatial_resolution_modelling_rs_new
)  



##create the same categories for the spatial and the climate resolution -----------------
unique(d_res_clean$res_spatial_clean) #ok,no multiple resolution 
# [1] "> 5001 m"     "NA"           "Not relevant" "1001-5000 m"  "101-500 m"    "501-1000 m"  
# [7] "11-30 m"      "1-10 m"       "31-100 m"     "< 1 m" 

unique(d_res_clean$res_climate_clean) #57 categories,  multiple categories -> choose the finest resolution and create the same categorie as the spatial res

library(stringr)
categorize_resolution_min <- function(x){
  
  # NA and not relevant 
  if(is.na(x) || trimws(x) == "" || x == "NA") 
    return("NA")
  
  if(str_detect(tolower(x), "not relevant")) 
    return("Not relevant")
  
  # Separate for more than 1 spatial resolution 
  vals <- unlist(str_split(x, ";")) 
  
  nums <- sapply(vals, function(v){
    
    v <- trimws(v)
    
    if(tolower(v) == "point measurement")
      return(0.5) #to use min function 
    if(tolower(v) ==  "point measurements")
      return(0.5) #to use min function 
    if(v == "<1m")
      return(0.5)
    
    # numbre extration 
    num_str <- str_extract(v, "[0-9. ]+") 
    num_str <- gsub(" ", "", num_str)
    num <- as.numeric(num_str)
    
    if(is.na(num))
      return(NA)
    
    # unity  
    if(str_detect(v, "km"))
      num <- num * 1000
    
    if(str_detect(v, "cm"))
      num <- num / 100
    return(num)
  })
    
  nums <- nums[!is.na(nums)]
  
  if(length(nums) == 0)
    return(NA)
  
  min_num <- min(nums)
  
    # same classes as the spatial resolution 
    if(min_num < 1){
      "< 1 m"
    } else if(min_num <= 10){
      "1-10 m"
    } else if(min_num <= 30){
      "11-30 m"
    } else if(min_num <= 100){
      "31-100 m"
    } else if(min_num <= 500){
      "101-500 m"
    } else if(min_num <= 1000){
      "501-1000 m"
    } else if(min_num <= 5000){
      "1001-5000 m"
    } else{
      "> 5001 m"
    }
    
  }
  
d_res_clean$clim_res_touse <- sapply(d_res_clean$res_climate_clean, categorize_resolution_min)  
unique(d_res_clean$clim_res_touse)
d_res_clean$clim_res_touse #0

d_res_clean <- d_res_clean[,-2]


##Merge data frame ------------------------

df <- merge(d_clean_maj, d_res_clean, by= "article_id", all= F) #more rows than d_clean_maj due to same WOS in more than 1 row 

# DIFFERENCE BETWEEN MICROREFUGE AND CLIMATE REFUGIA 

##stacked bar chart ------------------- 
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggnewscale)

# order the different categories  
# spatial_extent, et temporal
master_levels <- c(
  "< 1 m", "1-10 m", "11-30 m", "31-100 m", "101-500 m",
  "501-1000 m", "1001-5000 m", "> 5001 m",
  "local", "regional", "continental", "global",
  "present\ntrend\nevent","future",
  "NA","Not relevant"
)


# difference between micro and climate refugia 
df_filtered <- df |>
  filter(refugia %in% c("climate\n(change)\nrefugia", "micro\n(climate)\nrefugia"))

df_long <- df_filtered |>
  select(refugia, spatial_extent, temporal, res_spatial_clean, clim_res_touse) |>
  pivot_longer(
    cols = c(spatial_extent, temporal, res_spatial_clean, clim_res_touse),
    names_to = "variable",
    values_to = "category",
    values_transform = list(category = as.character)  
  ) |>
  mutate(
    category = ifelse(is.na(category), "NA", category),
    category = factor(category, levels = master_levels)  # <-- l'ordre est appliqué ici
  )

#delete not relevant 
df_long <-  df_long |>
dplyr::filter(category != "Not relevant")  #not taken into account 

# proportion 
df_prop <- df_long |>
  count(refugia, variable, category, name = "n") |>
  group_by(refugia, variable) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

# legend preparation 
df_prop <- df_prop |>
  mutate(variable = factor(
    variable,
    levels = c("spatial_extent", "temporal", "res_spatial_clean", "clim_res_touse"),
    labels = c(
      "Spatial extent",
      "Temporal aspect",
      "Spatial resolution",
      "Climate resolution"
    )
  ))

colors_res <- c(
  "< 1 m"        = "#08306B",
  "1-10 m"       = "#2171B5",
  "11-30 m"      = "#4292C6",
  "31-100 m"     = "#6BAED6",
  "101-500 m"    = "#9ECAE1",
  "501-1000 m"   = "#C6DBEF",
  "1001-5000 m"  = "#DEEBF7",
  "> 5001 m"     = "#F7FBFF",
  "NA"           = "grey70",
  "Not relevant" = "grey30"
)

colors_extent <- c(
  "local"       = "#006D2C",
  "regional"    = "#31A354",
  "continental" = "#78C679",
  "global"      = "#C7E9C0",
  "NA"          = "grey60"
)

colors_tempo <- c(
  "future"    = "#C66C71",
  "present\ntrend\nevent" = "#93393E",
  "NA"          = "grey60"
)


p <- ggplot() +
  
  # -- Spatial extent --
  geom_col(
    data = filter(df_prop, variable == "Spatial extent"),
    aes(x = prop, y = refugia, fill = category)
  ) +
  scale_fill_manual(values = colors_extent, name = "Spatial extent",
                    guide = guide_legend(order = 1)) +
  new_scale_fill() +
  
  # -- Temporal aspect  --
  geom_col(
    data = filter(df_prop, variable == "Temporal aspect"),
    aes(x = prop, y = refugia, fill = category),
        position = position_stack(reverse = F)
  ) +
  scale_fill_manual(values =colors_tempo, name = "Temporal aspect",
                    guide = guide_legend(order = 2)) +
  new_scale_fill() +
  
  # -- climate and spatial resolution --
  geom_col(
    data = filter(df_prop, variable %in% c(
      "Spatial resolution",
      "Climate resolution"
    )),
    aes(x = prop, y = refugia, fill = category)
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution",
                    guide = guide_legend(order = 3)) +
  
  facet_wrap(~ variable, ncol = 1) +
  labs(x = "Proportion (%)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"))


#ggsave("out/id_ref_micro_vs_clim_ref_ve.png", dpi = 700)
ggsave("out/id_ref_micro_vs_clim_ref_ve.pdf", dpi = 700)


p <- ggplot() +
  
  # -- Temporal aspect  --
  geom_col(
    data = filter(df_prop, variable == "Temporal aspect"),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values =colors_tempo, name = "Temporal aspect") +
  new_scale_fill() +
  
  # -- Spatial extent --
  geom_col(
    data = filter(df_prop, variable == "Spatial extent"),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values = colors_extent, name = "Spatial extent") +
  new_scale_fill() +
  
  # -- climate and spatial resolution --
  geom_col(
    data = filter(df_prop, variable %in% c(
      "Spatial resolution",
      "Climate resolution"
    )),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution") +
  
  facet_wrap(~ refugia, ncol = 1) +
  labs(x = "Proportion (%)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"))

p


#ggsave("out/w_nr_id_ref_micro_vs_clim_ref.png", dpi = 700)


## focus on studies using micro refugia term and having future temporal aspect ----------

df_filt_mic_fu <- df_filtered %>%  
  filter(refugia %in% "micro\n(climate)\nrefugia"
         & temporal %in% "future") 
  

df_filt_mic_fu <- df_filt_mic_fu[,-3]
  
#stacked bar chart 
library(dplyr)
library(tidyr)
library(ggplot2)
library(ggnewscale)

# order the different categories  
# spatial_extent, et temporal
master_levels <- c(
  "< 1 m", "1-10 m", "11-30 m", "31-100 m", "101-500 m",
  "501-1000 m", "1001-5000 m", "> 5001 m",
  "local", "regional", "continental", "global",
  "NA","Not relevant"
)


# difference between micro and climate refugia 

df_long <- df_filt_mic_fu |>
  select(refugia, spatial_extent, res_spatial_clean, clim_res_touse) |>
  pivot_longer(
    cols = c(spatial_extent, res_spatial_clean, clim_res_touse),
    names_to = "variable",
    values_to = "category",
    values_transform = list(category = as.character)  
  ) |>
  mutate(
    category = ifelse(is.na(category), "NA", category),
    category = factor(category, levels = master_levels)  # <-- l'ordre est appliqué ici
  )

#delete not relevant 
df_long <-  df_long |>
  dplyr::filter(category != "Not relevant")  #not taken into account 

# proportion 
df_prop <- df_long |>
  count(refugia, variable, category, name = "n") |>
  group_by(refugia, variable) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

# legend preparation 
df_prop <- df_prop |>
  mutate(variable = factor(
    variable,
    levels = c("spatial_extent", "res_spatial_clean", "clim_res_touse"),
    labels = c(
      "Spatial extent",
      "Spatial resolution",
      "Climate resolution"
    )
  ))

colors_res <- c(
  "< 1 m"        = "#08306B",
  "1-10 m"       = "#2171B5",
  "11-30 m"      = "#4292C6",
  "31-100 m"     = "#6BAED6",
  "101-500 m"    = "#9ECAE1",
  "501-1000 m"   = "#C6DBEF",
  "1001-5000 m"  = "#DEEBF7",
  "> 5001 m"     = "#F7FBFF",
  "NA"           = "grey70",
  "Not relevant" = "grey30"
)

colors_extent <- c(
  "local"       = "#006D2C",
  "regional"    = "#31A354",
  "continental" = "#78C679",
  "global"      = "#C7E9C0",
  "NA"          = "grey60"
)





p <- ggplot() +
  
  # -- Spatial extent --
  geom_col(
    data = filter(df_prop, variable == "Spatial extent"),
    aes(x = prop, y = " ", fill = category)
  ) +
  scale_fill_manual(values = colors_extent, name = "Spatial extent",
                    guide = guide_legend(order = 1)) +
  new_scale_fill() +
  

  # -- climate and spatial resolution --
  geom_col(
    data = filter(df_prop, variable %in% c(
      "Spatial resolution",
      "Climate resolution"
    )),
    aes(x = prop, y = " ", fill = category)
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution",
                    guide = guide_legend(order = 3)) +
  
  facet_wrap(~ variable, ncol = 1) +
  labs(title = "Spatial extent and spatial/climate resolution concerning microrefugia projected in the future",
       x = "Proportion (%)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"),
        plot.title = element_text(face = "bold", size = 14, hjust = 0))


p
windows()
ggsave("out/id_ref_micro_forcasted.png", dpi = 700)


















p <- ggplot() +
  
  # -- Temporal aspect  --
  geom_col(
    data = filter(df_prop, variable == "Temporal aspect"),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values =colors_tempo, name = "Temporal aspect") +
  new_scale_fill() +
  
  # -- Spatial extent --
  geom_col(
    data = filter(df_prop, variable == "Spatial extent"),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values = colors_extent, name = "Spatial extent") +
  new_scale_fill() +
  
  # -- climate and spatial resolution --
  geom_col(
    data = filter(df_prop, variable %in% c(
      "Spatial resolution",
      "Climate resolution"
    )),
    aes(x = prop, y = variable, fill = category)
  ) +
  scale_fill_manual(values = colors_res, name = "Resolution") +
  
  facet_wrap(~ refugia, ncol = 1) +
  labs(x = "Proportion (%)", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(strip.text = element_text(face = "bold"))

p


ggsave("out/w_nr_id_ref_micro_vs_clim_ref.png", dpi = 700)






















# old graphs 
## a) Micro refugia papers have finer spatial resolution and smaller spatial extent ---------

"donnut chart"


data <- d_clean_maj_long %>% 
  dplyr::select(
    article_id_1 = article_id_1,
    refugia_term = refugia_term.y,
    year = year,
    species = species_clean, 
    res_climate = cli_res_cat, 
    res_spatial = res_spatial_clean, 
    spatial_ext = spatial_extent
  ) 

data <- data %>%
  pivot_longer(
    cols = c(res_climate,res_spatial,spatial_ext),
    names_to = "variable",
    values_to = "category")
    

library(dplyr)

#calcul of the proportion 
donut_data <- data %>% 
  dplyr::filter(category != "Not relevant") %>%  #not taken into account 
  group_by(refugia_term, variable, category) %>%
  summarise(n = n(), .groups = "drop") %>%
  group_by(refugia_term, variable) %>%
  mutate(
    proportion = n / sum(n)
  )

#value of the ring 
donut_data <- donut_data %>%
  mutate(
    ring = case_when(
      variable == "res_spatial" ~ 1,
      variable == "res_climate" ~ 2,
      variable == "spatial_ext" ~ 3
    )
  )


#to sort the legend 
donut_data <- donut_data %>%
  mutate(
    category = factor(
      category,
      levels = c(
        "< 1 m",
        "1-10 m",
        "11-30 m",
        "31-100 m",
        "101-500 m",
        "501-1000 m",
        "1001-5000 m",
        "> 5001 m",
        "local",
        "regional",
        "continental",
        "global",
        #"Not relevant",
        "NA"
        
      )
    )
  )

#cumsum of the position to create the donut 
donut_data <- donut_data %>%
  group_by(refugia_term, variable) %>%
  arrange(category) %>%
  mutate(
    ymax = cumsum(proportion),
    ymin = lag(ymax, default = 0)
  )

colors_resolution <- c(
  "< 1 m"       = "#08306B",
  "1-10 m"      = "#2171B5",
  "11-30 m"     = "#4292C6",
  "31-100 m"    = "#6BAED6",
  "101-500 m"   = "#9ECAE1",
  "501-1000 m"  = "#C6DBEF",
  "1001-5000 m" = "#DEEBF7",
  "> 5001 m"    = "#F7FBFF",
  "NA" = "grey60"
)

colors_extent <- c(
  "local"       = "#006D2C",
  "regional"    = "#31A354",
  "continental" = "#78C679",
  "global"      = "#C7E9C0", 
  "NA"= "grey60"
)


library(ggnewscale)

ggplot() +
  
  # Anneaux 1 & 2 : résolution spatiale et climatique
  geom_rect(
    data = donut_data %>% dplyr::filter(ring %in% c(1, 2)),
    aes(ymin = ymin, ymax = ymax, xmin = ring - 0.45, xmax = ring + 0.45, fill = category),
    colour = "white", linewidth = 0.4
  ) +
  scale_fill_manual(
    values = colors_resolution,
    name = "Spatial & climate\nresolution",
    drop = FALSE
  ) +
  new_scale_fill() +   # <- réinitialise l'échelle de couleur pour la couche suivante
  
  # Anneau 3 : étendue spatiale
  geom_rect(
    data = donut_data %>% dplyr::filter(ring == 3),
    aes(ymin = ymin, ymax = ymax, xmin = ring - 0.45, xmax = ring + 0.45, fill = category),
    colour = "white", linewidth = 0.4
  ) +
  scale_fill_manual(
    values = colors_extent,
    name = "Spatial extent",
    drop = FALSE
  ) +
  coord_polar(theta = "y") +
  
  
  facet_wrap(~refugia_term) +
  theme_void() +
 
  theme(
    strip.text = element_text(size = 16, face = "bold"),   
    legend.title = element_text(size = 14, face = "bold"), 
    legend.text = element_text(size = 12),                
    legend.key.size = unit(0.8, "cm"),
    panel.background = element_rect(fill = "white", colour = NA),
    plot.background = element_rect(fill = "white", colour = NA),
    legend.background = element_rect(fill = "white", colour = NA)
  )



ggsave("out/donut_resolution.png")



## b) plot resolution depending on the year of publication ---------------
"scatter plot with Y category"

library(dplyr)
library(ggplot2)

data <- d_clean_maj_long %>% 
  dplyr::select(
    article_id_1 = article_id_1,
    refugia_term = refugia_term.y,
    year = year,
    res_climate = cli_res_cat
  )

data_2 <- data %>% 
  distinct(article_id_1, year, res_climate,refugia_term) #delete row containing the same information 
  
  
  
  
d_plot2_mic_ref <- data_2 %>%
  filter (refugia_term=="micro\n(climate)\nrefugia") %>% 
  mutate(
    res_climate = factor(
      res_climate,
      levels = c( #to fix the order 
        "< 1 m",
        "1-10 m",
        "11-30 m",
        "31-100 m",
        "101-500 m",
        "501-1000 m",
        "1001-5000 m",
        "> 5001 m",
        "point measurement",
        "NA",
        "Not relevant"
      )
    )
  )

d_plot2_other <- data_2 %>%
  filter (refugia_term=="Other") %>% 
  mutate(
    res_climate = factor(
      res_climate,
      levels = c(
        "< 1 m",
        "1-10 m",
        "11-30 m",
        "31-100 m",
        "101-500 m",
        "501-1000 m",
        "1001-5000 m",
        "> 5001 m",
        "point measurement",
        "NA",
        "Not relevant"
      )
    )
  )



ggplot(
  d_plot2,
  aes(
    x = year,
    y = res_climate)) +
  
  geom_point(
    size = 2,
    alpha = 0.4
  ) +
  theme_classic(base_size = 16) +
  
  labs(
    x = "Publication year",
    y = "Climate resolution")


ggplot(
  d_plot2,
  aes(
    x = year,
    y = res_climate)) +
  geom_jitter(  #avoid superposition 
    width = 0.3,
    height = 0.15,
    size = 3,
    alpha = 0.6
  ) +
  theme_classic(base_size = 16)

#-> not the best to visualize. 

### b) bar plot: -----------

"micrerefugia term"
d_prop <- d_plot2_mic_ref %>%
  count(year, res_climate) %>%  
  group_by(year) %>%
  mutate(prop = n/sum(n)) %>% 
  arrange(year, desc(res_climate)) %>% #order of the geom_col
  mutate(
    ymax = cumsum(prop),
    ymin = lag(ymax, default = 0),
    label_y = (ymax + ymin) / 2          # put n inside each categories of the barplot
  ) %>%
  ungroup()


ggplot(
  d_prop,
  aes(
    x = year,
    y = prop,
    fill = res_climate
  )
) +
  
  geom_col() +
  
  geom_text(
    aes(
      y = label_y,
      label = n
    ),
    size = 3,
    color = "black"
  ) +
  
  scale_fill_manual(
    values = c(
      "< 1 m"        = "#08306B",
      "1-10 m"       = "#2171B5",
      "11-30 m"      = "#4292C6",
      "31-100 m"     = "#6BAED6",
      "101-500 m"    = "#9ECAE1",
      "501-1000 m"   = "#C6DBEF",
      "1001-5000 m"  = "#DEEBF7",
      "> 5001 m"     = "#F7FBFF",
      "NA"           = "grey70",
      "Not relevant" = "grey30"
    )
  ) +
  # geom_text(
  #   aes(
  #     y = label_y,
  #     label = n
  #   ),
  #   size = 3,
  #   color = "black"
  # ) + 
  theme_classic(base_size = 16) +
  
  labs(
    title = "Microrefugia",
    x = "Publication year",
    y = "Proportion of studies",
    fill = "Climate resolution"
  )

ggsave("out/res_by_year_micref.png")

"other term"
d_prop <- d_plot2_other %>%
  count(year, res_climate) %>%  
  group_by(year) %>%
  mutate(prop = n/sum(n)) %>% 
  arrange(year, desc(res_climate)) %>% #order of the geom_col
  mutate(
    ymax = cumsum(prop),
    ymin = lag(ymax, default = 0),
    label_y = (ymax + ymin) / 2          # put n inside each categories of the barplot
  ) %>%
  ungroup()


ggplot(
  d_prop,
  aes(
    x = year,
    y = prop,
    fill = res_climate
  )
) +
  
  geom_col() +
  
  geom_text(
    aes(
      y = label_y,
      label = n
    ),
    size = 3,
    color = "black"
  ) +
  
  scale_fill_manual(
    values = c(
      "< 1 m"        = "#08306B",
      "1-10 m"       = "#2171B5",
      "11-30 m"      = "#4292C6",
      "31-100 m"     = "#6BAED6",
      "101-500 m"    = "#9ECAE1",
      "501-1000 m"   = "#C6DBEF",
      "1001-5000 m"  = "#DEEBF7",
      "> 5001 m"     = "#F7FBFF",
      "NA"           = "grey70",
      "Not relevant" = "grey30"
    )
  ) +
  # geom_text(
  #   aes(
  #     y = label_y,
  #     label = n
  #   ),
  #   size = 3,
  #   color = "black"
  # ) + 
  theme_classic(base_size = 16) +
  
  labs(
    title = "Other terms",
    x = "Publication year",
    y = "Proportion of studies",
    fill = "Climate resolution"
  )

ggsave("out/res_by_year_other.png")







