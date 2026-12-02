# UPR Health Explorer
# Author: Anshu Uppal

# 1. SETUP: LOAD LIBRARIES AND DATA =========================================
if (!require("pacman")) install.packages("pacman")

# Load packages
pacman::p_load(
  shiny,
  bslib, # Modern UI for Shiny dashboard
  here,
  dplyr, forcats, ggplot2, magrittr, readr, readxl, stringr, tibble, tidyr, lubridate,
  ggnewscale,
  ggtext, # allow dynamically wrapped plot titles
  janitor,
  DT, # interactive tables
  openxlsx, # download as xlsx
  sf, # mapping features
  # necountries,
  patchwork,
  # pdftools,
  tinytex,
  plotly,
  leaflet
  # quarto
)

# tinytex::install_tinytex()

## Data ---------------------------------------------------------------
source(here("code", "external_data_GBD.R"))

# Read in pre-processed datasets
# output/sdg_data_app.rds is the slim, already-cleaned version built by
# code/04_prepare_app_data.R (loads ~4x faster). Fall back to the full file if it is missing.
if (file.exists(here("output", "sdg_data_app.rds"))) {
  sdg_data <- readRDS(here("output", "sdg_data_app.rds"))
} else {
  sdg_data <- readRDS(here("output", "UHRI_UPR_classified.rds")) |> 
    filter(!is.na(response_upr)) |>          # Japan's response text + Micronesia's pledges
    mutate(response_upr = fct_recode(response_upr, 
                                     "Noted" = "Partially supported"),
           response_upr = fct_relevel(response_upr, "Noted")) |> 
    droplevels()
}
state_geo <- readRDS(here("output", "state_geo_enhanced.rds"))
nearest_neighbors_list <- readRDS(here("output", "nearest_neighbors_list.rds"))
source(here("code", "theme_labels.R"))
theme_labels <- theme_labels |> 
  filter(!variable %in% c(
    "SRHR", "health_related", "SOCED",
    "essential_medicines","TB_malaria", "NTD","vaccinations"
  ))

sdg_data <- sdg_data |> select(-any_of(c("SRHR", "SRHR_any", "Communicable_combined", "SOCED",
                                         "essential_medicines","TB_malaria", "abortion_maternal",
                                         "NTD","vaccinations")))

# Loop through API-generated files
for (file_name in list.files(path = here("data", "API_data"), pattern = "\\.rds$")) {
  object_name <- gsub("\\.rds$", "", file_name)
  assign(object_name, readRDS(here("data", "API_data", file_name)))
}

# Make a vertical line that cuts the mapping geometries, for adjusting the maps to allow for shifting the center to the Pacific region
polygon_shift <- st_polygon(x = list(rbind(
  c(-0.000001, 90),
  c(0, 90),
  c(0, -90),
  c(-0.000001, -90),
  c(-0.000001, 90)
))) %>%
  st_sfc() %>%
  st_set_crs(4326)

# A helper function from utils.R for the app to run standalone
relabel_na <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- "No data"
  factor(x)
}

map_insetting <- function(
    p1, 
    plot_dat,
    bbox_SUR_region_dynamic, bbox_sur, sur_area, 
    p_title_text="Update this text", 
    p_caption_text = "Update this text",
    title_size=14, title_margin=17,
    caption_size=14
) {
  p2 <- p1 + 
    geom_sf(
      # data=plot_dat, 
      color="grey80", fill="transparent")+
    coord_sf(
      # expand = FALSE,
      xlim = c(bbox_SUR_region_dynamic[[1]],bbox_SUR_region_dynamic[[3]]),
      ylim = c(bbox_SUR_region_dynamic[[2]], bbox_SUR_region_dynamic[[4]])
      
      # Alternative mapping centered on the selected State
      # xlim = c(max(-180, bbox_selected_SUR()[[1]] - 20), min(180, bbox_selected_SUR()[[3]] + 20)),
      # ylim = c(max(-55.67295, bbox_selected_SUR()[[2]] - 20), min(83.6341, bbox_selected_SUR()[[4]] + 20))
    )+
    geom_rect(
      aes(
        xmin = bbox_sur["xmin"] - 0.7,
        xmax = bbox_sur["xmax"] + 0.7,
        ymin = bbox_sur["ymin"] - 0.7,
        ymax = bbox_sur["ymax"] + 0.7
      ),
      fill = "transparent",
      color = "red",
      linewidth = 0.5
    )
  
  p3 <- p1 + guides(fill="none")+
    ggnewscale::new_scale_fill()+ 
    geom_sf(
      # data=plot_dat, 
      aes(geometry=polygon, fill = selected_sur),
      color = "transparent")+ 
    scale_fill_manual(values=c("transparent", "white"))+
    # scale_linewidth_manual(values = c(0.2, 0.1)) +
    coord_sf(
      expand=FALSE,
      xlim = c(bbox_sur[[1]]-.11, bbox_sur[[3]]+.11),
      ylim = c(bbox_sur[[2]]-.11, bbox_sur[[4]]+.11)
    ) +
    theme_void()+
    theme(
      panel.background = element_rect(fill="white"), 
      panel.border = element_rect(color = "red")
    )+
    geom_rect(
      aes(
        xmin = bbox_sur["xmin"]-.1,
        xmax = bbox_sur["xmax"]+.1,
        ymin = bbox_sur["ymin"]-.1,
        ymax = bbox_sur["ymax"]+.1
      ),
      fill = "transparent",
      color = "red",
      linewidth = 0.5
    )+
    guides(fill = "none") +
    labs(
      # subtitle = "(map zoom)", 
      caption = NULL)
  
  p_title <- plot_annotation(
    title = p_title_text,
    caption = p_caption_text,
    theme = theme(
      plot.background = element_rect(color = "#1c164d", fill=NA),
      plot.title = element_textbox_simple(
        size = title_size,
        margin = margin(t = title_margin, b = title_margin, r=0, l=0, unit = "pt")
      ),
      plot.caption = element_textbox_simple(
        size = caption_size, halign = 0.5,
        margin = margin(t = 10, b = 2, r=0, l=0, unit = "pt")
      )
    )
  )
  
  # Calculate Inset dimensions for lower left
  a<-ggplot_build(p2)
  b<-ggplot_build(p3)
  multiplier_a <- abs(a$layout$coord$limits$x[1]-a$layout$coord$limits$x[2])/abs(a$layout$coord$limits$y[1]-a$layout$coord$limits$y[2])
  multiplier_b <- abs(b$layout$coord$limits$x[1]-b$layout$coord$limits$x[2])/abs(b$layout$coord$limits$y[1]-b$layout$coord$limits$y[2])
  
  area_a <- abs(a$layout$coord$limits$x[1]-a$layout$coord$limits$x[2])*abs(a$layout$coord$limits$y[1]-a$layout$coord$limits$y[2])
  area_b <- abs(b$layout$coord$limits$x[1]-b$layout$coord$limits$x[2])*abs(b$layout$coord$limits$y[1]-b$layout$coord$limits$y[2])
  
  key_dim <- 0.3/(multiplier_a/multiplier_b)
  inset_dimensions <- if(multiplier_b<=3){c(0,0,key_dim,key_dim*multiplier_a/multiplier_b)}else{c(0,0,key_dim*multiplier_a/multiplier_b,0.2)}
  
  if (
    # sur_area > 11^11 | 
    area_b > 0.02*area_a
  ) {
    p2 + p_title
  } else {
    p2 + inset_element(p3, inset_dimensions[1], inset_dimensions[2],inset_dimensions[3],inset_dimensions[4]) + p_title
  }
}

leaflet_function <- function(data, pal_object, fill_outcome, hover_labels, legend_title = "Legend text", 
                             coord_selected_SUR, zoom_level, legend_type = "factor", bins_num = 10,
                             lock_center = TRUE){
  map <- leaflet(data = data) |>
    setView(lng = coord_selected_SUR[[1]][1], lat = coord_selected_SUR[[1]][2], zoom = zoom_level) %>%
    addPolygons(
      fillColor = ~pal_object(data[[fill_outcome]]),
      weight = 1, opacity = 1, color = "grey", dashArray = "3",
      fillOpacity = 0.9,
      highlightOptions = highlightOptions(weight = 2, color = "#666", dashArray = "", fillOpacity = 1, bringToFront = FALSE),
      label = hover_labels,
      labelOptions = labelOptions(style = list("font-weight" = "normal", padding = "3px 8px"), textsize = "15px", direction = "auto")
    ) |> 
    addPolygons(
      data = data |> filter(selected_sur == TRUE),
      fill = FALSE, color = "red", weight = 3, opacity = 1,
      options = pathOptions(clickable = FALSE)
    )|> 
    addLegend(pal = pal_object, values = ~data[[fill_outcome]], opacity = 0.7, bins = bins_num,
              title = legend_title, position = "bottomright")
  
  if (lock_center) {
    map <- map |> htmlwidgets::onRender("
      function(el, x) {
        var map = this;
        var lockedCenter = map.getCenter();
        map.on('zoomend', function() {
          map.panTo(lockedCenter, { animate: true });
        });
      }
    ")
  }
  
  map
}

# Latest value per country from a GHO-shaped table (COUNTRY, YEAR, NumericValue),
# joined to the map geometry the same way as the other leaflet maps.
latest_by_country_sf <- function(data, geo, selected) {
  data |>
    ungroup() |>
    filter(!is.na(COUNTRY), !is.na(NumericValue)) |>
    group_by(COUNTRY) |>
    slice_max(order_by = YEAR, n = 1, with_ties = FALSE) |>
    ungroup() |>
    right_join(geo, by = join_by(COUNTRY == iso3)) |>
    mutate(selected_sur = case_when(country == selected ~ TRUE, .default = FALSE)) |>
    st_as_sf() |>
    st_set_geometry("polygon")
}

# Selected State + its 5 nearest neighbours, matched on ISO3 (robust to naming
# differences between sources), with the State's name from state_geo.
neighbors_trend_data <- function(data, selected) {
  names_tbl <- state_geo |> st_drop_geometry() |> distinct(country, iso3)
  keep <- c(selected, nearest_neighbors_list[, selected][1:5])
  data |>
    ungroup() |>
    filter(!is.na(NumericValue)) |>
    inner_join(names_tbl, by = join_by(COUNTRY == iso3)) |>
    filter(country %in% keep) |>
    mutate(
      selected_sur = factor(if_else(country == selected, selected, "Other"),
                            levels = c(selected, "Other")),
      country = fct_relevel(factor(country), selected)
    )
}

# Same look as the "Trends vs. Neighbors" plots on the Maternal health pages.
# series = optional column to draw several lines per panel (e.g. data source).
build_neighbors_trend_plot <- function(dat, title, y_lab, num_cols = 3,
                                       series = NULL, series_colours = NULL) {
  if (is.null(series)) {
    hline_data <- dat |> group_by(country) |> filter(YEAR == min(YEAR)) |> ungroup()
    p <- ggplot(dat, aes(x = YEAR, y = NumericValue)) +
      geom_line(lwd = 1.5, aes(color = selected_sur)) +
      geom_point(aes(color = selected_sur), size = 2.5) +
      geom_hline(data = hline_data, aes(yintercept = NumericValue), lty = 2) +
      scale_color_manual(values = c("tomato3", "grey30")) +
      guides(color = "none")
  } else {
    p <- ggplot(dat, aes(x = YEAR, y = NumericValue, color = .data[[series]])) +
      geom_line(lwd = 1.2) +
      geom_point(size = 2) +
      scale_color_manual(values = series_colours) +
      theme(legend.position = "bottom")
  }
  p +
    labs(title = title, x = NULL, y = y_lab, color = NULL) +
    scale_x_continuous(breaks = scales::breaks_pretty(3)) +
    facet_wrap(. ~ country, ncol = num_cols) +
    theme_bw() +
    theme(
      panel.grid.minor.y = element_blank(),
      legend.position = "bottom",
      legend.text = element_text(size = 12),
      plot.title = ggtext::element_textbox_simple(margin = margin(t = 5, b = 10, unit = "pt"))
    )
}

## UPR helper functions ------------------------------------------
# Shared logic for the "UPR recommendations" pages (By Region / By State).
# Each behavior is defined once here and parameterized by the filtered dataset
# (filtered_upr_region() or filtered_upr()) and the page's title input.

# Themes excluded from the theme-level plots (most are also dropped from
# sdg_data and theme_labels at load time; "health_related" is the overall flag)
upr_excluded_themes <- c(
  "SRHR", "health_related", "SOCED",
  "essential_medicines", "TB_malaria", "NTD", "vaccinations"
)

# Count Supported/Noted recommendations per theme (optionally per cycle) and
# compute the percentages and "N (% supported)" labels used by the bar charts.
#
# One pass: turn each theme column into a logical (tagged with the theme or
# not), pivot to long, then count tagged/untagged per response (per cycle),
# per theme. Themes are ordered by total tagged count, ties broken by the
# original column order.
summarise_upr_themes <- function(data, by_cycle = FALSE) {
  # Theme columns, in document order (used to break ties in the theme ranking)
  theme_cols <- names(dplyr::select(data, health_related:other_health_related))
  
  prepped <- data |>
    mutate(
      response_upr = fct_relevel(response_upr, "Noted"),
      across(all_of(theme_cols), ~ .x != "Other")   # TRUE = tagged with the theme
    )
  
  if (by_cycle) {
    prepped    <- mutate(prepped, cycle2 = fct_recode(
      cycle, "1" = "Cycle 1", "2" = "Cycle 2", "3" = "Cycle 3", "4" = "Cycle 4"))
    id_cols    <- c("cycle", "cycle2", "response_upr")
    stat_group <- c("cycle2", "theme")
  } else {
    id_cols    <- "response_upr"
    stat_group <- "theme"
  }
  
  prepped |>
    select(all_of(c(id_cols, theme_cols))) |>
    pivot_longer(all_of(theme_cols), names_to = "theme", values_to = "tagged") |>
    # n = recommendations tagged with the theme; n_other = untagged
    group_by(across(all_of(c(id_cols, "theme")))) |>
    summarise(n = sum(tagged), n_other = sum(!tagged), .groups = "drop") |>
    group_by(across(all_of(stat_group))) |>
    mutate(
      n_tot       = sum(n) + sum(n_other),   # total recommendations in the group
      n_tot_theme = sum(n),                  # recommendations tagged with the theme
      perc        = n / n_tot * 100,
      perc_theme  = n_tot_theme / n_tot * 100,
      # "(% supported)" label: share of this response among recs that got a
      # response (Supported/Noted); blank when there is no response or no recs
      n_sup = paste0("(", sprintf("%1.0f",
                                  n / sum(n[response_upr %in% c("Supported", "Noted")]) * 100), "%)"),
      n_sup = case_when(
        response_upr == "Response not available" ~ "",
        n_tot_theme == 0 ~ "",
        n_sup == "(NaN%)" ~ "",
        .default = n_sup)
    ) |>
    ungroup() |>
    filter(!theme %in% upr_excluded_themes) |>
    left_join(theme_labels, by = c("theme" = "variable")) |>
    # keep an English and a French label; fall back to the raw variable name
    mutate(theme_label    = coalesce(theme_label, theme),
           theme_label_fr = coalesce(theme_label_fr, theme)) |>
    # Order themes by total tagged count (across cycles/responses), ties by
    # original column order, then lock that order into the label factors
    group_by(theme) |>
    mutate(order_metric = sum(n_tot_theme)) |>
    ungroup() |>
    arrange(desc(order_metric), match(theme, theme_cols)) |>
    mutate(theme_label    = fct_inorder(theme_label),
           theme_label_fr = fct_inorder(theme_label_fr))
}

# Horizontal bar chart of all themes ("Health-related Recommendations" tab);
# takes summarise_upr_themes() output plus the total N for the axis label.
# lang = "fr" produces a French version for the PNG download (French theme
# labels, legend, and x-axis); on-screen plotly stays English (lang = "en").
build_upr_themes_plot <- function(theme_summary, total_n, lang = "en") {
  fr <- lang == "fr"
  theme_summary <- theme_summary |>
    mutate(
      theme_label_disp = if (fr) theme_label_fr else theme_label,
      response_disp = if (fr) fct_recode(response_upr,
                                         "Acceptées" = "Supported", "Notées" = "Noted",
                                         "Réponse non disponible" = "Response not available")
      else response_upr
    )
  # Total per theme (all responses together), written at the end of each bar
  x_lab <- if (fr) {
    paste0("% de toutes les recommandations\n(N total = ",
           format(total_n, big.mark = ","), ")")
  } else {
    paste0("% of all recommendations\n(Total N = ",
           format(total_n, big.mark = ","), ")")
  }
  theme_summary |>
    ggplot(aes(
      x = perc, y = fct_rev(theme_label_disp),
      customdata = paste(theme_label, response_upr, sep = "|"),
      text = paste0(response_upr, ": n = ", n, " ", n_sup,"\n(click to view text)")
    )) +
    geom_col(aes(fill = response_disp), alpha = 0.8, width = 0.85) +
    scale_fill_manual(values = c("#ec5557", "#1c164d", "grey"))+
    labs(
      x = x_lab,
      y = NULL,
      fill = NULL
    ) +
    theme_classic() +
    scale_x_continuous(
      labels = function(x) paste0(x, "%"),
      expand = expansion(mult = c(0, 0.01))
    ) +
    coord_cartesian(clip = "off")+
    guides(fill=guide_legend(reverse=T))+
    theme(
      legend.position = c(0.9, 0.1),
      legend.justification = c("right", "bottom"),
      legend.margin = margin(0,0,0,0),
      legend.frame = element_blank(),
      legend.text = element_text(size = 9, color = "#1c164d"),
      legend.title = element_text(size = 11, color = "#1c164d"),
      legend.background = element_blank(),
      legend.key.size = unit(10,"pt"),
      axis.text.y = element_text(size = 9, color = "#1c164d"),
      axis.text.x = element_text(size = 10, color = "#1c164d", angle=30),
      plot.title = element_text(hjust = 0.5, face = "bold", color = "#1c164d"),
      axis.title.y = element_blank(),
      axis.title.x = element_text(color = "#1c164d", hjust = 0.5),
      plot.title.position = "plot",
      panel.grid = element_blank(),
      plot.caption = element_text(color = "#1c164d"),
      plot.background = element_rect(color = "#1c164d", fill = NA),
      panel.background = element_blank()
    )
}

# Per-cycle bar chart faceted by theme ("Per UPR Cycle" tab);
# takes summarise_upr_themes(by_cycle = TRUE) output
build_upr_cycle_plot <- function(theme_summary) {
  max_a <- max(theme_summary$perc_theme)
  theme_summary |>
    ggplot(aes(x = perc, y = fct_rev(cycle2),
               customdata = paste(theme_label, response_upr, cycle, sep = "|"),
               text = paste0(cycle, " - ", response_upr,  ": n = ", n, " ", n_sup,"\n(click to view text)")
    ))+
    geom_col(aes(fill = response_upr), alpha = 0.8, width = 0.95)+
    facet_grid(
      rows = vars(theme_label), switch = "y"
    )+
    labs(x = "% of all recommendations in cycle", y = NULL,
         fill = "State's response")+
    theme_classic()+
    scale_fill_manual(values = c("#ec5557", "#1c164d", "grey"))+
    scale_x_continuous(labels = function(x) paste0(x, "%"),
                       limits = c(0,max_a+1),
                       expand = expansion(mult = c(0, 0.05)) # 0 exactly on axis
    )+
    guides(fill=guide_legend(reverse=T))+
    theme(
      legend.position = "inside",
      legend.position.inside = c(0.75,0.5),
      legend.justification = c("right", "center"),
      legend.frame = element_rect(color = "black"),
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.line.y = element_blank(),
      plot.title = element_text(hjust = 0.5),
      strip.placement = "outside",
      panel.grid = element_blank(),
      panel.spacing = unit(0.01, "lines"),
      plot.background = element_rect(color = "#1c164d", fill = NA),
      panel.background = element_blank(),
      strip.background = element_blank(),
      strip.text.y.left = element_text(angle = 0, vjust = 0.5, color = "#1c164d", size = 9),
    )
}

# Top recommending states for the SRHR themes ("Recommending states" tab).
# relabel_iran and fixed_aspect preserve small differences between the
# By State page (TRUE) and the By Region page (FALSE)
build_upr_recommending_plot <- function(data, top_n = 20,
                                        relabel_iran = FALSE, fixed_aspect = FALSE) {
  upr_rec_countries <- data |>
    filter(!is.na(recommending_state_upr)) |>
    filter(response_upr == "Supported") |>
    filter(if_any(any_of(c(theme_labels$variable)), ~ .x != "Other")) |>
    separate_longer_delim(cols = c(recommending_state_upr), delim="-") |>
    mutate(recommending_state_upr = str_trim(recommending_state_upr)) |>
    group_by(cycle, recommending_state_upr) |> count(across(any_of(theme_labels$variable))) |>
    pivot_longer(cols = !c(cycle, recommending_state_upr, n),
                 names_to = "variable",
                 values_to = "theme") |>
    filter(theme!="Other") |>
    left_join(theme_labels) |>
    group_by(cycle, recommending_state_upr, variable) |>
    mutate(n=sum(n)) |>
    ungroup() |>
    distinct()
  
  c_plot <- upr_rec_countries |>
    filter(variable %in% c("abortion",
                           "maternal_health",
                           "contraception",
                           "sexual_health",
                           "sexual_education"
    )) |>
    select(-cycle) |>
    group_by(recommending_state_upr, theme) |>
    mutate(n=sum(n)) |>
    ungroup() |>
    distinct() |>
    arrange(theme, -n)
  
  if (relabel_iran) {
    c_plot <- c_plot |>
      mutate(recommending_state_upr = case_when(
        recommending_state_upr == "Iran (Islamic Republic of)" ~  "Islamic Republic of Iran",
        .default = recommending_state_upr
      ))
  }
  
  c_plot <- c_plot |>
    mutate(recommending_state_upr_raw = recommending_state_upr,
           recommending_state_upr = str_wrap(recommending_state_upr, 20)) |>
    group_by(recommending_state_upr) |>
    mutate(n_tot = sum(n)) |>
    ungroup() |>
    arrange(-n_tot) |>
    ungroup()
  
  ccp <- c_plot |> select(recommending_state_upr, n_tot) |> distinct() |>
    arrange(-n_tot) |>
    slice_head(n=top_n)
  
  p <- c_plot |>
    filter(recommending_state_upr %in% c(ccp |> pull(recommending_state_upr))) |>
    ggplot(aes(x= reorder(recommending_state_upr, n_tot), y=n,fill=theme_label
               ,customdata = paste(theme_label, "Supported", NA, recommending_state_upr_raw, sep = "|"),
               text = paste0(recommending_state_upr, " - ", theme_label,  ": n = ", n,"\n(click to view text)")
    ))+
    geom_col(alpha = 1, width = 0.8)+
    scale_fill_manual(values = c(
      "Maternal health" = "#8dd3c7",
      "Family planning" = "#fed9a6",
      "Abortion" = "#bebada",
      "Sexual health and wellbeing" = "#fb8072",
      "Sexual education" = "#80b1d3"
    ))+
    scale_y_continuous(expand = c(0, 0.1)) +
    tidytext::scale_x_reordered() +
    coord_flip()+
    theme_minimal() +
    guides(fill=guide_legend(reverse=TRUE))+
    theme(
      strip.text.y = element_text(angle = 270, face = "bold"),
      strip.placement = "outside",
      panel.grid.major.y = element_blank(),
      legend.position = "top",
      legend.justification = c("left", "bottom"),
      legend.margin = margin(0,0,0,0),
      legend.box.margin = margin(0,0,0,0),
      legend.box.spacing = unit(0,"pt"),
      legend.background = element_blank(),
      plot.background = element_rect(color = "#1c164d", fill = NA),
      panel.background = element_blank()
    )+
    labs(y="Supported recommendations (N)", x=NULL,
         fill=NULL)
  
  if (fixed_aspect) {
    p <- p + theme(aspect.ratio = 0.09*n_distinct(ccp$recommending_state_upr))
  }
  p
}

# Adds an invisible, clickable bar on the empty part of each theme line (to the right
# of the coloured bar). Clicking it selects the whole theme (all responses).
# Works on the theme chart and on the per-cycle chart (one line per cycle).
add_row_targets <- function(fig) {
  b <- plotly::plotly_build(fig)
  bars <- Filter(function(tr) identical(tr$type, "bar") && !is.null(tr$customdata), b$x$data)
  if (!length(bars)) return(b)
  
  # ggplotly stores each horizontal segment as: centre (x), length (width), line (base)
  segs <- bind_rows(lapply(bars, function(tr) tibble(
    xaxis = if (is.null(tr$xaxis)) "x" else tr$xaxis,
    yaxis = if (is.null(tr$yaxis)) "y" else tr$yaxis,
    base  = as.numeric(tr$base),
    y     = as.numeric(tr$y),
    end   = as.numeric(tr$x) + as.numeric(tr$width) / 2,
    cd    = as.character(tr$customdata)
  )))
  x_max <- b$x$layout$xaxis$range[2]
  
  rows <- segs |>
    group_by(xaxis, yaxis, base, y) |>
    summarise(end = max(end), cd = first(cd), .groups = "drop") |>
    mutate(theme = sapply(strsplit(cd, "|", fixed = TRUE), `[`, 1),
           cyc   = sapply(strsplit(cd, "|", fixed = TRUE), `[`, 3),
           width = pmax(x_max - end, 0),
           x     = end + width / 2)
  
  for (ax in unique(rows$yaxis)) {
    r <- rows[rows$yaxis == ax, ]
    b$x$data[[length(b$x$data) + 1]] <- list(
      type = "bar", orientation = "v",
      x = r$x, width = r$width, y = r$y, base = r$base,
      customdata = paste(r$theme, "ALL", r$cyc, sep = "|"),
      xaxis = r$xaxis[1], yaxis = ax,
      marker = list(color = "rgba(0,0,0,0)"),      # invisible
      hovertext = paste0(r$theme, ": click to see all its recommendations"),
      hoverinfo = "text", showlegend = FALSE
    )
  }
  b
}


# Convert a UPR ggplot to plotly with the shared layout (transparent
# background, bottom-right reversed legend, left-aligned title).
# fix_strip_labels rotates the facet strip labels of the per-cycle plot to
# horizontal and moves them into the left margin (pass margins = list(l = 270))
upr_ggplotly <- function(p, title_text, fix_strip_labels = FALSE,
                         margins = list(l = 0, r = 40, b = 0, t = 30),
                         row_click = FALSE) {
  fig <- ggplotly(
    p,
    tooltip = c("text"),
    source = "click"
  )
  fig <- plotly::event_register(fig, "plotly_click")
  
  # Text labels (e.g. totals at the end of the bars): put them to the RIGHT of
  # their position instead of centred on it, and give them no tooltip
  fig$x$data <- lapply(fig$x$data, function(tr) {
    if (identical(tr$mode, "text")) {
      tr$textposition <- "middle right"
      tr$hoverinfo    <- "none"
    }
    tr
  })
  legend_order <- rev(c("Supported", "Noted", "Response not available"))
  fig$x$data <- lapply(fig$x$data, function(tr) {
    if (!is.null(tr$name)) {
      rank <- match(tr$name, legend_order)
      if (!is.na(rank)) tr$legendrank <- rank
    }
    tr
  })
  if (fix_strip_labels) {
    # ggplotly renders side strips with an angle; make them horizontal and put them
    # on the left, right-aligned against the bars
    fig$x$layout$annotations <- lapply(fig$x$layout$annotations, function(a) {
      if (!is.null(a$textangle) && a$textangle != 0) {
        a$textangle <- 0
        a$x <- -0.01
        a$xanchor <- "right"
        a$yanchor <- "middle"
        a$align <- "right"
      }
      a
    })
    # Left margin just wide enough for the longest theme name
    strip_text <- vapply(fig$x$layout$annotations,
                         function(a) if (identical(a$xanchor, "right")) as.character(a$text) else "",
                         character(1))
    margins$l <- max(nchar(strip_text)) * 6.5 + 15
  }
  
  fig <- fig |>
    plotly::layout(
      plot_bgcolor = 'rgba(0,0,0,0)',
      legend = list(
        traceorder = "reversed",
        x = -0.05,
        y = 0,
        xanchor = 'right',
        yanchor = 'top',
        bgcolor = 'rgba(0,0,0,0)', # Transparent background
        bordercolor = 'rgba(0,0,0,0)'
      ),
      title = list(
        text = title_text,
        automargin = TRUE,
        x = 0               # Left-align the title (0 = left, 0.5 = center, 1 = right)
      ),
      xaxis = list(
        automargin = TRUE # Automatically creates space for the title
      ),
      margin = margins
    )
  if (row_click) fig <- add_row_targets(fig)
  fig
}

# PNG downloadHandler for the "Health-related Recommendations" plots.
# plot_reactive is the plot-object reactive; name_reactive supplies the
# selected region/state for the filename and title. lang = "fr" writes a
# French title/caption/filename (the plot object itself must be built with
# build_upr_themes_plot(..., lang = "fr")).
upr_png_download <- function(plot_reactive, name_reactive, expand_right = 0.2,
                             lang = "en") {
  fr <- lang == "fr"
  downloadHandler(
    filename = function() {
      prefix <- if (fr) "recommandations-sante-" else "health-recommendations-"
      paste0(prefix, name_reactive(), ".png")
    },
    content = function(file) {
      p <- plot_reactive()
      title_txt <- if (fr) {
        paste0("Recommandations liées à la santé de l'EPU\n", name_reactive())
      } else {
        paste0("Health-related recommendations of the UPR\n", name_reactive())
      }
      ggsave(
        file,
        plot = p +
          theme(
            plot.background = element_rect(color = "#1c164d", fill = "transparent"),
            panel.background = element_rect(color = NA, fill="transparent")
          )+
          scale_x_continuous(
            expand = expansion(mult = c(0, expand_right))
          ) +
          labs(title = title_txt)+
          geom_text(
            data = p@data |> filter(response_upr == "Supported"),
            aes(label = paste0(n_tot_theme, " ", n_sup), x = perc_theme),
            hjust = -0.05,
            size = 3, color = "#1c164d"
          )
        ,width = 7,
        height = 5,
        dpi = 400,
        units = "in"
      )
    }
  )
}

# Stacked bar chart of the (median) number of recommendations per UPR cycle,
# split into health-related vs other, used by the "Proportion Health-Related"
# tabs. by_state = FALSE is the regional plot (median across the region's
# states, a single facet named region_name); by_state = TRUE is the By-State
# plot (faceted per selected state). lang = "fr" translates the legend, title,
# and y-axis; hr_color sets the health-related fill (on-screen orange, the PNG
# downloads red). Callers add their own theme() overrides on top.
build_health_proportion_plot <- function(data, by_state = FALSE,
                                         region_name = NULL, lang = "en",
                                         hr_color = "#E69F00") {
  fr <- lang == "fr"
  hr_lab <- if (fr) "Liées à la santé" else "Health-related"
  ot_lab <- if (fr) "Autres" else "Other"
  
  med_group <- if (by_state) c("cycle", "state_under_review", "health_related")
  else          c("cycle", "health_related")
  tot_group <- if (by_state) c("cycle", "state_under_review") else "cycle"
  
  d <- data |>
    droplevels() |>
    group_by(cycle, state_under_review) |>
    count(health_related, .drop = FALSE) |>
    group_by(across(all_of(med_group))) |>
    mutate(med_n = median(n)) |>
    select(all_of(c(tot_group, "health_related", "med_n"))) |>
    distinct() |>
    group_by(across(all_of(tot_group))) |>
    mutate(
      n_tot = sum(med_n),
      perc = (med_n / n_tot) * 100,
      perc = case_when(
        health_related == "Other" ~ paste0(med_n),
        .default = paste0(med_n, " (", sprintf("%1.0f", perc), "%)")
      )
    ) |>
    ungroup() |>
    mutate(
      health_disp = fct_recode(health_related, !!hr_lab := "Health-related",
                               !!ot_lab := "Other"),
      facet_var = if (by_state) state_under_review else region_name
    )
  
  title_txt <- if (by_state) NULL
  else if (fr) "Nombre médian de recommandations reçues par les États"
  else "Median recommendations received by States"
  y_lab <- if (by_state) {
    if (fr) "Nombre de recommandations" else "Number of recommendations"
  } else {
    if (fr) "Nombre médian de recommandations" else "Median # of recommendations"
  }
  
  d |>
    ggplot(aes(x = cycle, y = med_n, fill = health_disp)) +
    scale_fill_manual(values = setNames(c(hr_color, "grey80"), c(hr_lab, ot_lab))) +
    geom_bar(stat = "identity") +
    labs(y = y_lab, x = "UPR Cycle", title = title_txt, fill = NULL) +
    geom_text(aes(label = perc), position = position_stack(vjust = 0.5),
              size = if (by_state) 5 else 4.5) +
    theme_bw() +
    facet_wrap(. ~ facet_var, nrow = if (by_state) 2 else 1)
}

# PNG downloadHandler for the "Proportion Health-Related" plots. data_reactive
# is the filtered-data reactive; name_reactive supplies the region/state for
# the filename. Builds a fresh plot with the download styling (red fill,
# framed export theme). y_lab overrides the axis label; keep_strip shows the
# facet strip (the region name, on the regional plot).
proportion_png_download <- function(data_reactive, name_reactive, by_state,
                                    lang = "en", y_lab = NULL, keep_strip = FALSE) {
  fr <- lang == "fr"
  downloadHandler(
    filename = function() {
      prefix <- if (fr) "recommandations-sante-" else "health-recommendations-"
      paste0(prefix, name_reactive(), ".png")
    },
    content = function(file) {
      p <- build_health_proportion_plot(
        data_reactive(), by_state = by_state,
        region_name = if (by_state) NULL else name_reactive(),
        lang = lang, hr_color = "#ec5557")
      if (!is.null(y_lab)) p <- p + labs(y = y_lab)
      ggsave(
        file,
        plot = p +
          theme(
            panel.grid = element_blank(),
            axis.text.x = element_text(size = 12, color = "#1c164d"),
            axis.text.y = element_text(size = 12, color = "#1c164d"),
            axis.title.x = element_blank(),
            axis.title.y = element_text(size = 14, color = "#1c164d"),
            legend.position = c(0, 1),
            legend.justification = c("left", "top"),
            legend.text = element_text(size = 11, colour = "#1c164d"),
            legend.key.size = unit(15, "pt"),
            plot.background = element_rect(color = "#1c164d", fill = NA),
            panel.border = element_rect(color = "#1c164d"),
            axis.ticks = element_line(color = "#1c164d"),
            panel.background = element_blank(),
            legend.background = element_blank(),
            strip.background = element_blank(),
            strip.text = if (keep_strip) element_text(size = 14, color = "#1c164d")
            else element_blank(),
            plot.title = element_blank()
          ),
        width = 5, height = 3.4, dpi = 300, bg = "transparent"
      )
    }
  )
}

# Table of recommendation texts shown next to the plots, driven by clicks on
# any of the plotly charts (shared "click" event source). Call inside
# DT::renderDT() — it reads event_data() and req()
# Rows + caption for the recommendation table. include_all = TRUE also shows the
# non-health-related recommendations (default view only, not after a click).
upr_table_data <- function(data, event.data = NULL,
                           selection_label = "the current selection",
                           include_all = FALSE) {
  data <- data |>
    mutate(is_health = !is.na(health_related) & health_related != "Other")
  
  is_default           <- is.null(event.data)
  clicked_theme        <- NA
  clicked_response     <- NA
  clicked_cycle        <- NA
  clicked_recommending <- NA
  
  if (is_default) {
    res <- if (include_all) data else data |> filter(is_health)
  } else {
    # customdata is theme|response|cycle|recommending; response = "ALL" when the
    # empty part of a line was clicked (whole theme)
    clicked_info         <- strsplit(as.character(event.data$customdata[1]), "|", fixed = TRUE)[[1]]
    clicked_theme        <- clicked_info[1]
    clicked_response     <- clicked_info[2]
    clicked_cycle        <- clicked_info[3]
    clicked_recommending <- clicked_info[4]
    
    res <- data |>
      select(rowid, text_2, state_under_review, response_upr, cycle, is_health,
             health_related:other_health_related,
             recommending_state_upr, recommending_state_upr_comma) |>
      pivot_longer(cols = health_related:other_health_related) |>
      mutate(value = case_when(is.na(value) ~ FALSE,
                               value == "Other" ~ FALSE,
                               TRUE ~ TRUE)) |>
      filter(value, name != "health_related") |>
      left_join(theme_labels, by = c("name" = "variable")) |>
      filter(theme_label == clicked_theme)
    
    if (!identical(clicked_response, "ALL")) {
      res <- res |> filter(response_upr == clicked_response)
    }
  }
  
  if (!(is.na(clicked_cycle) | clicked_cycle == "NA")) {
    res <- res |> filter(cycle == clicked_cycle)
  }
  if (!(is.na(clicked_recommending) | clicked_recommending == "NA")) {
    res <- res |>
      filter(str_detect(text_2, clicked_recommending)
             | str_detect(recommending_state_upr, clicked_recommending)
             | str_detect(recommending_state_upr_comma, clicked_recommending))
  }
  
  show_hr_col <- is_default && include_all
  
  tab <- res |>
    transmute(
      `Recommendation text` = text_2,
      SUR                   = factor(state_under_review),
      Cycle                 = cycle,
      Response              = response_upr,
      `Health-related`      = if_else(is_health, "Yes", "No"),
      rowid                                        # hidden, used for the download
    )
  if (!show_hr_col) tab <- tab |> select(-`Health-related`)
  
  label <- htmltools::htmlEscape(selection_label)
  caption_html <- if (is_default && include_all) {
    paste0("<strong>All recommendations for ", label, "</strong><br>")
  } else if (is_default) {
    paste0("<strong>All health-related recommendations for ", label, "</strong><br>",
           "Click a bar in the chart to view the recommendations for that theme")
  } else {
    paste0("<strong>", label, "</strong><br>",
           "Theme: ", htmltools::htmlEscape(clicked_theme),
           if (identical(clicked_response, "ALL")) " \u2014 all responses"
           else paste0(" \u2014 ", htmltools::htmlEscape(clicked_response)),
           if (!(is.na(clicked_cycle) | clicked_cycle == "NA"))
             paste0(" \u2014 ", htmltools::htmlEscape(clicked_cycle)) else "")
  }
  
  list(table = tab, caption = caption_html, show_hr_col = show_hr_col)
}

# Draws the table from upr_table_data()
upr_click_table <- function(td) {
  widths <- if (td$show_hr_col) c("52%", "16%", "9%", "13%", "10%")
  else                c("58%", "17%", "10%", "15%")
  col_defs <- c(
    lapply(seq_along(widths), function(i) list(width = widths[i], targets = i - 1)),
    list(list(visible = FALSE, searchable = FALSE, targets = length(widths)))   # rowid
  )
  
  DT::datatable(td$table,
                filter = "top",
                fillContainer = TRUE,
                options = list(
                  dom = "<'dt-top'<'dt-caption'>f>t<'dt-bottom'ip>",
                  pageLength = 25,
                  autoWidth = TRUE,
                  columnDefs = col_defs,
                  language = list(
                    search            = "Search in selection",
                    searchPlaceholder = "",
                    info              = "_START_\u2013_END_ of _TOTAL_",
                    infoFiltered      = "(filtered from _MAX_)",
                    infoEmpty         = "No recommendations",
                    paginate          = list(previous = "\u2039", `next` = "\u203A")
                  ),
                  initComplete = DT::JS(sprintf(
                    "function() { $(this.api().table().container()).find('.dt-caption').html(%s); }",
                    jsonlite::toJSON(td$caption, auto_unbox = TRUE)
                  ))
                ),
                rownames = FALSE,
                class = 'cell-border stripe hover compact'
  )
}

# 2. UI: BSLIB USER INTERFACE (with page_navbar) ==============================

# The theme definition remains the same
app_theme <- bs_theme(
  version = 5,
  bg = "#F9F9F6",
  fg = "#1c164d",
  primary = "#1c164d",
  base_font = font_google("Lato", local = FALSE)
) |>
  bslib::bs_add_variables(
    "grid-breakpoints" = "(xs: 0, sm: 576px, md: 990px, lg: 1165px, xl: 1423px, xxl: 1640px)",
    .where = "declarations"
  )

bs_theme(
  version = 5,
  bg = "#F9F9F6",
  fg = "#1c164d",
  primary = "#1c164d",
  base_font = font_google("Lato", local = FALSE)
)  

# Pages whose main content depends on input$selected_SUR
# (these are the nav_panel `value`s, not their titles)
country_dependent_tabs <- c(
  "upr_state", "uhc",
  "mmr", "sba", "abortion",
  "fp", "legal",
  "child_mortality", "immunization"
)

# Switch to page_navbar for a top navigation bar
ui <- page_navbar(
  id = "main_navbar",
  theme = app_theme,
  window_title = "Health & Rights Observatory",
  # Rearrange the tags so the link only wraps the image
  title = span(
    tags$a(
      href = "https://www.cehdi.org/",
      # label = "Go to CeHDI homepage",
      # target = "_blank",
      img(src = "logo_5.png"
          , height = "50px"
          # , style = "margin-right:10px;"
      )
    )
  ),
  bg = "#1c164d",
  header = tags$head(
    tags$link(rel = "stylesheet", type = "text/css", href = "custom_bslib.css"),
    # Custom CSS for the PDF download button.
    tags$style(HTML("
      /* The ID selector '#' must match the downloadButton's outputId */
      #download_report {
        background-color: #4a86e8; /* color */
        color: white;             /* White text */
        border-radius: 5px;       /* Rounded corners */
        border: 2px solid #4a86e8;
        font-weight: bold;        /* Make the text bold */
        transition: background-color 0.3s, border-color 0.3s; /* Smooth transition for hover effect */
      }
      
      /* Style for when you hover over the button */
      #download_report:hover {
        background-color: #ec5557; /*  */
        border-color: #ec5557;
        cursor: pointer;          /* Show a 'hand' cursor on hover */
      }
    ")),
    
    tags$style(HTML("
      .selectize-dropdown {
        width: auto !important; /* Let the content define the width */
        min-width: 200px;       /* Set a minimum for good measure */
      }
      
            /* Sidebar width follows the window: 400px on large screens, narrower on smaller ones */
      @media (max-width: 1400px) {
        .bslib-sidebar-layout { --_sidebar-width: clamp(240px, 23vw, 400px) !important; }
      }
    ")),
    tags$style(HTML("
  /* ===== Tier 2: 1423px–1639.98px ===== */
  @media (min-width: 1423px) and (max-width: 1639.98px) {
    .navbar-nav > li > a.nav-link,
    .navbar-nav > li > a.dropdown-toggle {
      font-size: 0.75rem !important;
      padding-left: 0.50rem !important;
      padding-right: 0.50rem !important;
    }
    .navbar-nav .dropdown-menu .dropdown-item {
      font-size: 0.75rem !important;
    }
    .navbar-brand img { height: 38px !important; }
  }

  /* ===== Tier 3: 1342px–1422.98px ===== */
  @media (min-width: 1240px) and (max-width: 1422.98px) {
    .navbar-nav > li > a.nav-link,
    .navbar-nav > li > a.dropdown-toggle {
      font-size: 0.70rem !important;
      padding-left: 0.30rem !important;
      padding-right: 0.30rem !important;
    }
    .navbar-nav .dropdown-menu .dropdown-item {
      font-size: 0.70rem !important;
    }
    .navbar-brand img { height: 33px !important; }
  }
  
    @media (min-width: 1165px) and (max-width: 1239.98px) {
    .navbar-nav > li > a.nav-link,
    .navbar-nav > li > a.dropdown-toggle {
      font-size: 0.65rem !important;
      padding-left: 0.25rem !important;
      padding-right: 0.25rem !important;
    }
    .navbar-nav .dropdown-menu .dropdown-item {
      font-size: 0.65rem !important;
    }
    .navbar-brand img { height: 28px !important; }
  }
")),
    
    # ---- Recolor the active-tab underline from white to brand red ----------
    # Bootstrap's nav-underline indicator uses `currentColor` (the active
    # tab's text color, white on this dark navbar) rather than a distinct
    # color, so it can't be changed via a simple "color" property. Covering
    # both the border-bottom and box-shadow variants Bootstrap/bslib use
    # across versions, so this works regardless of which one renders here.
    tags$style(HTML("
  .navbar-nav .nav-link.active,
  .navbar-nav .show > .nav-link {
    border-bottom-color: #ec5557 !important;
    box-shadow: inset 0 -2px 0 #ec5557 !important;
  }

  /* Keep the navbar and its dropdown menus above the maps: Leaflet's zoom
     buttons use z-index 1000, the same as Bootstrap's dropdowns, so they
     showed through the open menu. */
  .navbar { position: relative; z-index: 1100; }
  .navbar .dropdown-menu { z-index: 1101; }
")),
    
    tags$script(HTML("
  document.addEventListener('click', function(e) {
    var target = e.target.closest('.navbar-collapse .nav-link, .navbar-collapse .dropdown-item');
    // Opening a dropdown (e.g. 'Mother & child health') must keep the menu open
    if (!target || target.classList.contains('dropdown-toggle')) return;
    var navbarCollapse = document.querySelector('.navbar-collapse.show');
    if (navbarCollapse && window.bootstrap) {
      var bsCollapse = bootstrap.Collapse.getOrCreateInstance(navbarCollapse);
      bsCollapse.hide();
    }
  });
")),
    
    tags$script(HTML("
  function fixHeroBleed() {
    var hero = document.querySelector('.haro-hero-wrap');
    if (!hero) return;
    hero.style.marginLeft = '';
    hero.style.marginRight = '';
    hero.style.width = '';
    hero.style.marginTop = '';
    var rect = hero.getBoundingClientRect();
    if (rect.width === 0) return;   // landing page not visible
    hero.style.width = window.innerWidth + 'px';
    hero.style.marginLeft = (-rect.left) + 'px';
    hero.style.marginRight = 'auto';
    // Close any gap between the navbar and the hero. On small screens bslib
    // reserves space above the page for the sidebar toggle, which shows up
    // as an empty strip; pull the hero up so it starts right under the navbar.
    var nav = document.querySelector('.navbar');
    if (nav) {
      var gap = rect.top - nav.getBoundingClientRect().bottom;
      if (gap > 0) {
        var mt = parseFloat(getComputedStyle(hero).marginTop) || 0;
        hero.style.marginTop = (mt - gap) + 'px';
      }
    }
  }
  window.addEventListener('load', fixHeroBleed);
  window.addEventListener('resize', fixHeroBleed);
  $(document).on('shiny:sessioninitialized', fixHeroBleed);
  // Also when coming back to the Home tab
  $(document).on('shown.bs.tab', function () { setTimeout(fixHeroBleed, 0); });
")),
    
    tags$script(HTML("
  Shiny.addCustomMessageHandler('toggle-arrow-style', function(cls) {
    document.body.classList.remove('sidebar-toggle-blue', 'sidebar-toggle-white');
    document.body.classList.add(cls);
  });
")),
    # ---- Hero / "Health & Rights Observatory" landing panel -----------------
    tags$style(HTML("
    html, body {
  overflow-x: hidden;
}
  :root { --haro-navbar-h: 72px; }
  @media (min-width: 1423px) and (max-width: 1639.98px) { :root { --haro-navbar-h: 60px; } }
  @media (max-width: 991.98px) { :root { --haro-navbar-h: 56px; } } /* collapsed/hamburger navbar */

 .haro-hero-wrap {
  margin-top: -1rem;
}
@media (min-width: 576px) {
  .haro-hero-wrap { margin-top: -1.5rem; }
}
  .haro-hero {
    position: relative;
    overflow: hidden;
    box-sizing: border-box;
    /* Fill the screen below the navbar on any device. The three min-height
       lines are a progressive fallback: vh (all browsers) -> svh (smallest
       possible mobile viewport, i.e. address bar expanded) -> dvh (live,
       tracks the browser chrome as it shows/hides). Browsers use the last
       one they understand, so this degrades gracefully on older browsers. */
    min-height: calc(100vh - var(--haro-navbar-h));
    min-height: calc(100svh - var(--haro-navbar-h));
    min-height: calc(100dvh - var(--haro-navbar-h));
    display: flex;
    align-items: center;
    /* White gradient overlay (for text contrast against a light photo) sits
       on top of the photo; the photo itself is the last layer and is what
       background-size/position below apply to. */
    background-image:
      linear-gradient(90deg, rgba(28,22,77,.99) 0%, rgba(28,22,77,.88) 45%, rgba(28,22,77,.25) 70%),
      url('haro-background.jpg');
    background-size: cover;
    background-position: center;
    background-repeat: no-repeat;
    /* Bottom padding used to be 96px to leave runway for the scroll-arrow,
       back when it lived below the hero in the curve div. Now that the
       arrow is anchored inside .haro-hero itself, that space is unused —
       trimmed to match the top padding so nothing floats between the hero
       and the content below it. */
  }
  .haro-impact-teaser {
    max-width: 600px;
    margin: -6px 0 30px;
    padding: 14px 18px;
    border-left: 3px solid #ec5557;
    background: rgba(255,255,255,.06);
    display: flex;
    flex-direction: column;
    gap: 8px;
  }
  .haro-impact-link {
    display: inline-flex;
    align-items: center;
    gap: 6px;
    color: #FFFF;
    text-decoration: none;
    width: fit-content;
  }
  .haro-impact-link--heading {
    font-weight: 700;
    font-size: clamp(1rem, .2vw + .9rem, 1.15rem);
  }
  .haro-impact-link--sub {
    font-weight: 500;
    font-size: clamp(.85rem, .15vw + .78rem, .95rem);
    color: rgba(255,255,255,.85);
  }
  .haro-impact-link:hover {
    color: #ec5557;
  }
  .haro-impact-link--sub:hover {
    color: #ff9a9c;
  }
  .haro-hero-grid {
    position: relative; z-index: 2; display: grid;
    grid-template-columns: 1.05fr .95fr;
    /* Fluid gap and width: clamp(min, preferred, max) keeps things
       comfortable on small screens but lets the whole layout grow with the
       viewport on large monitors, instead of staying pinned at a fixed
       1200px while the surrounding gradient just keeps expanding around it. */
    gap: clamp(36px, 4vw, 72px);
    align-items: start;
    max-width: min(1800px, 92vw);
    margin: 0 auto;
    width: 100%;
  }
  .haro-eyebrow {
    color: #FFFF; font-weight: 700; font-size: clamp(2rem, 1.3vw + 1.35rem, 3.2rem);
    line-height: 1.14; letter-spacing: normal; margin-bottom: 12px;
  }
  .haro-hero-grid h1 {
    color: #FFFF; font-size: clamp(1rem, .4vw + .85rem, 1.3rem);
    line-height: 1.4; max-width: 620px; font-weight: 500;
    letter-spacing: .04em; text-transform: uppercase; margin: 0;
  }
  .haro-lede {
    color: #FFFF; font-size: clamp(.92rem, .15vw + .85rem, 1.05rem);
    max-width: 560px; margin: 16px 0 30px; line-height: 1.6;
  }

  .haro-pillars { display: flex; gap: clamp(80px, 2.5vw, 100px); flex-wrap: wrap; }
  .haro-pillar { display: flex; flex-direction: column; align-items: center; gap: 8px; }
  .haro-pillar-icon {
    width: clamp(36px, 2vw, 55px); height: clamp(36px, 2vw, 44px); border-radius: 50%;
    background: rgba(255,255,255,.16);
    display: flex; align-items: center; justify-content: center; color: #FFFF;
    font-size: clamp(.95rem, .3vw + .75rem, 1.15rem);
  }
  .haro-pillar span {
    color: #FFFF; font-size: clamp(.75rem, .1vw + .7rem, .85rem);
    font-weight: 600; max-width: 200px; line-height: 1.3;
  }

  .haro-card {
    background: #fff; border-radius: 14px; padding: clamp(22px, 1.8vw, 34px) clamp(22px, 1.8vw, 34px) clamp(20px, 1.5vw, 28px);
    box-shadow: 0 20px 50px -18px rgba(10,12,40,.55);
  }
  .haro-card .form-group { margin-bottom: 14px; }
  .haro-card label { font-size: .72rem; font-weight: 700; color: #3a3d5c; }
  .haro-card .selectize-input { border-radius: 8px; }
  .haro-card-hint {
    color: #6b6f8a; font-size: .90rem; line-height: 1.5; margin: 0 0 16px;
  }

  .haro-map-frame {
    border: 1px solid #e6e5f0; border-radius: 10px; padding: 4px;
    margin-bottom: 16px; background: #fbfbfd; overflow: hidden;
    /* Fixed aspect ratio (roughly the world map's own lon/lat proportions)
       instead of a fixed pixel height, so the frame scales as a whole with
       the card's fluid width rather than staying short while the card
       grows wider on large screens. */
    aspect-ratio: 5 / 2;
  }
  .haro-map-frame .shiny-plot-output {
    width: 100% !important;
    height: 100% !important;
  }

  #hero_explore.btn {
    width: 100%; background: #ec5557; border-color: #ec5557; color: #fff;
    font-weight: 700; padding: 10px; border-radius: 8px;
  }
  #hero_explore.btn:hover { background: #d9403f; border-color: #d9403f; }
  .haro-scrollcue {
    /* Positioned relative to .haro-hero (not the curve below it), so it
       always sits inside the visible screen even though the hero now fills
       the full viewport height. */
    position: absolute; left: 50%; transform: translateX(-50%); bottom: 28px; z-index: 5;
    width: 38px; height: 38px; border-radius: 50%; background: #FFFF; color: #1c164d;
    display: flex; align-items: center; justify-content: center; cursor: pointer; border: none;
    animation: haroBob 2s ease-in-out infinite;
  }
  
  .card_landpage {
  background: #ebebeb;
  } 

  /* Sidebar collapse/expand arrow: bslib renders this as an SVG chevron
     that inherits the surrounding text color (currentColor). Against the
     navy sidebar background it defaults to dark and becomes hard to see,
     so it's forced to white here regardless of which bslib version's
     class name is in play. */
  body.sidebar-toggle-blue .bslib-sidebar-layout .collapse-toggle,
body.sidebar-toggle-blue .bslib-sidebar-layout .collapse-toggle svg,
body.sidebar-toggle-blue .bslib-sidebar-layout .collapse-toggle .bi {
  color: #1c164d !important;
  fill: #1c164d !important;
}
body.sidebar-toggle-white .bslib-sidebar-layout .collapse-toggle,
body.sidebar-toggle-white .bslib-sidebar-layout .collapse-toggle svg,
body.sidebar-toggle-white .bslib-sidebar-layout .collapse-toggle .bi {
  color: #ffffff !important;
  fill: #ffffff !important;
}
  @keyframes haroBob {
    0%, 100% { transform: translateX(-50%) translateY(0); }
    50% { transform: translateX(-50%) translateY(7px); }
  }

  @media (max-width: 900px) {
    .haro-hero-grid { grid-template-columns: 1fr; }
    .haro-hero-grid h1 { font-size: clamp(1.6rem, 6vw, 2.1rem); }
    /* Stacked layout: keep the content clear of the scroll arrow at the bottom */
    .haro-hero { padding-top: 24px; padding-bottom: 88px; }
  }
")),
    # Styling of conditional panel
    tags$style(HTML("
      .sur-required-banner {
        background: #fff4e5;
          color: #6b4a12;
          border-bottom: 1px solid #f0d9a8;
        padding: 10px 20px;
        display: flex;
        align-items: center;
        justify-content: center;
        gap: 12px;
        font-size: 0.9rem;
        flex-wrap: wrap;
      }
      .sur-banner-btn {
        background: #ec5557;
          color: #fff;
          border: none;
      }
      .sur-banner-btn:hover {
        background: #d9403f;
          color: #fff;
      }")),
    
    # Data table styling ####
    tags$style(HTML("
      /* One text size for tables and footer buttons, scaling with screen width */
      :root { --compact-text: clamp(0.72rem, 0.55rem + 0.3vw, 0.9rem); }

      /* Tables: no sideways scrolling, long text wraps instead */
      .card-body:has(.dataTables_wrapper) { overflow-x: hidden; }
      .dataTables_wrapper { max-width: 100%; }
     /* Words stay whole; only a single word longer than its column may break */
      .dataTables_wrapper table.dataTable td { overflow-wrap: break-word; word-break: normal; }

      /* Tables: smaller text everywhere (rows, headers, filters, search, page numbers) */
      .dataTables_wrapper,
      .dataTables_wrapper table.dataTable,
      .dataTables_wrapper .form-control,
      .dataTables_wrapper .form-select,
      .dataTables_wrapper select,
      .dataTables_wrapper input,
      .dataTables_wrapper .page-link,
      .dataTables_wrapper caption { font-size: var(--compact-text); }
      .dataTables_wrapper table.dataTable td,
      .dataTables_wrapper table.dataTable th { padding: 0.3rem 0.5rem; }
      .dataTables_wrapper .page-link { padding: 0.2rem 0.55rem; }

      /* Footer buttons (charts and tables): same size as the table text */
      .card-footer { padding: 0.4rem 0.75rem; display: flex; flex-wrap: wrap;
                     gap: 0.4rem; align-items: center; }
      .card-footer .btn { padding: 0.2rem 0.6rem; font-size: var(--compact-text);
                          line-height: 1.4; }
                          
       /* Top row: caption left, search right */
      .dataTables_wrapper .dt-top { display: flex; align-items: center;
        justify-content: space-between; gap: 1rem; margin-bottom: 0.4rem; }
      .dataTables_wrapper .dt-caption { color: #666; flex: 1; }
      .dataTables_wrapper .dataTables_filter { margin: 0; flex: None; }
      .dataTables_wrapper .dataTables_filter label { margin: 0; }
      .dataTables_wrapper .dataTables_filter input { width: 10.75rem !important; margin: 0; }

      /* Bottom row: count left, pages right */
      .dataTables_wrapper .dt-bottom { display: flex; align-items: center;
        justify-content: space-between; gap: 1rem; margin-top: 0.4rem; }
      .dataTables_wrapper .dataTables_info { padding: 0; color: #666; }
      .dataTables_wrapper .dataTables_paginate { margin: 0; }

      /* Lighter page numbers: no boxes, only the current page is filled */
      .dataTables_wrapper .pagination { margin: 0; gap: 2px; flex-wrap: nowrap; }
      .dataTables_wrapper .page-link { border: none; border-radius: 4px;
        background: transparent; color: #1c164d; }
      .dataTables_wrapper .page-item.active .page-link { background: #1c164d; color: #fff; }
      .dataTables_wrapper .page-item.disabled .page-link { background: transparent; color: #aaa; }
      .dataTables_wrapper .page-link:hover { background: #ecebf3; }

      /* No empty gap above the table when the Clear selection button is hidden */
      .card-body > .shiny-html-output:empty { display: none; }
      
     /* Card tab titles: scale with the screen, stay on one line */
      .card-header .nav-link {
        font-size: clamp(0.75rem, 0.45rem + 0.35vw, 1rem);
        padding: 0.35rem 0.7rem;
        white-space: nowrap;
      }
    ")),
    tags$script(HTML("
      $(document).on('preInit.dt', function() {
        $.fn.DataTable.ext.pager.numbers_length = 5;
      });
            .card-body:has(> .plotly), .card-body:has(> .html-widget.plotly) { overflow: hidden; }
    ")),
    tags$script(HTML("
      // Recalculate table column widths when a tab becomes visible
      $(document).on('shown.bs.tab', 'a[data-bs-toggle=\"tab\"]', function () {
        $($.fn.dataTable.tables(true)).DataTable().columns.adjust();
      });
    ")),
  ),
  
  
  # Sidebar for Controls ----------------------------------------------------
  # This sidebar is now accessible via a button on the navbar
  sidebar = sidebar(
    id = "main_sidebar",
    width = 400,
    bg = "#1c164d",
    open = "closed",
    # title = "Controls & Map", # Give the sidebar a title
    
    selectInput("selected_regional_grouping", "Select Regional Grouping:",
                choices = c("Global", "WHO regions", "World Bank regions", 
                            "Sub-regions (UN M49)",
                            # "ECSA-HC Membership", 
                            "CARICOM Membership",
                            "South Centre Membership",
                            "OACPS Membership", "OACPS Member regions",
                            "COMESA Membership",
                            "Fragile and Conflict-affected States (2026)"
                ),
                selected = "Global"),
    
    selectInput("selected_region", "Select Region:",
                choices = c("Global"),
                selected = "Global"),
    
    selectizeInput("selected_SUR", "Select State:",
                   choices = state_geo |> 
                     filter(!country %in% c("Western Sahara","Greenland" ,
                                            "Palestine","Vatican",
                                            "Siberian Artifact")) |>  
                     select(country) |> distinct() |> arrange(country) |> 
                     pull(country),
                   selected = character(0),
                   multiple = FALSE,
                   options = list(
                     placeholder = 'Select a country',
                     onInitialize = I('function() { this.setValue(""); }')
                   )
    ),
    
    card(
      class = "bg-light",
      full_screen = TRUE,
      # card_header("Selected Region on Global Map"),
      card_body(
        plotOutput("global_map", height = "160px"),
        padding = 0
      )
    ),
    
    accordion(
      open = FALSE, 
      width = 390,
      accordion_panel(
        "Disclaimer and data sources",
        markdown("UPR recommendations were downloaded directly from the [Universal Human Rights Index](https://uhri.ohchr.org/en/our-data-api), maintained by the Office of the High Commissioner for Human Rights.

Data related to various indicators (e.g. maternal mortality ratio and estimated abortion rates) were accessed via the [Global Health Observatory's API](https://www.who.int/data/gho/info/gho-odata-api), and data regarding the causes of maternal death were obtained using the [IHME's GBD Results tool](https://vizhub.healthdata.org/gbd-results/).

Grouping by Fragile/Conflict-affected Situations (**FCS status**) was made according to the [FCS grouping obtained from the World Bank](https://thedocs.worldbank.org/en/doc/5c7e4e268baaafa6ef38d924be9279be-0090082025/original/FCSListFY26.pdf).

**Map disclaimer:** CeHDI makes no statement or judgment about the legal status or borders of any country, territory, or city shown on these maps. The information is for reference only.")
        ,  ### PDF downloader ------------------------
        downloadButton(
          outputId = "download_report",
          label = "Download Country Profile"
          # ,style = "width: 100%;" # Make the button full-width
        ),
        
        ### JESSE's PDF downloader ------------------------
        # downloadButton(
        #   outputId = "download_report_JESSE",
        #   label = "Download Country Profile"
        #   # ,style = "width: 100%;" # Make the button full-width
        # ),
        
        #### qmd --------------------------
        # downloadButton(
        #   outputId = "download_report_qmd",
        #   label = "Download Report QMD (IN DEVELOPMENT)"
        #   # ,style = "width: 100%;" # Make the button full-width
        # )
      )
    )
  ),
  
  ## Main Content Pages ------------------------------------------------------
  # Each nav_panel is now a separate page accessible from the top navbar
  ### Landing page ------------------
  nav_panel(title = "Home", value = "landing", icon = icon("house"),
            # nav_panel(title = "About", icon = icon("info-circle"),
            # card(
            #   fill = FALSE,
            #   card_body(
            
            ### Hero panel --------------------------------------------------
            tags$div(
              class = "haro-hero-wrap",
              tags$div(
                class = "haro-hero", id = "haro_hero_section",
                tags$div(
                  class = "haro-hero-grid",
                  ## Left: headline + pillars ------------------------------
                  tags$div(
                    tags$div(class = "haro-eyebrow", "HEALTH & RIGHTS OBSERVATORY"),
                    tags$h1("Advancing the Right to Health Worldwide"),
                    tags$p(class = "haro-lede",
                           HTML("Welcome to the <strong>Health &amp; Rights Observatory</strong>. This platform has been designed and created by the <strong>Global Center for Health Diplomacy and Inclusion (CeHDI)</strong> to mainstream the right to health across UN human rights processes and empower diplomats, policymakers, civil society, and advocates to advance health equity worldwide.")),
                    tags$div(
                      class = "haro-impact-teaser",
                      tags$a(
                        href = "#upr_explainer_anchor",
                        class = "haro-impact-link haro-impact-link--heading",
                        onclick = "document.getElementById('upr_explainer_anchor').scrollIntoView({behavior:'smooth'}); return false;",
                        "Universal Periodic Review and the Right to Health ", icon("arrow-right")
                      ),
                      tags$a(
                        href = "#upr_impact_anchor",
                        class = "haro-impact-link haro-impact-link--sub",
                        onclick = "document.getElementById('upr_impact_anchor').scrollIntoView({behavior:'smooth'}); return false;",
                        "What is UPR's impact on the right to health? ", icon("arrow-right")
                      )
                    ),
                    tags$div(
                      class = "haro-pillars",
                      tags$div(class = "haro-pillar",
                               tags$div(class = "haro-pillar-icon", icon("scale-balanced")),
                               tags$span("Rights-based Accountability")),
                      tags$div(class = "haro-pillar",
                               tags$div(class = "haro-pillar-icon", icon("earth-americas")),
                               tags$span("Evidence for Action")),
                      tags$div(class = "haro-pillar",
                               tags$div(class = "haro-pillar-icon", icon("people-group")),
                               tags$span("Global Collaboration"))
                    )
                  ),
                  ## Right: selector card -----------------------------------
                  tags$div(
                    class = "haro-card",
                    selectizeInput("hero_country", "Explore how States are advancing the Right to Health through the Universal Periodic Review.\n",
                                   choices = state_geo |>
                                     filter(!country %in% c("Western Sahara", "Greenland",
                                                            "Palestine", "Vatican", "Siberian Artifact")) |>
                                     select(country) |> distinct() |> arrange(country) |>
                                     pull(country),
                                   selected = character(0),
                                   width = "100%",
                                   options = list(
                                     placeholder = 'Select Country / State',
                                     onInitialize = I('function() { this.setValue(""); }')
                                   )
                    ),
                    tags$div(class = "haro-map-frame", plotOutput("hero_map", height = "100%")),
                    actionButton("hero_explore",
                                 label = tagList("Explore Data ", icon("arrow-right")),
                                 class = "btn")
                  )
                ),
                tags$button(class = "haro-scrollcue", onclick = "document.getElementById('haro_scroll_target').scrollIntoView({behavior:'smooth'});",
                            "\u2193")
              )
            ),
            
            tags$div(id = "haro_scroll_target"),
            
            div(
              # class = "haro-info-cards",
              style = "margin-bottom: 48px;",
              tags$div(
                id = "upr_explainer_anchor",
                layout_column_wrap(  
                  card( class = "card_landpage",
                        fill = TRUE,
                        card_header("The Right to Health"),
                        card_body(
                          markdown(
                            "The <a href='https://www.ohchr.org/en/health' target='_blank'>**Right to Health**</a>, as enshrined in <a href='https://www.ohchr.org/en/instruments-mechanisms/instruments/international-covenant-economic-social-and-cultural-rights#article-12' target='_blank'>Article 12 of the International Convenant on Economic, Social and Cultural Rights</a>, is an inclusive human right that extends beyond timely and appropriate health care to encompass the underlying determinants of health. It forms an essential part of States’ obligations under international human rights law and provides a binding normative framework for advancing well-being, equity, and dignity across all sectors of society.  
                           
Under the Right to Health, States have the following obligations:  
-  **Respect**: refrain from directly or indirectly interfering with the enjoyment of the right to health.  
-  **Protect**: take effective measures to prevent third parties from undermining or violating the guarantees of the right to health.  
-  **Fulfill**: adopt appropriate legislative, administrative, budgetary, judicial, promotional, and other measures toward the full realization of the right to health."
                            # ))
                          ))),
                  
                  card(class = "card_landpage",
                       fill = TRUE,
                       card_header("The Universal Periodic Review"),
                       
                       card_body(
                         
                         # 1. The Wrapper: This is a standard div that contains the floating image and text.
                         div(
                           style = "overflow: hidden;",
                           
                           # 2. The Floated Clickable Image (using R actionLink)
                           # We put the actionLink here, and use R's tag$div to wrap the image
                           # and apply the float styles.
                           tags$div(
                             class = "image-float-wrapper",
                             style = "float: left; max-width: 50%; height: auto; margin: 0px 15px 0px 0px;", # Apply float styles here
                             actionLink(
                               inputId = "upr_image_expand", # This ID triggers the modal in the server
                               label = img(
                                 src = "WHO_UPR2.png",
                                 style = "height: auto; width: 100%; object-fit: contain; cursor: pointer;"
                               )
                             ),
                             tags$figcaption(
                               HTML("<small><a href='https://iris.who.int/handle/10665/277114' target='_blank'>Image: WHO</a>
                                                 More than 90,000 recommendations have been issued during the first three cycles of the UPR.</small>"),
                               style = "text-align: center; color: #666; font-size: 0.8em; margin-top: 5px;"
                             )
                           ),
                           
                           # 3. All Text Content (using HTML to ensure it wraps the floated div)
                           HTML(
                             "
          <p>This platform presents data on the Right to Health within the context of the <a href='https://www.ohchr.org/en/hr-bodies/upr/basic-facts' target='_blank'><b>Universal Periodic Review (UPR)</b></a>. This <b>State-led mechanism</b> evaluates each state’s human rights obligations and commitments. The review process is participatory and includes interactive discussions during which any UN Member State may issue recommendations to the State under review, which may then choose to ‘support’ or ‘note’ those recommendations.</p>
          "
                           )
                         )
                       )
                  )
                )
              ),
              tags$div(
                id = "upr_impact_anchor",
                card(class = "card_landpage",
                     fill = FALSE,
                     card_header("Do UPR recommendations impact health outcomes? (a preliminary analysis)"),
                     
                     card_body(
                       
                       # 1. The Wrapper: This is a standard div that contains the floating image and text.
                       div(
                         style = "overflow: hidden;",
                         
                         # 2. The Floated Clickable Image (using R actionLink)
                         # We put the actionLink here, and use R's tag$div to wrap the image 
                         # and apply the float styles.
                         tags$div(
                           class = "image-float-wrapper",
                           style = "float: left; max-width: 40%; height: auto; margin: 5px 5px 5px 5px;", # Apply float styles here
                           actionLink(
                             inputId = "upr_analysis", # This ID triggers the modal in the server
                             label = img(
                               src = "full_plot.png",
                               style = "height: auto; width: 100%; object-fit: contain; cursor: pointer;"
                             )
                           )
                         ),
                         
                         # 3. All Text Content (using HTML to ensure it wraps the floated div)
                         HTML(
                           "
        <p>We investigated the potential relationship between <a href='https://www.ohchr.org/en/hr-bodies/upr/basic-facts' target='_blank'>Universal Periodic Review (UPR)</a> recommendations and health outcomes, using maternal mortality as a key indicator. Specifically, we examined whether supporting UPR recommendations on maternal health from the first three cycles was associated with changes in the maternal mortality ratio (MMR) across countries.</p>
        <p>Our preliminary analysis indicates that countries with a higher proportion of accepted recommendations, as well as higher  number of UPR recommendations related to maternal health, show a significant correlation with reductions in MMR over time.</p>
        <br>
        <h3>Summary of methodology</h3>
                <b>Identification of health-related recommendations and thematic classification</b>
        <p>We first developed a rule-based text classification algorithm to identify health-related themes from all available UPR recommendations (obtained from the <a href='https://uhri.ohchr.org/en/our-data-api' target='_blank'>Universal Human Rights Index</a>). We used a <a href='https://iris.who.int/handle/10665/277114' target='_blank'>2019 report from the WHO</a> to further classify the recommendations into thematic groups. For each thematic group, a dictionary of keywords and term combinations was developed and matched against the recommendation text. A single recommendation could match several thematic groups.
        
        <p>The “Maternal health” thematic category including the following  dictionary of keywords: \"obstetric,\" \"prenatal,\" \"postnatal,\" \"miscarriage,\" and \"maternal mortality.\" The algorithm also identified recommendations containing specific combinations of terms linking pregnancy to healthcare access (e.g., \"pregnant\" appearing in conjunction with \"healthcare,\" \"medical care,\" or \"free access\"). Recommendations primarily addressing abortion were conditionally classified as maternal health if they explicitly contextualized abortion access within the framework of saving the woman’s life or preserving her physical health. Linguistic false positives were explicitly excluded from the matches.</p>

        <b>Statistical analysis</b>
        <p>Using a linear mixed-effects model to account for individual country trends, we estimated trends in MMR over time as a function of engagement with UPR recommendations related to maternal health. We specifically tested for a three-way interaction between time, the number of recommendations received, and the proportion of recommendations supported, which allowed us to observe whether engagement with the UPR process was associated with faster rates of MMR reduction.</p>
        <p>We visualized these results by comparing the predicted rates of decline for countries with varying levels of recommendation volume (e.g. 5 vs. 15 recommendations) and with varying levels of recommendation acceptance (e.g., 50% vs. 90% support). Pairwise slope comparisons were calculated to assess the statistical differences. All analyses were performed using R.</p>

        <b>Summary of Results</b>
        <p>We found that a country's support of UPR recommendations on maternal health was associated with a faster decline in MMR. This effect was much stronger when a country received a higher number of the recommendations. When a country received only 5 recommendations (left panel of the figure above), the difference in the rate of MMR reduction between supporting 90% and supporting 50% was minimal but still statistically significant (p = 0.042). However, when a country received 15 recommendations (right panel), supporting 90% of the recommendations was associated with a significantly faster reduction in MMR over time compared to supporting only 50% (<b>p = 0.013</b>).</p>
        <b>Conclusion</b>
        <p>This preliminary analysis suggests that the UPR process may have impact in contributing towards positive health outcomes as demonstrated by the relationship between the UPR recommendations pertaining to maternal health and reduction of MMR over time.</p>
        <p>It is important to note that these results should be interpreted with caution, as this analysis cannot establish causality. Nevertheless, it signifies a potentially important role of engagement with the UPR process and its associated peer review process in enhancing political support and attention for critical health challenges.</p>
        "
                         )
                       )
                     )
                )
              ),
              markdown("<p>Contact us at info@cehdi.org for more information or to give feedback.</p>")
            )
  ),
  
  ### UPR recommendations ----------------
  nav_menu(title = "UPR recommendations", icon = icon("people-arrows"),
           #### UPR: Regional -----------------------
           nav_panel(title = "By Region", value = "upr_region", icon = icon("globe-africa"),
                     # uiOutput("upr_summary_regional"),
                     layout_column_wrap(
                       col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                       navset_card_tab(
                         full_screen = TRUE,
                         # title = "Regional Recommendation Themes",
                         nav_panel("Health-related Recommendations", 
                                   card(
                                     # fill = FALSE,
                                     card_body(
                                       min_height = 300,
                                       plotlyOutput("plotly_UPR_regional")
                                     ),
                                     card_footer(
                                       downloadButton(
                                         outputId = "download_plotly_UPR_regional",
                                         label = "Download as PNG"
                                       ),
                                       downloadButton(
                                         outputId = "download_plotly_UPR_regional_fr",
                                         label = "Télécharger (français)"
                                       )
                                     )
                                   )),
                         nav_panel("Per UPR Cycle",
                                   card(
                                     card_body(
                                       min_height = 300,
                                       plotlyOutput("plotly_UPR_regional_cycle")
                                     )
                                   )
                         ),
                         nav_panel("Proportion Health-Related",
                                   card(
                                     full_screen = TRUE,
                                     fill = FALSE,
                                     card_body(plotOutput("global_plot")),
                                     card_footer(
                                       downloadButton(
                                         outputId = "download_global_plot",
                                         label = "Download as PNG"
                                       ),
                                       downloadButton(
                                         outputId = "download_global_plot_fr",
                                         label = "Télécharger (français)"
                                       )
                                     )
                                   )
                         ),
                         nav_panel("Recommending states",
                                   card(
                                     # fill = FALSE,
                                     full_screen = TRUE,
                                     # card_header("Recommending States (top 20)"),
                                     card_body(
                                       plotlyOutput("plotly_UPR_regional_recommending")
                                     )
                                   )
                         )
                       ),
                       layout_column_wrap(
                         navset_card_tab(
                           id = "table_tabs_regional",
                           full_screen = TRUE,
                           nav_panel("Health-related recommendations", value = "health",
                                     card_body(fill = TRUE, min_height = 450,
                                               uiOutput("clear_click_regional_ui"),
                                               DTOutput("plotly_table_regional", fill = TRUE))),
                           nav_panel("All recommendations", value = "all",
                                     card_body(fill = TRUE, min_height = 450,
                                               DTOutput("table_all_regional", fill = TRUE))),
                           footer = card_footer(uiOutput("regional_downloads_ui"))
                         )
                       )
                     )
           ),
           
           #### UPR - SuR2 ----------------------------------------------------------
           nav_panel(title = "By State", value = "upr_state", icon = icon("flag"),
                     # uiOutput("upr_summary_SUR"),
                     layout_column_wrap(
                       col_widths = breakpoints(sm = 12, lg = c(6, 6)),
                       navset_card_tab(
                         full_screen = TRUE,
                         nav_panel("Health-related Recommendations", 
                                   card(
                                     # fill = FALSE,
                                     card_body(
                                       min_height = 450,
                                       plotlyOutput("plotly_UPR_SUR")
                                     ),
                                     card_footer(
                                       downloadButton(
                                         outputId = "download_plotly_UPR_SUR",
                                         label = "Download as PNG"
                                       ),
                                       downloadButton(
                                         outputId = "download_plotly_UPR_SUR_fr",
                                         label = "Télécharger (français)"
                                       )
                                     )
                                   )),
                         nav_panel("Per UPR Cycle", 
                                   card(
                                     card_body(
                                       min_height = 450,
                                       plotlyOutput("plotly_UPR_SUR_cycle")
                                     )
                                   )
                         ),
                         nav_panel("Proportion Health-Related",
                                   card(
                                     full_screen = TRUE,
                                     fill = FALSE,
                                     card_body(plotOutput("plot")),
                                     card_footer(
                                       downloadButton("download_selection_SUR", "Download selection (csv)"),
                                       downloadButton(
                                         outputId = "download_rec_plot_object",
                                         label = "Download as PNG"
                                       ),
                                       downloadButton(
                                         outputId = "download_rec_plot_object_fr",
                                         label = "Télécharger (français)"
                                       )
                                     )
                                   )
                         ),
                         nav_panel("Recommending states",
                                   card(
                                     fill = FALSE,
                                     full_screen = TRUE,
                                     # card_header("Recommending States (top 20)"),
                                     card_body(
                                       plotlyOutput("plotly_UPR_SUR_recommending")
                                     )
                                   )
                         )
                       ),
                       layout_column_wrap(
                         navset_card_tab(
                           id = "table_tabs_SUR",
                           full_screen = TRUE,
                           nav_panel("Health-related", value = "health",
                                     card_body(fill = TRUE, min_height = 450,
                                               uiOutput("clear_click_SUR_ui"),
                                               DTOutput("plotly_table_SUR", fill = TRUE))),
                           nav_panel("All recommendations", value = "all",
                                     card_body(fill = TRUE, min_height = 450,
                                               DTOutput("table_all_SUR", fill = TRUE))),
                           footer = card_footer(uiOutput("SUR_downloads_ui"))
                         )
                       )
                     )
           )
  ),
  
  ### UHC ---------------------
  nav_panel(title = "Universal Health Coverage", value = "uhc", icon = icon("umbrella"),
            # markdown("UHC: Universal Health Coverage"),
            layout_column_wrap(
              layout_column_wrap(
                width=1,
                # card(full_screen = TRUE,card_header("UHC Service Coverage Index (2021)"), plotOutput("UHC_map")),
                card(full_screen = TRUE, 
                     # fill=FALSE,
                     card_header("UHC Service Coverage Index (2023)"),
                     markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/uhc-index-of-service-coverage' target='_blank'>WHO</a>"),
                     leafletOutput("UHC_map_interactive")),
                card(full_screen = TRUE, 
                     # fill=FALSE,
                     card_header("UHC sub-index on reproductive, maternal, newborn, and child health (2023)"),
                     markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/uhc-sci-components-reproductive-maternal-newborn-and-child-health' target='_blank'>WHO</a>"),
                     leafletOutput("UHC_RMNCH_map_interactive"))
                # card(full_screen = TRUE,card_header("UHC sub-index on RMNCH (2021)"), plotOutput("UHC_RMNCH_map"))
              ),
              card(full_screen = TRUE, card_header("UHC indices over time"), plotOutput("UHC_trend"))
            )
  ),
  
  ### Cervical Cancer ------------------------------
  nav_panel(title = "Cervical cancer", value = "cervical", icon = icon("ribbon"),
            navset_underline(
              
              #### Tab 1: Mortality -----------------------------------
              nav_panel(
                title = "Mortality Rate",
                layout_columns(
                  # col_widths = breakpoints(sm = c(12, 12), md = c(6, 6)),
                  
                  ##### Left: map + trend -------------------------------------------
                  card(full_screen = TRUE,
                       card_header("Cervical Cancer Mortality Rate"),
                       markdown("Age-standardized mortality rate per 100,000 women.
  
  Data: <a href='https://vizhub.healthdata.org/gbd-results/?params=gbd-api-2023-public/f68172d51927f14d97fe06a2caf6cc5b' target='_blank'>GBD (2023)</a>"),
                       leafletOutput("ccmortality_map_interactive"),
                  ),
                  
                  ##### Right: explanation -------------------------------------------
                  card(full_screen = TRUE,
                       card_header("Historical Cervical Cancer Mortality Rate"),
                       markdown(
                         "The dashed vertical line on the trend chart below, when shown, marks the year the selected country introduced HPV vaccination into its national immunization program."
                       ),
                       plotlyOutput("ccmr_trend"),
                  )
                )
              ),
              
              ##### Tab 2: HPV Vaccination -----------------------------------
              nav_panel(
                title = "HPV Vaccination",
                layout_columns(
                  card(full_screen = TRUE,
                       card_header("HPV Vaccination Coverage (2025)"),
                       leafletOutput("hpv_coverage_map_interactive", height = "400px")
                  ),
                  card(fill = FALSE,
                       card_header(shiny::icon("circle-info")),
                       markdown(
                         "**HPV Vaccination Coverage (%)**: Coverage of girls fully vaccinated against HPV by age 15 (final dose of the recommended schedule).

As of 2025, 32 countries had not reported a vaccination coverage level and are shown as no data on the map.

- **Fully vaccinated**: completion of the recommended schedule, one or two doses depending on the national schedule in place.
- **At least 1 dose**: girls who received at least one dose of the HPV vaccine by age 15, whether or not they completed the full recommended schedule.

Data: <a href='https://immunizationdata.who.int/global/wiise-detail-page/human-papillomavirus-(hpv)-vaccination-coverage?CODE=Global&GROUP=Countries&ANTIGEN=&YEAR=' target='_blank'>WHO — HPV vaccination coverage</a> and <a href='https://immunizationdata.who.int/global/wiise-detail-page/introduction-of-hpv-(human-papilloma-virus)-vaccine?ISO_3_CODE=&YEAR=' target='_blank'>WHO — HPV vaccine introduction status</a>"
                       )
                  )
                )
              ),
              
              #### Tab 3: Cervical Screening -----------------------------------
              nav_panel(
                title = "Cervical Cancer Screening",
                layout_columns(
                  card(full_screen = TRUE,
                       card_header(
                         div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2",
                             span("Cervical Screening Coverage (2019)"),
                             selectInput(
                               "screening_period", NULL,
                               choices = c(
                                 "Lifetime" = "TIMEPERIOD_TIMEPERIOD_EVER_LIFETIME",
                                 "Last 5 years"             = "TIMEPERIOD_TIMEPERIOD_LAST05YEARS",
                                 "Last 3 years"             = "TIMEPERIOD_TIMEPERIOD_LAST03YEARS",
                                 "Last year"                = "TIMEPERIOD_TIMEPERIOD_LAST01YEAR"
                               ),
                               selected = "TIMEPERIOD_TIMEPERIOD_LAST05YEARS",
                               width = "220px"
                             )
                         )
                       ),
                       leafletOutput("screening_coverage_map_interactive", height = "400px")
                  ),
                  card( fill = FALSE,
                        card_header(shiny::icon("circle-info")),
                        markdown(
                          "**Cervical Cancer Screening Coverage (%)**: Percentage of women aged 30–49 who report being screened for cervical cancer, using any WHO-recognized test : HPV DNA testing, cytology, or visual inspection with acetic acid (VIA). 
                   
**Screening period**: The dropdown above the map controls the recall period used to define screening status. *Lifetime* reflects the proportion of women ever screened, while *Last 5 years*, *Last 3 years*, and *Last year* restrict this to screening occurring within the specified period.

                   
Note: this indicator captures screening with *any* test type; the 70% target specifically calls for a *high-performance* (HPV DNA) test.

Data: <a href='https://www.who.int/data/gho/info/gho-odata-api' target='_blank'>WHO GHO</a>"
                        )
                  )
                )
              )
            )
  ),
  ### Mother & child health ------------------------------
  nav_menu(title = "Mother & child health", icon = icon("person-breastfeeding"),
           "Maternal health",
           #### Maternal mortality -----------------------
           nav_panel(title = "Maternal mortality", value = "mmr", icon = icon("house-medical"),
                     markdown("<strong>Maternal Mortality Ratio (MMR):</strong> Number of maternal deaths per 100,000 live births."),
                     layout_column_wrap(
                       full_screen = TRUE,
                       style = css(grid_template_columns = "1fr 1fr"),
                       layout_column_wrap(
                         width=1,
                         style = css(grid_template_rows = "6fr 5fr"),
                         # card(full_screen = TRUE,card_header("MMR Estimate Map (2023)"), plotOutput("mmr_map")),
                         card(
                           full_screen = TRUE,
                           # fill=FALSE,
                           card_header("MMR estimates in 2023"), 
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/maternal-mortality-ratio-(per-100-000-live-births)' target='_blank'>WHO</a>"),
                           leafletOutput("mmr_map_interactive")
                         ),
                         card(full_screen = TRUE,card_header("MMR trends"), plotOutput("mmr_time_plot_neighbors"))
                       ),
                       navset_card_tab(
                         # title = "Causes of Maternal Death",
                         full_screen = TRUE,
                         nav_panel("Causes of Maternal Death", plotOutput("mmr_causes", height = "600px")),
                         nav_panel("Causes Over Time", plotOutput("mmr_causes_longitudinal", height = "600px")),
                         nav_panel(
                           shiny::icon("circle-info"),
                           markdown("The below *abbreviated definitions* were compiled from the **IHME's** <a href='https://www.healthdata.org/research-analysis/diseases-injuries-risks/factsheets-hierarchy' target='_blank'>factsheets pages for the level 4 causes of maternal disorders</a>:  
                  
**Maternal haemorrhage** includes both postpartum haemorrhage (defined as blood loss ≥500 ml for vaginal delivery and ≥1000 ml for caesarean delivery) and antepartum haemorrhage (defined as vaginal bleeding from any cause at or beyond 20 weeks of gestation).  

**Maternal sepsis** is defined as a temperature <36°C or >38°C and clinical signs of shock (systolic blood pressure <90 mmHg and tachycardia >120 bpm). **Other maternal infections** are defined as any maternal infections excluding HIV, STI, or not related to pregnancy. 

**Maternal hypertensive disorders** include gestational hypertension (onset after 20 weeks gestation), pre-eclampsia, severe preeclampsia, and eclampsia, but exclude chronic hypertension (onset prior to pregnancy or prior to 20 weeks gestation) unless superimposed preeclampsia or eclampsia develop.

**Maternal obstructed labour and uterine rupture** aggregates obstructed labour (arrest in the first or second stage of active labour despite sufficient contractions), uterine rupture (non-surgical breakdown of uterine wall), and fistula (an abnormal opening between the vagina and the bladder or rectum following childbirth). 

**Abortion** is defined as elective or medically indicated termination of pregnancy at any gestational age. **Miscarriage** is defined as spontaneous loss of pregnancy before 24 weeks of gestation with complications requiring medical care.

**Ectopic pregnancy** is defined as pregnancy occurring outside of the uterus.

**Indirect maternal deaths** are due to existing diseases that are exacerbated by pregnancy. Examples include maternal infections and parasitic diseases complicating pregnancy, childbirth, and the puerperium, and diabetes in pregnancy, childbirth, and the puerperium. 

**Late maternal deaths** are deaths that occur six weeks to one year after the end of pregnancy, excluding incidental deaths.

**Maternal deaths aggravated by HIV/AIDS** are deaths occurring in HIV-positive women whose pregnancy has exacerbated their HIV/AIDS, leading to death.

**Other direct maternal disorders** encompasses a wide range of maternal disorders that do not map to other diseases in the GBD cause list, including other fatal or non-fatal complications occurring during pregnancy, childbirth, and the postpartum period.")
                         )
                       )
                     )
           ),
           
           #### Skilled birth attendance ------------------------
           nav_panel(title = "Skilled birth attendance", value = "sba", icon=icon("user-nurse"),
                     layout_column_wrap(
                       layout_column_wrap(
                         width=1,
                         card(
                           full_screen = TRUE,
                           card_header("Births attended by skilled health personnel (%), latest year"),
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/births-attended-by-skilled-health-personnel-(-)' target='_blank'>WHO</a>"),
                           leafletOutput("skilled_birth_map_interactive")
                           # ,plotOutput("skilled_birth")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Trends vs. Neighbors"), 
                           plotOutput("skilled_birth_plot_neighbors")
                         )
                       ),
                       layout_column_wrap(
                         width=1,
                         card(
                           full_screen = TRUE,
                           card_header("Proportion of births delivered in a health facility (%), latest year"),
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/institutional-births-(-)' target='_blank'>WHO</a>"),
                           leafletOutput("institutional_birth_map_interactive")
                           # ,plotOutput("births_facility")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Trends vs. Neighbors"), 
                           plotOutput("births_facility_plot_neighbors")
                         )
                       )
                     )
           ),
           "----",
           "Child health",
           #### Child mortality -----------------------
           nav_panel(title = "Child mortality", value = "child_mortality", icon = icon("child"),
                     layout_column_wrap(
                       layout_column_wrap(
                         width = 1,
                         card(
                           full_screen = TRUE,
                           card_header("Under-five mortality rate, per 1,000 live births (latest year available)"),
                           markdown("Probability of dying before age 5 (SDG 3.2.1). Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/under-five-mortality-rate-(probability-of-dying-by-age-5-per-1000-live-births)' target='_blank'>WHO</a>"),
                           leafletOutput("u5mr_map_interactive")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Trends vs. Neighbors"),
                           plotOutput("u5mr_plot_neighbors")
                         )
                       ),
                       layout_column_wrap(
                         width = 1,
                         card(
                           full_screen = TRUE,
                           card_header("Neonatal mortality rate, per 1,000 live births (latest year available)"),
                           markdown("Deaths in the first 28 days of life (SDG 3.2.2). Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/neonatal-mortality-rate-(per-1000-live-births)' target='_blank'>WHO</a>"),
                           leafletOutput("nmr_map_interactive")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Trends vs. Neighbors"),
                           plotOutput("nmr_plot_neighbors")
                         )
                       )
                     )
           ),
           #### Immunization -----------------------
           nav_panel(title = "Immunization", value = "immunization", icon = icon("syringe"),
                     layout_column_wrap(
                       full_screen = TRUE,
                       style = css(grid_template_columns = "1fr 1fr"),
                       card(
                         full_screen = TRUE,
                         card_header("DTP3 coverage among 1-year-olds, official national estimate (%, latest year available)"),
                         markdown("Third dose of diphtheria-tetanus-pertussis vaccine, as estimated and reported by national authorities. Values above 100% can occur when the target population is underestimated. Data: <a href='https://immunizationdata.who.int/global/wiise-detail-page/diphtheria-tetanus-toxoid-and-pertussis-(dtp)-vaccination-coverage' target='_blank'>WHO Immunization Data portal</a>"),
                         leafletOutput("dtp3_map_interactive")
                       ),
                       card(
                         full_screen = TRUE,
                         card_header("Trends vs. Neighbors: official national estimate and WHO/UNICEF estimate"),
                         plotOutput("dtp3_plot_neighbors")
                       )
                     )
           ),
           "----",
           "Reproductive health",
           #### Family planning ------------------------
           nav_panel(title = "Family planning", value = "fp", icon = icon("people-group"),
                     # "Family planning",
                     layout_column_wrap(
                       full_screen = TRUE,
                       style = css(grid_template_columns = "1fr 1fr"),
                       # card(
                       #   fill = FALSE,
                       #   full_screen = TRUE,
                       #   card_header("Met Need for Family planning (%)"),
                       #   plotOutput("family_planning")
                       # )
                       card(full_screen = TRUE, 
                            # fill=FALSE,
                            card_header("Met need for family planning using modern methods (%, latest year available)"),
                            markdown("Women of reproductive age (aged 15-49 years) who have their need for family planning satisfied with modern methods (%). Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/proportion-of-women-of-reproductive-age-who-have-their-need-for-family-planning-satisfied-with-modern-methods' target='_blank'>WHO</a>"),
                            leafletOutput("family_planning_map_interactive")),
                       layout_column_wrap(
                         width=1,
                         style = css(grid_template_rows = "1fr 1fr"),
                         card(
                           full_screen = TRUE,
                           card_header("Adolescent birth rate, per 1000 women aged 15-19 (latest year available)"),
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/adolescent-birth-rate-(per-1000-women-aged-15-19-years)' target='_blank'>WHO</a>"),
                           leafletOutput("adolescent_birth_map_interactive")
                           # card_header("Estimated Unintended Pregnancy Rate (2015-2019)"),
                           # plotOutput("unintended_pregnancy")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Estimated unintended pregnancy rate, per 1,000 (annual estimate for the period 2015-2019)"),
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/SRH_PREGNANCY_UNINTENDED_RATE' target='_blank'>WHO</a>"),
                           leafletOutput("unintended_pregnancy_map_interactive")
                           # card_header("Estimated Unintended Pregnancy Rate (2015-2019)"),
                           # plotOutput("unintended_pregnancy")
                         )
                       )
                     )
           ),
           
           #### Abortion ------------------------
           nav_panel(title = "Abortion", value = "abortion", icon = icon("prescription-bottle-medical"),
                     layout_column_wrap(
                       card(
                         # fill = FALSE,
                         full_screen = TRUE,
                         card_header("Abortion Laws (evaluated June 2023)"),
                         leafletOutput("abortion_laws_map_interactive"),
                         # plotOutput("abortion_map_sur"),
                         markdown("Data: <a href='https://reproductiverights.org/maps/worlds-abortion-laws/' target='_blank'>Center for Reproductive Rights</a>")
                       ),
                       layout_column_wrap(
                         width = 1,
                         card(
                           full_screen = TRUE,
                           card_header("Estimated abortion rate, per 1,000 (annual estimate for the period 2015-2019)"),
                           markdown("Data: <a href='https://www.who.int/data/gho/data/indicators/indicator-details/GHO/SRH_ABORTION_RATE' target='_blank'>WHO</a>"),
                           leafletOutput("abortion_rate_map_interactive")
                           # plotOutput("abortion_rate")
                         ),
                         card(
                           full_screen = TRUE,
                           card_header("Maternal deaths attributed to abortion and miscarriage in 2021 (per 100,000)"),
                           markdown("Data: <a href='https://gbd2021.healthdata.org/gbd-results/' target='_blank'>GBD Study</a>"),
                           leafletOutput("abortion_deaths_map_interactive")
                           # plotOutput("abortion_rate")
                         )
                       )
                     )
           ),
  ),
  
  ## Legal framework  ------------------
  nav_panel(title = "Legal framework", value = "legal", icon = icon("building-columns"),
            # "Family planning",
            layout_column_wrap(
              full_screen = TRUE,
              style = css(grid_template_columns = "1fr 1fr"),
              card(
                # fill = FALSE,
                full_screen = TRUE,
                card_header("Does the constitution explicitly guarantee an approach to the right to health? (as of June 2024)"),
                markdown("Approaches to health include the right to health, public health, or medical care. Data: <a href='https://www.worldpolicycenter.org/policies/does-the-constitution-explicitly-guarantee-an-approach-to-the-right-to-health' target='_blank'>World Policy Center</a>"),
                leafletOutput("const_anyhealth_map_interactive")
                # plotOutput("constitution_const_anyhealth")
              ),
              # card(
              #   full_screen = TRUE,
              #   card_header("Status of ratification of the International Covenant on Economic, Social and Cultural Rights (as of October 2025)"),
              #   markdown("Data: <a href='https://indicators.ohchr.org' target='_blank'>OHCHR</a>"),
              #   leafletOutput("ICESCR_status_map_interactive")
              # ),
              navset_card_tab(
                # title = "Causes of Maternal Death",
                full_screen = TRUE,
                nav_panel("International Covenant on Economic, Social and Cultural Rights", 
                          markdown("Status of ratification (as of October 2025). Data: <a href='https://indicators.ohchr.org' target='_blank'>OHCHR</a>"),
                          leafletOutput("ICESCR_status_map_interactive")),
                nav_panel(
                  shiny::icon("circle-info"),
                  markdown(
                    "The <a href='https://www.ohchr.org/en/health' target='_blank'>**Right to Health**</a>, as enshrined in <a href='https://www.ohchr.org/en/instruments-mechanisms/instruments/international-covenant-economic-social-and-cultural-rights#article-12' target='_blank'>Article 12 of the International Convenant on Economic, Social and Cultural Rights</a>, is an inclusive human right that extends beyond timely and appropriate health care to encompass the underlying determinants of health. It forms an essential part of States’ obligations under international human rights law and provides a binding normative framework for advancing well-being, equity, and dignity across all sectors of society.  
                           
Under the Right to Health, States have the following obligations:  
-  **Respect**: refrain from directly or indirectly interfering with the enjoyment of the right to health.  
-  **Protect**: take effective measures to prevent third parties from undermining or violating the guarantees of the right to health.  
-  **Fulfill**: adopt appropriate legislative, administrative, budgetary, judicial, promotional, and other measures toward the full realization of the right to health."
                  )
                )
              )
            )
  ),
  
  nav_spacer(),
  nav_item(
    tags$a(
      shiny::icon("github", class = "fa-1x"), # The GitHub icon  
      # "Source",              # Optional text next to the icon
      href = "https://github.com/CeHDI-Foundation/UPR-Health-Explorer", # <-- REPLACE with your repo URL
      target = "_blank"      # Opens the link in a new tab
    )
  )
)

# 3. SERVER: REACTIVE LOGIC ============================
server <- function(input, output, session) {
  
  ## Plot width expressions -----------
  # This reactive expression captures the real-time width of our plot container.
  # It's debounced to wait 500ms after a resize before updating.
  plot_width_mmr_neighbors <- reactive({
    session$clientData$output_mmr_time_plot_neighbors_width
  }) |> debounce(500)
  
  plot_width_skilled_birth_neighbors <- reactive({
    session$clientData$output_skilled_birth_plot_neighbors_width
  }) |> debounce(500)
  
  plot_width_births_facility_neighbors <- reactive({
    session$clientData$output_births_facility_plot_neighbors_width
  }) |> debounce(500)
  
  plot_width_UHC_neighbors <- reactive({
    session$clientData$output_UHC_trend_width
  }) |> debounce(500)
  
  ## Sidebar visibility per tab -----------------------------------------------
  # Closed by default (see `open = "closed"` in the sidebar UI) so the landing
  # page shows the full-width hero; opens automatically once the visitor
  # moves to any data page, and closes again if they come back to the hero.
  
  observe({
    is_landing <- identical(input$main_navbar, "landing")
    sidebar_open <- isTRUE(input$main_sidebar)
    cls <- if (is_landing || sidebar_open) "sidebar-toggle-white" else "sidebar-toggle-blue"
    session$sendCustomMessage("toggle-arrow-style", cls)
  }) # color of sidebar toggle arrow
  
  observeEvent(input$main_navbar, {
    if (input$main_navbar == "upr_region") {
      bslib::sidebar_toggle("main_sidebar", open = TRUE, session = session)
    } else if (input$main_navbar %in% country_dependent_tabs && !isTruthy(input$selected_SUR)) {
      bslib::sidebar_toggle("main_sidebar", open = TRUE, session = session)
    } else {
      bslib::sidebar_toggle("main_sidebar", open = FALSE, session = session)
    }
  }, ignoreInit = TRUE)
  
  # Once a country gets picked while the sidebar was auto-opened for this reason, close it again
  observeEvent(input$selected_SUR, {
    if (!isTruthy(input$selected_SUR)) {
      if (isTruthy(input$hero_country)) {
        updateSelectizeInput(session, "hero_country", selected = "")
      }
    } else if (!identical(input$hero_country, input$selected_SUR)) {
      updateSelectizeInput(session, "hero_country", selected = input$selected_SUR)
    }
  }, ignoreInit = TRUE)
  
  
  ## Hero panel (Health & Rights Observatory landing) ------------------------
  # Country-only now (region selection lives in the sidebar, not the hero).
  # "Explore Data" resets the sidebar's regional filters to Global before
  # setting the state, so the chosen country is always a valid selection
  # regardless of whatever region filter the sidebar was previously on.
  
  # Small illustrative map: greys out the globe, highlights the hero's
  # selected country in red (mirrors the sidebar's global_map).
  output$hero_map <- renderPlot({
    sel <- input$hero_country
    if (is.null(sel)) sel <- ""
    
    base_map <- state_geo |>
      mutate(hero_sel = factor(
        case_when(
          country == sel ~ "Country",
          .default = "Other"
        ),
        levels = c("Country", "Other")
      )) |>
      ggplot(aes(geometry = polygon, fill = hero_sel, color = hero_sel)) +
      geom_sf(linewidth = 0.15) +
      scale_fill_manual(values = c("Country" = "#ec5557", "Other" = "grey90")) +
      scale_color_manual(values = c("Country" = "#ec5557", "Other" = "grey90")) +
      theme_void() +
      guides(fill = "none", color = "none") +
      theme(plot.margin = margin(0, 0, 0, 0))
    
    if (nzchar(sel)) {
      sur_row <- state_geo |> filter(country == sel)
      area_val <- sur_row |> st_area() |> as.numeric()
      if (length(area_val) > 0 && area_val <= 10^11) {
        bbox_sel <- sur_row |> st_bbox()
        base_map <- base_map + geom_rect(
          aes(
            xmin = bbox_sel["xmin"] - 2,
            xmax = bbox_sel["xmax"] + 2,
            ymin = bbox_sel["ymin"] - 2,
            ymax = bbox_sel["ymax"] + 2
          ),
          fill = "transparent",
          color = "tomato2",
          linewidth = 0.5
        )
      }
    }
    
    base_map
  })
  
  # Shared logic: push the hero's chosen country into the sidebar's country
  # selector (region filters reset to Global so the choice is always valid).
  sync_hero_country_to_sidebar <- function(country) {
    updateSelectInput(session, "selected_regional_grouping", selected = "Global")
    updateSelectInput(session, "selected_region", choices = "Global", selected = "Global")
    updateSelectInput(
      session, "selected_SUR",
      choices = state_geo |>
        filter(!country %in% c("Western Sahara", "Greenland",
                               "Palestine", "Vatican", "Siberian Artifact")) |>
        select(country) |> distinct() |> arrange(country) |> pull(country),
      selected = country
    )
  }
  
  # React the moment a country is picked in the hero card — no button needed
  observeEvent(input$hero_country, {
    req(input$hero_country)
    sync_hero_country_to_sidebar(input$hero_country)
  }, ignoreInit = TRUE)
  
  # "Explore Data": same sync (redundant if hero_country observer already ran,
  # but harmless), then jump to "By State"
  observeEvent(input$hero_explore, {
    req(input$hero_country)
    sync_hero_country_to_sidebar(input$hero_country)
    updateNavbarPage(session, "main_navbar", selected = "upr_state")
  })
  
  ## About page options ------------------------
  
  # observeEvent(input$home_button, {
  #   updateNavbarPage(
  #     session = session,
  #     inputId = "main_navbar",
  #     selected = "HaRO" # The title of the first nav_panel
  #   )
  # })
  
  observeEvent(input$upr_image_expand, {
    showModal(modalDialog(
      # title = "Graphical overview of the UPR process",
      img(src = "WHO_UPR2.png", style = "width: 100%"),
      size = "xl",           # Make the modal large
      easyClose = TRUE,     # Allow closing by clicking outside
      footer = NULL         # Remove the default buttons
    ))
  })
  
  observeEvent(input$upr_analysis, {
    showModal(modalDialog(
      # title = "Trend analysis of States’ maternal mortality ratios (MMR) over time compared with engagement with UPR recommendations related to maternal health",
      img(src = "full_plot.png", style = "width: 100%"),
      size = "l",           # Make the modal large
      easyClose = TRUE,     # Allow closing by clicking outside
      footer = NULL         # Remove the default buttons
    ))
  })
  
  ## Reactive Expressions for Data Filtering ---------------------------------
  state_geo_reactive <- reactive({
    if (input$selected_regional_grouping == "Sub-regions (UN M49)") {
      state_geo |> mutate(region_dashboard = subregion)
    } else if (input$selected_regional_grouping == "World Bank regions") {
      state_geo |> mutate(region_dashboard = wbregion)
    } else if (input$selected_regional_grouping == "WHO regions") {
      state_geo |> mutate(region_dashboard = WHO_region)
    }else if (input$selected_regional_grouping == "ECSA-HC Membership") {
      state_geo |> mutate(region_dashboard = ECSA_status)
    } else if (input$selected_regional_grouping == "Fragile and Conflict-affected States (2026)") {
      state_geo |> mutate(region_dashboard = FCS_status)
    } else if (input$selected_regional_grouping == "CARICOM Membership") {
      state_geo |> mutate(region_dashboard = CARICOM_status)
    } else if (input$selected_regional_grouping == "OACPS Membership") {
      state_geo |> mutate(region_dashboard = OACPS_status)
    } else if (input$selected_regional_grouping == "OACPS Member regions") {
      state_geo |> mutate(region_dashboard = OACPS_region)
    } else if (input$selected_regional_grouping == "COMESA Membership") {
      state_geo |> mutate(region_dashboard = COMESA_status)
    } else if (input$selected_regional_grouping == "South Centre Membership") {
      state_geo |> mutate(region_dashboard = SC_status)
    } else {
      state_geo |> mutate(region_dashboard = "Global")
    }
  })
  
  
  sdg_data_dashboard <- reactive({
    sdg_data |>
      left_join(state_geo_reactive() |>
                  st_drop_geometry() |>
                  select(country, region_dashboard),
                by = c("state_under_review" = "country"))
  })
  
  # Filter for the selected State Under Review (SUR)
  filtered_upr <- reactive({
    req(input$selected_SUR)
    sdg_data_dashboard() |>
      filter(state_under_review == input$selected_SUR)
  })
  
  # Filter for the selected Region
  filtered_upr_region <- reactive({
    if (input$selected_region == "Global") {
      sdg_data_dashboard()
    } else {
      sdg_data_dashboard() |>
        filter(region_dashboard == input$selected_region)
    }
  })
  
  region_selection <- reactive({
    if (input$selected_region == "Global") {
      state_geo_reactive()
    } else {
      state_geo_reactive() |>
        filter(region_dashboard == input$selected_region)
    }
  })
  
  ## Observers for Dynamic UI Updates --------------------------------------
  observeEvent(input$selected_regional_grouping, {
    if (input$selected_regional_grouping == "Global") {
      # If the top-level grouping is "Global", force the region to "Global" as well.
      updateSelectInput(
        session, "selected_region",
        choices = "Global",
        selected = "Global"
      )
    } else {
      # Otherwise, populate the region dropdown with the appropriate sub-regions.
      updateSelectInput(
        session, "selected_region",
        choices = levels(state_geo_reactive()$region_dashboard)
      )
    }
  })
  
  observeEvent(input$selected_region, {
    choices <- region_selection() |> 
      filter(!country %in% c("Western Sahara","Greenland" ,
                             "Vatican",
                             "Siberian Artifact")) |>  
      select(country) |> distinct() |> arrange(country) |> 
      pull(country)
    
    current <- input$selected_SUR
    new_selected <- if (isTruthy(current) && current %in% choices) current else ""
    
    updateSelectInput(
      session, "selected_SUR",
      choices = choices,
      selected = new_selected
    )
  }, ignoreInit = TRUE)
  
  ## Helper Reactives for Plotting -----------------------------------------
  SUR_region <- reactive({
    req(input$selected_SUR)
    state_geo_reactive()[state_geo_reactive()$country == input$selected_SUR, ]$region_dashboard
  })
  
  SUR_WHOregion <- reactive({
    req(input$selected_SUR)
    state_geo_reactive()[state_geo_reactive()$country == input$selected_SUR, ]$WHO_region
  })
  
  SUR_subregion <- reactive({
    req(input$selected_SUR)
    state_geo_reactive()[state_geo_reactive()$country == input$selected_SUR, ]$subregion
  })
  
  sur_area <- reactive({
    req(input$selected_SUR)
    state_geo_reactive() |>
      filter(country %in% c(input$selected_SUR)) |>
      st_area() |> as.numeric()
  })
  coord_selected_SUR <- reactive({
    if (isTruthy(input$selected_SUR)) {
      state_geo_reactive() |> 
        filter(country %in% c(input$selected_SUR)) |>
        pull(point_centroid)
    } else {
      list(c(10, 15))  # roughly centered world view — match point_centroid's format (lng, lat)
    }
  })
  
  m_zoom <- reactive({
    if (!isTruthy(input$selected_SUR)) return(2)  # world view
    if (sur_area() < 10^8) { 8 } else if (
      sur_area() < 10^9) { 7 } else if (
        sur_area() < 10^10) { 5 } else if (
          sur_area() < 10^11) { 4 } else if (
            sur_area() < 10^12) { 3 } else if (
              sur_area() < 10^13) { 2 } else if (
                sur_area() < 10^15) { 2 } else { 1 }
  })
  
  bbox_selected_SUR <- reactive({
    req(input$selected_SUR)
    (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
      state_geo_reactive() |> 
        st_difference(polygon_shift) |> 
        st_shift_longitude()} else{state_geo_reactive()}) |>
      filter(country %in% c(input$selected_SUR)) |>
      st_bbox()
  })
  
  bbox_SUR_region <- reactive({
    req(SUR_region())
    (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
      state_geo_reactive() |> 
        st_difference(polygon_shift) |> 
        st_shift_longitude()} else{state_geo_reactive()}) |>
      filter(region_dashboard %in% c(SUR_region())) |>
      st_bbox()
  })
  
  bbox_SUR_region_dynamic <- reactive({
    req(SUR_region())
    if(input$selected_regional_grouping == "Global"){
      (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
        state_geo |> 
          st_difference(polygon_shift) |> 
          st_shift_longitude()} else{state_geo}) |>
        filter(WHO_region %in% c(SUR_WHOregion())) |>
        st_bbox()} else{
          (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
            state_geo_reactive() |> 
              st_difference(polygon_shift) |> 
              st_shift_longitude()} else{state_geo_reactive()}) |>
            filter(region_dashboard %in% c(SUR_region())) |>
            st_bbox()}
  })
  
  bbox_SUR_subregion <- reactive({
    (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
      state_geo |> 
        st_difference(polygon_shift) |> 
        st_shift_longitude()} else{state_geo}) |>
      filter(subregion %in% c(SUR_subregion())) |>
      st_bbox()
  })
  
  bbox_SUR_WHOregion <- reactive({
    (if(SUR_WHOregion() == "Western Pacific Region (WPR)"){
      state_geo |> 
        st_difference(polygon_shift) |> 
        st_shift_longitude()} else{state_geo}) |>
      filter(WHO_region %in% c(SUR_WHOregion())) |>
      st_bbox()
  })
  
  
  ## PDF Country profile -------------------------------------------------------
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("CeHDI-Profile-", input$selected_SUR, ".pdf")
    },
    
    content = function(file) {
      withProgress(message = 'Generating your report', value = 0, {
        
        # incProgress(0.1, detail = "--> Preparing template")
        
        # Logic to dynamically get flag image. Flags downloaded from:
        # https://stefangabos.github.io/world_countries/#custom-download
        country_iso2 <- state_geo |> 
          filter(country == input$selected_SUR) |> 
          mutate(iso2=tolower(iso2)) |> 
          pull(iso2) |> 
          unique()
        flag_filename <- paste0(country_iso2, ".png")
        source_flag <- here::here("flags", flag_filename)
        
        # Create a temporary directory for Quarto to work in.
        temp_dir <- tempdir()
        
        # Copy Rmd and other relevant files into that directory (comment out unused versions as needed).
        ## V1
        # temp_report_path <- file.path(temp_dir, "report-template.Rmd")
        # file.copy("report-template.Rmd", temp_report_path, overwrite = TRUE)
        ## V2
        # temp_report_path <- file.path(temp_dir, "report-template-2.Rmd")
        # file.copy("report-template-2.Rmd", temp_report_path, overwrite = TRUE)
        ## V3
        temp_report_path <- file.path(temp_dir, "report-template-3.Rmd")
        file.copy("report-template-3.Rmd", temp_report_path, overwrite = TRUE)
        
        # Remaining code
        file.copy("preamble.tex", temp_dir, overwrite = TRUE)
        file.copy(here("logos", "logo.png"), temp_dir, overwrite = TRUE)
        file.copy(here("logos", "logo2.png"), temp_dir, overwrite = TRUE)
        file.copy(here("www", "WHO_UPR_nobg.png"), temp_dir, overwrite = TRUE)
        file.copy(here("www", "WHO_UPR-removebg3.png"), temp_dir, overwrite = TRUE)
        file.copy(source_flag, temp_dir, overwrite = TRUE)
        file.rename(file.path(temp_dir, flag_filename), 
                    file.path(temp_dir, "countryflag.png"))
        
        incProgress(0.6, detail = "--> Rendering PDF (this may take a moment)")
        # Render the document inside the temporary directory.
        rmarkdown::render(
          input = temp_report_path,
          # output_file = file,
          output_dir = temp_dir,
          output_file = "report.pdf",
          params = list(
            country_name = input$selected_SUR,
            upr_all = upr_themes_all_object(),
            rec_plot = rec_plot_object(),
            # mmr_map_plot = mmr_map_object(),
            bbox_selected_SUR = bbox_selected_SUR(),
            sur_area = sur_area(),
            bbox_SUR_region_dynamic = bbox_SUR_region_dynamic()
          ),
          envir = new.env(parent = globalenv())
        )
        
        # Copy the generated PDF from the temporary directory to the final
        #    download path that Shiny expects.
        file.copy(file.path(temp_dir, "report.pdf"), file, overwrite = TRUE)
        
        incProgress(1, detail = "Done!")
      })
    }
  )
  
  ## PDF JESSE Country profile -------------------------------------------------------
  output$download_report_JESSE <- downloadHandler(
    filename = function() {
      paste0("CeHDI-Profile-", input$selected_SUR, ".pdf")
    },
    
    content = function(file) {
      withProgress(message = 'Downloading your report', value = 0, {
        
        # Copy the generated PDF to the final download path that Shiny expects.
        file.copy(file.path("report_pdfs", paste0(input$selected_SUR,".pdf")), file, overwrite = TRUE)
        
        incProgress(1, detail = "Done!")
      })
    }
  )
  
  ## MAPS (from original sidebar) ------------------------------------------
  output$global_map <- renderPlot({
    sel <- input$selected_SUR
    if (is.null(sel)) sel <- ""
    
    p1 <- state_geo_reactive() |>
      mutate(selected_sur = factor(
        case_when(
          nzchar(sel) & country == sel ~ sel,
          nzchar(sel) & region_dashboard == input$selected_region ~ "Region",
          .default = "Other"
        ),
        levels = c(if (nzchar(sel)) sel else character(0), "Region", "Other")
      )) |>
      ggplot(aes(geometry = polygon, color = selected_sur, fill = selected_sur, lwd = selected_sur)) +
      geom_sf() +
      scale_color_manual(values = setNames(
        c("tomato2", "grey60", "grey85"),
        c(if (nzchar(sel)) sel else "zzz_unused", "Region", "Other")
      ), na.value = "grey85") +
      scale_linewidth_manual(values = setNames(
        c(0.8, 0.3, 0.3),
        c(if (nzchar(sel)) sel else "zzz_unused", "Region", "Other")
      ), na.value = 0.3) +
      scale_fill_manual(values = setNames(
        c("tomato2", "grey70", "grey95"),
        c(if (nzchar(sel)) sel else "zzz_unused", "Region", "Other")
      ), na.value = "grey95") +
      theme_bw() +
      theme(
        panel.grid = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank()
      ) +
      labs(title = NULL, fill = NULL, color = NULL, lwd = NULL) +
      guides(fill = "none", lwd = "none", color = "none")
    
    if (nzchar(sel)) {
      area_val <- state_geo_reactive() |> filter(country == sel) |> st_area() |> as.numeric()
      if (length(area_val) > 0 && area_val <= 10^11) {
        bbox_sel <- state_geo_reactive() |> filter(country == sel) |> st_bbox()
        p1 <- p1 + geom_rect(
          aes(
            xmin = bbox_sel["xmin"] - 2, xmax = bbox_sel["xmax"] + 2,
            ymin = bbox_sel["ymin"] - 2, ymax = bbox_sel["ymax"] + 2
          ),
          fill = "transparent", color = "tomato2", linewidth = 0.5
        )
      }
    }
    
    p1 + theme(plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"))
  })
  
  output$regional_map <- renderPlot({
    p1 <- state_geo_reactive() |>
      mutate(selected_region = factor(case_when(region_dashboard == input$selected_region ~ input$selected_region,
                                                .default = "Other"),
                                      levels = c(input$selected_region, "Other"))) |>
      ggplot(aes(geometry = polygon, color = selected_region, fill = selected_region, lwd = selected_region)) +
      geom_sf() +
      scale_color_manual(values = c("green4", "grey80")) +
      scale_linewidth_manual(values = c(0.8, 0.3)) +
      scale_fill_manual(values = c("green4", "grey90")) +
      theme_bw() +
      theme(
        plot.background = element_rect(fill="transparent", color = NA), 
        panel.background = element_blank(),
        panel.grid = element_blank(),
        axis.text = element_blank(), axis.ticks = element_blank()
      ) +
      labs(
        title = NULL,
        fill = NULL,
        color = NULL, lwd = NULL
      ) +
      guides(
        fill = "none", lwd = "none", color = "none"
      )
    p1 + theme(plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"))
  })
  
  ## UPR: REGIONAL Outputs ----------------------------------------------------
  ### General plot ----------------
  output$global_plot <- renderPlot({
    req(nrow(filtered_upr_region()) > 0) # pause execution until filtered data is ready
    
    build_health_proportion_plot(
      filtered_upr_region(), by_state = FALSE,
      region_name = input$selected_region, lang = "en"
    ) +
      theme(
        panel.grid = element_blank(),
        axis.text.x = element_text(angle = 30, hjust = 0.8,
                                   ,size = 12
        ),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14),
        strip.text = element_text(size = 18),
        # plot.caption = element_text(size = 14),
        legend.position = "bottom",
        # legend.position = c(0, 1),
        # legend.justification = c("left", "top"),
        legend.text = element_text(size = 18),
        legend.background = element_blank(),
        plot.margin = margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"),
        plot.title = ggtext::element_textbox_simple(
          margin = margin(t = 5, b = 10, unit = "pt")
        )
      )
  })
  
  #### Plot downloaders -------------------
  output$download_global_plot <- proportion_png_download(
    filtered_upr_region, reactive(input$selected_region), by_state = FALSE,
    lang = "en", keep_strip = TRUE
  )
  output$download_global_plot_fr <- proportion_png_download(
    filtered_upr_region, reactive(input$selected_region), by_state = FALSE,
    lang = "fr", keep_strip = TRUE
  )
  
  ### Plotly ---------------------
  
  #### All  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_regional_object <- reactive({
    req(nrow(filtered_upr_region()) > 0)
    filtered_upr_region() |>
      summarise_upr_themes() |>
      build_upr_themes_plot(total_n = nrow(filtered_upr_region()))
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_regional <- renderPlotly({
    upr_ggplotly(plotly_UPR_regional_object(), input$selected_region, row_click = TRUE)
  })
  
  ##### Plot downloader -------------------
  output$download_plotly_UPR_regional <- upr_png_download(
    plotly_UPR_regional_object,
    reactive(input$selected_region),
    expand_right = 0.2
  )
  
  # French version (for PNG download only)
  plotly_UPR_regional_object_fr <- reactive({
    req(nrow(filtered_upr_region()) > 0)
    filtered_upr_region() |>
      summarise_upr_themes() |>
      build_upr_themes_plot(total_n = nrow(filtered_upr_region()), lang = "fr")
  })
  output$download_plotly_UPR_regional_fr <- upr_png_download(
    plotly_UPR_regional_object_fr,
    reactive(input$selected_region),
    expand_right = 0.2,
    lang = "fr"
  )
  
  #### Cycles  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_regional_cycle_object <- reactive({
    req(nrow(filtered_upr_region()) > 0)
    filtered_upr_region() |>
      summarise_upr_themes(by_cycle = TRUE) |>
      build_upr_cycle_plot()
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_regional_cycle <- renderPlotly({
    upr_ggplotly(plotly_UPR_regional_cycle_object(), input$selected_region,
                 fix_strip_labels = TRUE, margins = list(l = 0, r = 10, b = 0, t = 30), row_click = TRUE)
  })
  
  #### Recommending States  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_regional_recommending_object <- reactive({
    req(nrow(filtered_upr_region()) > 0)
    build_upr_recommending_plot(filtered_upr_region())
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_regional_recommending <- renderPlotly({
    upr_ggplotly(plotly_UPR_regional_recommending_object(), input$selected_region,
                 margins = list(l = 0, r = 0, b = 0, t = 30))
  })
  
  # The currently selected bar (NULL = no selection, table shows everything)
  upr_click <- reactiveVal(NULL)
  
  # "plotly_click-click" is the input plotly creates for source = "click"
  observeEvent(input[["plotly_click-click"]], {
    ev <- suppressWarnings(event_data("plotly_click", source = "click"))
    req(!is.null(ev), "customdata" %in% names(ev), !is.na(ev$customdata[1]))
    upr_click(ev)
    nav_select("table_tabs_SUR", "health")
    nav_select("table_tabs_regional", "health")
  }, ignoreNULL = TRUE)
  
  # Either "clear" button: forget the selection
  observeEvent(input$clear_click_regional, upr_click(NULL))
  observeEvent(input$clear_click_SUR,      upr_click(NULL))
  
  # Changing the State or region also resets the selection
  observeEvent(list(input$selected_SUR, input$selected_region), upr_click(NULL),
               ignoreInit = TRUE)
  
  output$clear_click_regional_ui <- renderUI({
    req(upr_click())
    actionButton("clear_click_regional", "Clear selection", icon = icon("xmark"),
                 class = "btn-sm btn-outline-secondary")
  })
  output$clear_click_SUR_ui <- renderUI({
    req(upr_click())
    actionButton("clear_click_SUR", "Clear selection", icon = icon("xmark"),
                 class = "btn-sm btn-outline-secondary")
  })
  
  outputOptions(output, "clear_click_regional_ui", suspendWhenHidden = FALSE)
  outputOptions(output, "clear_click_SUR_ui",      suspendWhenHidden = FALSE)
  #### Table -------------------
  regional_label <- reactive({
    if (identical(input$selected_region, "Global")) "Global Region" else input$selected_region
  })
  
  # Health-related tab (reacts to clicks)
  table_regional_data <- reactive({
    upr_table_data(filtered_upr_region(), upr_click(), selection_label = regional_label())
  })
  output$plotly_table_regional <- DT::renderDT(upr_click_table(table_regional_data()))
  
  # All recommendations tab (ignores clicks)
  table_all_regional_data <- reactive({
    upr_table_data(filtered_upr_region(), NULL, selection_label = regional_label(),
                   include_all = TRUE)
  })
  output$table_all_regional <- DT::renderDT(upr_click_table(table_all_regional_data()))
  
  table_SUR_data <- reactive({
    upr_table_data(filtered_upr(), upr_click(), selection_label = input$selected_SUR)
  })
  output$plotly_table_SUR <- DT::renderDT(upr_click_table(table_SUR_data()))
  
  table_all_SUR_data <- reactive({
    upr_table_data(filtered_upr(), NULL, selection_label = input$selected_SUR,
                   include_all = TRUE)
  })
  output$table_all_SUR <- DT::renderDT(upr_click_table(table_all_SUR_data()))
  
  ## UPR: SUR Outputs --------------------------------------------------------
  
  ### Plotly ---------------------
  
  #### All  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_SUR_object <- reactive({
    req(nrow(filtered_upr()) > 0)
    filtered_upr() |>
      summarise_upr_themes() |>
      build_upr_themes_plot(total_n = nrow(filtered_upr()))
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_SUR <- renderPlotly({
    upr_ggplotly(plotly_UPR_SUR_object(), input$selected_SUR,  row_click = TRUE)
  })
  
  ##### Plot downloader -------------------
  output$download_plotly_UPR_SUR <- upr_png_download(
    plotly_UPR_SUR_object,
    reactive(input$selected_SUR),
    expand_right = 0.25
  )
  
  # French version (for PNG download only)
  plotly_UPR_SUR_object_fr <- reactive({
    req(nrow(filtered_upr()) > 0)
    filtered_upr() |>
      summarise_upr_themes() |>
      build_upr_themes_plot(total_n = nrow(filtered_upr()), lang = "fr")
  })
  output$download_plotly_UPR_SUR_fr <- upr_png_download(
    plotly_UPR_SUR_object_fr,
    reactive(input$selected_SUR),
    expand_right = 0.25,
    lang = "fr"
  )
  
  #### Cycles  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_SUR_cycle_object <- reactive({
    req(nrow(filtered_upr()) > 0)
    filtered_upr() |>
      summarise_upr_themes(by_cycle = TRUE) |>
      build_upr_cycle_plot()
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_SUR_cycle <- renderPlotly({
    upr_ggplotly(plotly_UPR_SUR_cycle_object(), input$selected_SUR,
                 fix_strip_labels = TRUE,margins = list(l = 0, r = 10, b = 0, t = 30),  row_click = TRUE)
  })
  
  #### Recommending States  ---------------
  
  ##### Plot object -------------------
  plotly_UPR_SUR_recommending_object <- reactive({
    req(nrow(filtered_upr()) > 0)
    build_upr_recommending_plot(filtered_upr(),
                                relabel_iran = TRUE, fixed_aspect = TRUE)
  })
  
  ##### Plot output --------------------
  output$plotly_UPR_SUR_recommending <- renderPlotly({
    upr_ggplotly(plotly_UPR_SUR_recommending_object(), input$selected_SUR,
                 margins = list(l = 0, r = 0, b = 0, t = 30))
  })
  
  ### General plot --------------------------
  #### Plot object ----------------------------
  rec_plot_object <- reactive({
    req(nrow(filtered_upr()) > 0)
    build_health_proportion_plot(filtered_upr(), by_state = TRUE, lang = "en") +
      theme(
        panel.grid = element_blank(),
        axis.text.x = element_text(size = 12),
        axis.text.y = element_text(size = 12),
        axis.title.x = element_blank(),
        axis.title.y = element_text(size = 14),
        strip.text = element_text(size = 18),
        legend.position = "bottom",
        # legend.position = c(0.01, 0.99),
        # legend.justification = c("left", "top"),
        legend.text = element_text(size = 18),
        legend.background = element_blank(),
        # plot.title = ggtext::element_textbox_simple(
        #   margin = margin(t = 5, b = 10, r=0, l=0, unit = "pt")
        # ),
        plot.title= element_blank()
      )
  })
  
  #### Output --------------------
  output$plot <- renderPlot({
    rec_plot_object()
  })
  
  #### Plot downloader -------------------
  output$download_rec_plot_object <- downloadHandler(
    filename = function() {
      # Create a dynamic filename
      paste0("health-recommendations-", input$selected_SUR, ".png")
    },
    content = function(file) {
      # Use ggsave to save the reactive plot object to the temp file
      ggsave(
        file,
        plot = rec_plot_object()+
          labs(y="Recommendations (N)")+
          # geom_text(aes(label = sprintf("%1.0f", n_tot), y = n_tot, vjust = -0.2), size = 5, fontface = "bold", color = "white") +
          scale_fill_manual(values = c("Health-related" = "#ec5557", "Other" = "grey80"))+
          theme(
            panel.grid = element_blank(),
            axis.text.x = element_text(size = 12, color = "#1c164d"),
            axis.text.y = element_text(size = 12, color = "#1c164d"),
            axis.title.x = element_blank(),
            axis.title.y = element_text(size = 14, color = "#1c164d"),
            # legend.position = "bottom",
            legend.position = c(0, 1),
            legend.justification = c("left", "top"), 
            legend.text = element_text(size = 11,colour = "#1c164d"),
            legend.key.size = unit(15,"pt"),
            # plot.background = element_blank(),
            plot.background = element_rect(color = "#1c164d", fill = NA),
            panel.border = element_rect(color = "#1c164d"),
            # panel.border = element_blank(),
            axis.ticks = element_line(color = "#1c164d"),
            panel.background = element_blank(),
            legend.background = element_blank(),
            strip.background = element_blank(),
            strip.text = element_blank(),
            plot.title = element_blank()
          )
        ,
        width = 5,
        height = 3.3,
        dpi = 300,
        # units = "in",
        bg="transparent"
      )
    }
  )
  
  # French version (for PNG download only)
  output$download_rec_plot_object_fr <- proportion_png_download(
    filtered_upr, reactive(input$selected_SUR), by_state = TRUE, lang = "fr",
    y_lab = "Recommandations (N)", keep_strip = FALSE
  )
  
  
  ### All cycles themes ----------------------------
  #### Plot object -------------------
  upr_themes_all_object <- reactive({
    req(nrow(filtered_upr()) > 0)
    a <- summarise_upr_themes(filtered_upr())
    
    p <- a |>
      ggplot(aes(x = perc, y = fct_rev(theme_label))) +
      geom_col(aes(fill = response_upr)) +
      labs(
        x = "Proportion of all recommendations (%)", y = NULL,
        fill = "State's response",
        title = paste("All health-related recommendations of the UPR\n", input$selected_SUR)
      ) +
      theme_classic() +
      scale_x_continuous(
        labels = function(x) paste0(x, "%"),
        # limits = c(0, max_a + 2),
        expand = expansion(mult = c(0, 0.15))
      ) +
      coord_cartesian(clip = "off")+
      theme(
        plot.margin = margin(l=2,t=2,b=2, r = 30, unit = "pt"),
        legend.position = c(0.99, 0.01),
        legend.justification = c("right", "bottom"),
        legend.frame = element_rect(color = "black"),
        legend.text = element_text(size = 9),
        legend.title = element_text(size = 11),
        legend.background = element_rect(fill = "transparent"),
        axis.text.y = element_text(size = 9),
        axis.text.x = element_text(size = 10),
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title.y = element_blank(),
        plot.title.position = "plot",
        panel.grid = element_blank()
      ) +
      geom_text(
        data = a |> filter(response_upr == "Supported"),
        aes(label = paste0(n_tot_theme, " ", n_sup), x = perc_theme),
        hjust = -0.15, size = 3, vjust = 0.25, color = "#1c164d"
      )
    p
  })
  
  ### Data table ---------------------------
  
  
  
  ##### Region downloads --------------------
  # Same columns and names as the State download, for any set of recommendations.
  # (Does not need a State to be selected, unlike DT_table_object().)
  format_upr_download <- function(d) {
    labels <- theme_labels |> filter(!variable %in% c("TB_malaria_NTD"))
    d |>
      select(
        text_2, cycle, response_upr, health_related,
        any_of(labels$variable),
        state_under_review, recommending_state_upr_comma,
        document_code, paragraph
      ) |>
      rename(
        `Health-related` = health_related,
        `Recommending State(s)` = recommending_state_upr_comma,
        `State under Review`    = state_under_review,
        Document                = document_code,
        Paragraph               = paragraph,
        Recommendation          = text_2,
        Cycle                   = cycle,
        `State's response`      = response_upr
      ) |>
      dplyr::rename(any_of(setNames(labels$variable, labels$theme_label)))
  }
  
  # File-name-safe version of the region name ("African Region (AFR)" -> "African-Region-AFR")
  region_file_label <- reactive({
    gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", input$selected_region))
  })
  
  output$download_region_csv <- downloadHandler(
    filename = function() paste0("UPR-recommendations-", region_file_label(), ".csv"),
    content  = function(file) write_csv(format_upr_download(filtered_upr_region()), file)
  )
  
  output$download_region_csv_all <- downloadHandler(
    filename = function() "UPR-recommendations-all.csv",
    content  = function(file) write_csv(format_upr_download(sdg_data_dashboard()), file)
  )
  
  output$download_region_xlsx <- downloadHandler(
    filename = function() paste0("UPR-recommendations-", region_file_label(), ".xlsx"),
    content  = function(file) {
      withProgress(message = "Generating xlsx file", value = 0, {
        wb <- createWorkbook()
        addWorksheet(wb, "recommendations")
        writeDataTable(wb, "recommendations",
                       format_upr_download(filtered_upr_region()),
                       tableStyle = "TableStyleMedium15")
        setColWidths(wb, sheet = "recommendations", cols = 1, widths = 70)
        saveWorkbook(wb, file, overwrite = TRUE)
      })
    }
  )
  
  ##### Download what is currently shown in the table --------------------
  shown_rowids <- function(td, rows_all) {
    if (is.null(rows_all)) td$table$rowid else td$table$rowid[rows_all]
  }
  
  ##### Download what is shown in the table (csv or xlsx) --------------------
  
  # The recommendations currently shown in a table, in the download format.
  # Takes into account the active tab, the clicked bar, the search box and the column filters.
  selection_SUR <- function() {
    on_all <- identical(input$table_tabs_SUR, "all")
    td   <- if (on_all) table_all_SUR_data() else table_SUR_data()
    rows <- if (on_all) input$table_all_SUR_rows_all else input$plotly_table_SUR_rows_all
    format_upr_download(filtered_upr() |> filter(rowid %in% shown_rowids(td, rows)))
  }
  selection_regional <- function() {
    on_all <- identical(input$table_tabs_regional, "all")
    td   <- if (on_all) table_all_regional_data() else table_regional_data()
    rows <- if (on_all) input$table_all_regional_rows_all else input$plotly_table_regional_rows_all
    format_upr_download(filtered_upr_region() |> filter(rowid %in% shown_rowids(td, rows)))
  }
  
  # File name: country or region, plus "-health" or "-all" depending on the tab
  selection_file <- function(name, tab, ext) {
    paste0("UPR-recommendations-",
           gsub("^-|-$", "", gsub("[^A-Za-z0-9]+", "-", name)),
           if (identical(tab, "all")) "-all" else "-health",
           ".", ext)
  }
  
  # Formatted Excel file (same look as the old State download)
  write_upr_xlsx <- function(d, file) {
    withProgress(message = "Generating xlsx file", value = 0.3, {
      wb <- createWorkbook()
      addWorksheet(wb, "recommendations")
      writeDataTable(wb, "recommendations", d, tableStyle = "TableStyleMedium15")
      setColWidths(wb, "recommendations", cols = seq_len(ncol(d)), widths = 14)
      setColWidths(wb, "recommendations", cols = 1, widths = 70)            # Recommendation
      wide <- which(names(d) %in% c("State under Review", "Recommending State(s)",
                                    "State's response", "Document"))
      if (length(wide)) setColWidths(wb, "recommendations", cols = wide, widths = 22)
      addStyle(wb, "recommendations", createStyle(wrapText = TRUE),
               rows = 1:(nrow(d) + 1), cols = seq_len(ncol(d)), gridExpand = TRUE)
      freezePane(wb, "recommendations", firstActiveRow = 2, firstActiveCol = 2)
      incProgress(0.5, detail = "Saving (this may take a moment)")
      saveWorkbook(wb, file, overwrite = TRUE)
    })
  }
  
  output$download_selection_SUR_csv <- downloadHandler(
    filename = function() selection_file(input$selected_SUR, input$table_tabs_SUR, "csv"),
    content  = function(file) write_csv(selection_SUR(), file)
  )
  output$download_selection_SUR_xlsx <- downloadHandler(
    filename = function() selection_file(input$selected_SUR, input$table_tabs_SUR, "xlsx"),
    content  = function(file) write_upr_xlsx(selection_SUR(), file)
  )
  output$download_selection_regional_csv <- downloadHandler(
    filename = function() selection_file(input$selected_region, input$table_tabs_regional, "csv"),
    content  = function(file) write_csv(selection_regional(), file)
  )
  output$download_selection_regional_xlsx <- downloadHandler(
    filename = function() selection_file(input$selected_region, input$table_tabs_regional, "xlsx"),
    content  = function(file) write_upr_xlsx(selection_regional(), file)
  )
  
  # Buttons: csv and xlsx everywhere, except no xlsx for Global (too large)
  output$SUR_downloads_ui <- renderUI({
    tagList(
      downloadButton("download_selection_SUR_csv",  "Download selection (csv)"),
      downloadButton("download_selection_SUR_xlsx", "Download selection (xlsx)")
    )
  })
  output$regional_downloads_ui <- renderUI({
    if (identical(input$selected_region, "Global")) {
      downloadButton("download_selection_regional_csv", "Download selection (csv)")
    } else {
      tagList(
        downloadButton("download_selection_regional_csv",  "Download selection (csv)"),
        downloadButton("download_selection_regional_xlsx", "Download selection (xlsx)")
      )
    }
  })
  ## UHC Outputs ----------------------------------------------------------
  ### UHC Index -------------------
  
  #### Map - interactive ---------------------
  output$UHC_map_interactive <- renderLeaflet({
    
    UHC_dat <- UHC_all |>
      filter(YEAR == 2023) |> 
      filter(SpatialDimType == "COUNTRY") |> 
      filter(IndicatorCode == "UHC_INDEX_REPORTED") |> 
      right_join(state_geo_reactive(), by = c("COUNTRY" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, 
                                      .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      UHC_dat$country,
      format(UHC_dat$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  UHC_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  ### RMNCH sub-index ---------------
  
  #### Map - interactive ---------------------
  output$UHC_RMNCH_map_interactive <- renderLeaflet({
    
    UHC_RMNCH_dat <- UHC_all |>
      filter(YEAR == 2023) |> 
      filter(SpatialDimType == "COUNTRY") |> 
      filter(IndicatorCode == "UHC_SCI_RMNCH") |> 
      right_join(state_geo_reactive(), by = c("COUNTRY" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, 
                                      .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      UHC_RMNCH_dat$country,
      format(UHC_RMNCH_dat$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  UHC_RMNCH_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  ### UHC trend ---------------
  
  output$UHC_trend <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), "Select a country to see trends compared with its nearest neighbors."))
    # Set a default number of columns
    num_cols <- 3
    # If the plot width is available and less than 600px (i.e., a phone screen),
    # switch to a single column.
    if (!is.null(plot_width_UHC_neighbors()) && plot_width_UHC_neighbors() < 300) {
      num_cols <- 2
    }
    start_year <- "2005"
    UHC_all |> 
      filter(IndicatorCode %in% c("UHC_SCI_RMNCH",
                                  "UHC_INDEX_REPORTED")) |> 
      mutate(selected_sur = factor(case_when(
        country_name == input$selected_SUR ~ input$selected_SUR,
        .default = "Other"
      ),
      levels = c(input$selected_SUR, "Other")
      )) |>
      filter(country_name %in% c(
        input$selected_SUR,
        nearest_neighbors_list[, input$selected_SUR][1:5]
      )) |>
      filter(year >= ymd(paste0(start_year, "-01-01"))) |>
      mutate(country_name = str_wrap(country_name, 19)) |> 
      mutate(country_name = fct_relevel(country_name, str_wrap(input$selected_SUR,19))) |>
      mutate(IndicatorName = str_wrap(IndicatorName,40))|> 
      ggplot(aes(x=YEAR, y = NumericValue, color = IndicatorName, shape = IndicatorName))+
      geom_point(size = 3)+
      geom_line(linewidth=1.5)+
      labs(y = "Index value",
           x = NULL,
           title = "UHC Service Coverage", color = NULL, shape = NULL)+
      # facet_wrap(.~country_name, ncol=num_cols)+
      ggh4x::facet_wrap2(~country_name, ncol = num_cols
                         ,strip = ggh4x::strip_themed(
                           text_x = list(element_text(color="white", face = "bold"),
                                         NULL, NULL, NULL, NULL, NULL),
                           background_x = list(element_rect(fill = "grey30"), 
                                               NULL, NULL, NULL, NULL, NULL)
                         )
      )+
      theme_bw()+
      scale_x_continuous(breaks = c(2005,2010, 2015, 2020))+
      scale_y_continuous(limits = c(0,100), expand = c(0,0))+
      theme(
        legend.text = element_text(size = 12),
        legend.title = element_text(size = 11),
        legend.background = element_rect(fill = "transparent"),
        legend.position = "bottom",
        strip.text = element_text(size = 12),
        axis.text = element_text(angle=30, size = 10, hjust=0.5),
        axis.title = element_text(size = 12),
        panel.grid.minor.y = element_blank()
      )+
      # scale_y_continuous(sec.axis = dup_axis(name = NULL))+
      guides(color=guide_legend(nrow=2,byrow=TRUE))
  })
  
  ## Cervical health outputs --------------------------------
  
  ### Cervical cancer mortality rate map -------
  
  output$ccmortality_map_interactive <- renderLeaflet({
    
    ccmr_data <- cervical_cancer_deaths |> 
      filter(year==2023) |> 
      right_join(state_geo_reactive(), by=join_by(location_name==country)) |> 
      mutate(selected_sur = case_when(location_name == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "YlOrRd"
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>Cervical cancer <br/> mortality rate in 2023: %s",
      ccmr_data$location_name,
      sprintf("%.2f", ccmr_data$val) 
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  ccmr_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "val")
    
  })
  
  ### Cervical cancer mortality trend (single country + global) -------
  
  ccmr_trend_object <- reactive({
    has_country <- isTruthy(input$selected_SUR)
    
    location_filter <- if (has_country) {
      c(input$selected_SUR, "Global")
    } else {
      "Global"
    }
    
    ccmr_hist_plot <- cervical_cancer_deaths |>
      filter(location_name %in% location_filter) |>
      mutate(series = factor(
        case_when(location_name == "Global" ~ "Global average",
                  .default = input$selected_SUR),
        levels = if (has_country) c(input$selected_SUR, "Global average") else "Global average"
      ))
    
    # Vaccine introduction year for the selected country, if known
    intro_year <- if (has_country) {
      iy <- HPV_national_alt |>
        filter(ISO_3_CODE == state_geo_reactive() |>
                 filter(country == input$selected_SUR) |> pull(iso3)) |>
        pull(year_intr)
      if (length(iy) == 0 || is.infinite(iy)) NA else iy
    } else {
      NA
    }
    
    title_txt <- if (has_country) {
      paste0("Trends in cervical cancer mortality — ", input$selected_SUR)
    } else {
      "Trends in cervical cancer mortality — Global"
    }
    
    p <- ccmr_hist_plot |>
      ggplot(aes(x = year, y = val, color = series, fill = series, group = series,
                 text = paste0(series, " - ", year, ": ", sprintf("%.2f", val)))) +
      geom_line(linewidth = 1.2) +
      scale_color_manual(values = if (has_country) c("tomato3", "grey40") else c("grey40")) +
      labs(
        x = NULL,
        y = "Cervical cancer mortality rate\n(age-standardized, per 100,000 women)",
        color = NULL, fill = NULL,
        title = title_txt
      ) +
      theme_bw() +
      theme(
        panel.grid.minor = element_blank(),
        legend.position = "bottom",
        plot.title = ggtext::element_textbox_simple(margin = margin(t = 5, b = 10, unit = "pt"))
      )
    
    if (has_country && !is.na(intro_year)) {
      p <- p +
        geom_vline(aes(xintercept = intro_year, linetype = "Vaccine introduced"),
                   color = "steelblue4", linewidth = 0.7) +
        scale_linetype_manual(name = NULL, values = c("Vaccine introduced" = "dashed"))
    }
    
    p
  })
  
  output$ccmr_trend <- renderPlotly({
    fig <- ggplotly(ccmr_trend_object(), tooltip = "text") |>
      plotly::layout(
        plot_bgcolor = 'rgba(0,0,0,0)',
        paper_bgcolor = 'rgba(0,0,0,0)',
        legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.25,
                      bgcolor = 'rgba(0,0,0,0)', bordercolor = 'rgba(0,0,0,0)'),
        margin = list(l = 0, r = 20, b = 40, t = 40)
      )
    
    fig$x$data <- lapply(fig$x$data, function(trace) {
      if (!is.null(trace$name)) {
        trace$name <- trace$name |>
          gsub("^\\(|\\)$", "", x = _) |>
          strsplit(",") |>
          sapply(`[`, 1) |>
          trimws()
      }
      trace
    })
    
    fig
  })
  
  ###  HPV Vaccination coverage Interactive Map -------------------
  output$hpv_coverage_map_interactive <- renderLeaflet({
    
    hpv_dat <- HPV_coverage_alt_wide |>
      group_by(iso3) |>
      slice_max(order_by = year, n = 1, with_ties = FALSE) |>
      ungroup() |>
      left_join(HPV_national_alt |> select(ISO_3_CODE, INTRO_text),
                by = c("iso3" = "ISO_3_CODE")) |>
      right_join(state_geo_reactive(), by = c("iso3" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |>
      st_as_sf() |>
      st_set_geometry("polygon")
    
    pal <- colorNumeric(palette = "RdYlBu", domain = NULL)
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>Fully vaccinated: %s<br/>At least 1 dose: %s<br/><span style='font-size:12px;color:#555;'>%s</span>",
      hpv_dat$country,
      ifelse(is.na(hpv_dat$`Full recommended schedule`), 
             "No data", 
             sprintf("%.0f%%", hpv_dat$`Full recommended schedule`)),
      ifelse(is.na(hpv_dat$`First dose`), 
             "No data", 
             sprintf("%.0f%%", hpv_dat$`First dose`)),
      ifelse(!is.na(hpv_dat$INTRO_text),
             paste0("Vaccine introduced: ", hpv_dat$INTRO_text),
             "Introduction status unknown")
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data = hpv_dat, pal_object = pal, hover_labels = hover_labels,
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome = "Full recommended schedule")
  })
  
  
  
  
  ### HPV Screening coverage Interactive Map -------------------
  output$screening_coverage_map_interactive <- renderLeaflet({
    
    screening_dat <- HPV_screening |>
      filter(Dim3 == input$screening_period) |>
      right_join(state_geo_reactive(), by = c("COUNTRY" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |>
      st_as_sf() |>
      st_set_geometry("polygon")
    
    pal <- colorNumeric(palette = "RdYlBu", domain = NULL)
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>Screening coverage (2019): %s%%",
      screening_dat$country,
      format(screening_dat$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data = screening_dat, pal_object = pal, hover_labels = hover_labels,
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome = "NumericValue")
  })
  ## Maternal health outputs --------------------------------
  
  ### MMR Outputs -------------------------------------------------------------
  #### Map - interactive ---------------------
  output$mmr_map_interactive <- renderLeaflet({
    
    mmr_data <- MMR |> 
      filter(YEAR==2023) |> 
      right_join(state_geo_reactive(), by=join_by(COUNTRY==iso3)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorFactor(
      palette = "YlOrRd"
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>MMR in 2023: %s",
      mmr_data$country,
      format(mmr_data$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  mmr_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "MMR",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "mmr_cat")
    
  })
  
  #### Neighbors comparison over time -------------------------
  output$mmr_time_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), "Select a country to see trends compared with its nearest neighbors."))
    # Set a default number of columns
    num_cols <- 3
    # If the plot width is available and less than 600px (i.e., a phone screen),
    # switch to a single column.
    if (!is.null(plot_width_mmr_neighbors()) && plot_width_mmr_neighbors() < 300) {
      num_cols <- 2
    }
    start_year <- "2005"
    dat_plot <- MMR |>
      mutate(selected_sur = factor(case_when(
        country_name == input$selected_SUR ~ input$selected_SUR,
        .default = "Other"
      ),
      levels = c(input$selected_SUR, "Other")
      )) |>
      filter(country_name %in% c(
        input$selected_SUR,
        nearest_neighbors_list[, input$selected_SUR][1:5]
      )) |>
      filter(year >= ymd(paste0(start_year, "-01-01"))) |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR)) |>
      group_by(country_name) |>
      mutate(
        num_stand = NumericValue - NumericValue[YEAR == start_year],
        num_low = Low - NumericValue[YEAR == start_year],
        num_high = High - NumericValue[YEAR == start_year]
      ) |>
      ungroup()
    
    hline_data <- dat_plot |>
      filter(YEAR == as.numeric(start_year))
    
    dat_plot |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR)) |>
      ggplot(aes(x = YEAR, y = NumericValue)) +
      labs(
        title = paste0("Trends in Maternal Mortality Ratio (MMR)"),
        x = NULL, y = "MMR estimate (per 100,000 live births)",
        color = NULL,
        fill = NULL
      ) +
      scale_x_continuous(breaks = c(2005, 2020))+
      geom_line(lwd = 1, aes(color = selected_sur)) +
      geom_ribbon(aes(ymin = Low, ymax = High, fill = selected_sur), color = NA, alpha = 0.4) +
      scale_color_manual(values = c("tomato3", "grey30")) +
      scale_fill_manual(values = c("tomato3", "grey30")) +
      guides(color = "none", lwd = "none", fill = "none") +
      facet_wrap(. ~ country_name, ncol=num_cols) +
      geom_hline(data = hline_data, aes(yintercept = NumericValue), lty = 2) +
      theme_bw()
  })
  
  #### Causes --------------------------------
  ##### 2023 -------------------------
  output$mmr_causes <- renderPlot({
    maternal_disorders_deaths |>
      filter(country %in% c("Global", input$selected_SUR)) |>
      filter(!cause_name %in% c("Maternal disorders")) |>
      filter(age_name %in% c("Age-standardized")) |>
      mutate(country = fct_relevel(country, "Global")) |>
      arrange(country, val) |>
      mutate(cause_name = fct_inorder(str_wrap(cause_name,30))) |>
      droplevels() |>
      ggplot(aes(y = cause_name, x = val, fill = country)) +
      scale_fill_manual(values = c("grey40", "tomato3")) +
      geom_col(position = position_dodge()) +
      geom_errorbar(aes(xmin = lower, xmax = upper), width = 0.5, position = position_dodge(width = 0.9)) +
      labs(
        y = "Maternal cause of death", x = "Age-standardized rate, 2023\n(per 100,000)", fill = NULL
        # , title = "Distribution of causes of maternal deaths (2021)"
      ) +
      scale_x_continuous(
        expand = expansion(mult = c(0, 0.05))
      ) +
      theme_classic() +
      theme(
        panel.grid.major.y = element_line(color = "grey"),
        axis.text = element_text(size = 14),
        axis.title = element_text(size = 16),
        legend.position = c(0.99, 0.01),
        legend.justification = c("right", "bottom"),
        legend.key.size = unit(0.6, "cm"),
        legend.text = element_text(size = 16)
      )
  })
  
  ##### Over time --------------------------
  output$mmr_causes_longitudinal <- renderPlot({
    maternal_disorders_deaths_longitudinal |>
      filter(country %in% c("Global", input$selected_SUR)) |>
      mutate(country = fct_relevel(country, "Global")) |>
      filter(cause_name != "Maternal disorders") |>
      arrange(country, -year, -val) |>
      mutate(cause_name = fct_inorder(cause_name)) |>
      droplevels() |>
      ggplot(aes(x = year, y = val, color = country)) +
      scale_linewidth_binned(n.breaks = 8) +
      scale_color_manual(values = c("grey40", "tomato3")) +
      geom_line(
        aes(lwd = val)
      ) +
      facet_grid(
        rows = vars(cause_name),
        switch = "y", scales = "free",
        labeller = labeller(cause_name = label_wrap_gen(30))
      ) +
      labs(
        x = NULL, y = NULL,
        lwd = "Rate\n(per 100,000)", color = NULL,
        title = "Longitudinal trends in the causes of maternal deaths\n(Caution: y-axes are variable)"
      ) +
      theme_bw() +
      scale_x_continuous(breaks = c(2005, 2020))+
      theme(
        strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, vjust = 1, size = 11),
        strip.background = element_rect(fill = NA, linewidth = 1, color = "black", linetype = 1),
        panel.grid = element_blank(),
        plot.title.position = "plot",
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank()
      )
  })
  
  ### Skilled birth outputs --------------------------------------------
  
  #### Skilled birth attendance ----------------
  ##### Map - interactive ---------------------
  output$skilled_birth_map_interactive <- renderLeaflet({
    
    skilled_birth_dat <- skilled_birth |>
      filter(!is.na(COUNTRY)) |>
      group_by(COUNTRY) |>
      slice_max(order_by = year, n = 1) |>
      ungroup() |>
      right_join(state_geo_reactive(), by=join_by(COUNTRY==iso3)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      # , reverse = TRUE
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s&#37; in %s",
      skilled_birth_dat$country,
      format(skilled_birth_dat$Value, big.mark = ",", scientific = FALSE),
      skilled_birth_dat$YEAR
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  skilled_birth_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  
  
  ##### Neighbors --------------
  output$skilled_birth_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), "Select a country to see trends compared with its nearest neighbors."))
    # Set a default number of columns
    num_cols <- 3
    # If the plot width is available and less than 600px (i.e., a phone screen),
    # switch to a single column.
    if (!is.null(plot_width_skilled_birth_neighbors()) && plot_width_skilled_birth_neighbors() < 300) {
      num_cols <- 2
    }
    start_year <- "2005"
    dat_plot <- skilled_birth |>
      mutate(selected_sur = factor(case_when(
        country_name == input$selected_SUR ~ input$selected_SUR,
        .default = "Other"
      ),
      levels = c(input$selected_SUR, "Other")
      )) |>
      filter(country_name %in% c(
        input$selected_SUR,
        nearest_neighbors_list[, input$selected_SUR][1:5]
      )) |>
      # filter(year >= ymd(paste0(start_year, "-01-01"))) |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR))
    
    hline_data <- dat_plot |>
      group_by(country_name) |> 
      filter(YEAR == min(YEAR)) |> ungroup()
    
    dat_plot |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR)) |>
      ggplot(aes(x = YEAR, y = NumericValue)) +
      labs(
        title = paste0("Trends in births attended by skilled health personnel"),
        x = NULL, y = "Births attended by skilled health personnel (%)",
        color = NULL,
        fill = NULL
      ) +
      geom_line(lwd = 1.5, aes(color = selected_sur)) +
      geom_point(aes(color=selected_sur), size=2.5)+
      scale_color_manual(values = c("tomato3", "grey30")) +
      scale_fill_manual(values = c("tomato3", "grey30")) +
      scale_x_continuous(breaks = c(2005, 2020))+
      guides(color = "none", lwd = "none", fill = "none") +
      facet_wrap(. ~ country_name, ncol=num_cols) +
      geom_hline(data = hline_data, aes(yintercept = NumericValue), lty = 2) +
      theme_bw()+
      theme(
        panel.grid.minor.y = element_blank(),
        plot.title = ggtext::element_textbox_simple(
          margin = margin(t = 5, b = 10, unit = "pt")
        )
      )
  })
  
  #### Proportion of births delivered in a health facility ----------------
  ##### Map - interactive ---------------------
  output$institutional_birth_map_interactive <- renderLeaflet({
    
    institutional_birth_dat <- institutional_birth |>
      filter(!is.na(COUNTRY)) |>
      group_by(COUNTRY) |>
      slice_max(order_by = year, n = 1) |>
      ungroup() |>
      right_join(state_geo_reactive(), by=join_by(COUNTRY==iso3)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      # , reverse = TRUE
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s&#37; in %s",
      institutional_birth_dat$country,
      format(institutional_birth_dat$Value, big.mark = ",", scientific = FALSE),
      institutional_birth_dat$YEAR
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  institutional_birth_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  ##### Neighbors --------------
  output$births_facility_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), "Select a country to see trends compared with its nearest neighbors."))
    # Set a default number of columns
    num_cols <- 3
    # If the plot width is available and less than 600px (i.e., a phone screen),
    # switch to a single column.
    if (!is.null(plot_width_births_facility_neighbors()) && plot_width_births_facility_neighbors() < 300) {
      num_cols <- 2
    }
    start_year <- "2005"
    dat_plot <- institutional_birth |>
      mutate(selected_sur = factor(case_when(
        country_name == input$selected_SUR ~ input$selected_SUR,
        .default = "Other"
      ),
      levels = c(input$selected_SUR, "Other")
      )) |>
      filter(country_name %in% c(
        input$selected_SUR,
        nearest_neighbors_list[, input$selected_SUR][1:5]
      )) |>
      # filter(year >= ymd(paste0(start_year, "-01-01"))) |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR))
    
    hline_data <- dat_plot |>
      group_by(country_name) |> 
      filter(YEAR == min(YEAR)) |> ungroup()
    
    dat_plot |>
      mutate(country_name = fct_relevel(country_name, input$selected_SUR)) |>
      ggplot(aes(x = YEAR, y = NumericValue)) +
      labs(
        title = paste0("Trends in births delivered in a health facility"),
        x = NULL, y = "Births delivered in a health facility (%)",
        color = NULL,
        fill = NULL
      ) +
      geom_line(lwd = 1.5, aes(color = selected_sur)) +
      geom_point(aes(color=selected_sur), size=2.5)+
      scale_color_manual(values = c("tomato3", "grey30")) +
      scale_fill_manual(values = c("tomato3", "grey30")) +
      scale_x_continuous(breaks = c(2005, 2020))+
      guides(color = "none", lwd = "none", fill = "none") +
      facet_wrap(. ~ country_name, ncol=num_cols) +
      geom_hline(data = hline_data, aes(yintercept = NumericValue), lty = 2) +
      theme_bw()+
      theme(
        panel.grid.minor.y = element_blank(),
        plot.title = ggtext::element_textbox_simple(
          margin = margin(t = 5, b = 10, unit = "pt")
        )
      )
  })
  
  ### Abortion Outputs -------------------------------------------------
  #### Laws ----
  ##### Map - interactive ---------------------
  output$abortion_laws_map_interactive <- renderLeaflet({
    
    world_abortion_laws_data <- world_abortion_laws |>
      right_join(state_geo_reactive()) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorFactor(
      # palette = "YlOrRd"
      palette = c("chartreuse4", "cyan3", "gold", "chocolate1", "red3", "purple")
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      world_abortion_laws_data$country,
      world_abortion_laws_data$category
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  world_abortion_laws_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "category")
    
  })
  
  #### Rate ----
  ##### Map - interactive ---------------------
  output$abortion_rate_map_interactive <- renderLeaflet({
    
    abortion_rate_data <- abortion_rate |>
      filter(!is.na(COUNTRY)) |>
      filter(Dim1 == "UNCERTAINTY_INTERVAL_UI95") |>
      right_join(state_geo_reactive(), by=join_by(COUNTRY==iso3)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , reverse = TRUE
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      abortion_rate_data$country,
      format(abortion_rate_data$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  abortion_rate_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  #### Unintended pregnancy ----
  ##### Map - interactive ---------------------
  output$unintended_pregnancy_map_interactive <- renderLeaflet({
    
    unintended_pregnancy_data <- unintended_pregnancy |>
      filter(!is.na(COUNTRY)) |>
      filter(Dim1 == "UNCERTAINTY_INTERVAL_UI95") |>
      right_join(state_geo_reactive(), by=join_by(COUNTRY==iso3)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , reverse = TRUE
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      unintended_pregnancy_data$country,
      format(unintended_pregnancy_data$Value, big.mark = ",", scientific = FALSE)
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  unintended_pregnancy_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  #### Abortion deaths ----
  ##### Map - interactive ---------------------
  output$abortion_deaths_map_interactive <- renderLeaflet({
    
    abortion_deaths_data <- maternal_disorders_deaths_longitudinal |> 
      filter(cause_name == "Maternal abortion and miscarriage") |> 
      rename(abortion_deaths = val) |> 
      group_by(country) |> slice_max(year) |> ungroup() |> 
      select(abortion_deaths, lower, upper, country) |> 
      mutate(country = case_match(
        country,
        "Turkey" ~ "T\u00fcrkiye",
        "United Kingdom" ~ "United Kingdom of Great Britain and Northern Ireland",
        .default = country
      )) |> 
      right_join(state_geo_reactive(), by=join_by(country==country)) |> 
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      mutate(
        abortion_lab = case_when(
          abortion_deaths < 0.001 ~ sprintf("%1.4f", abortion_deaths),
          abortion_deaths < 0.01 ~ sprintf("%1.3f", abortion_deaths),
          .default = sprintf("%1.2f", abortion_deaths)
        ),
        lower = case_when(
          lower < 0.001 ~ sprintf("%1.4f", lower),
          lower < 0.01 ~ sprintf("%1.3f", lower),
          .default = sprintf("%1.2f", lower)
        ),
        upper = case_when(
          upper < 0.001 ~ sprintf("%1.4f", upper),
          upper < 0.01 ~ sprintf("%1.3f", upper),
          .default = sprintf("%1.2f", upper)
        ),
        full_estimate = paste0(abortion_lab, " [", lower, "-",upper,"]"),
        abortion_deaths_cat = case_when(
          abortion_deaths < 0.01 ~ "<0.01",
          abortion_deaths < 0.1 ~ "0.01 - 0.09",
          abortion_deaths < 0.5 ~ "0.1 - 0.49",
          abortion_deaths < 1 ~ "0.5 - 0.99",
          abortion_deaths < 2 ~ "1 - 1.99",
          abortion_deaths >= 2 ~ "2+"
        )
      ) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    # pal <- colorNumeric(
    #   palette = "RdYlBu"
    #   , reverse = TRUE
    #   , domain = NULL
    # )
    
    pal <- colorFactor(
      palette = "RdYlBu"
      , reverse = TRUE
      # palette = c("chartreuse4", "cyan3", "gold", "chocolate1", "red3", "purple")
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      abortion_deaths_data$country,
      abortion_deaths_data$full_estimate
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  abortion_deaths_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "abortion_deaths_cat")
    
  })
  
  ## Family planning outputs -------------------------------------
  
  #### Map - interactive ---------------------
  output$family_planning_map_interactive <- renderLeaflet({
    
    family_planning_dat <- family_planning |>
      filter(!is.na(COUNTRY)) |>
      group_by(COUNTRY) |>
      slice_max(order_by = year, n = 1) |>
      ungroup() |>
      right_join(state_geo_reactive(), by = c("COUNTRY" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, 
                                      .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s&#37; in %s",
      family_planning_dat$country,
      format(family_planning_dat$Value, big.mark = ",", scientific = FALSE),
      family_planning_dat$YEAR
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  family_planning_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  ## Adolescent birth rate outputs -------------------------------------
  
  #### Map - interactive ---------------------
  output$adolescent_birth_map_interactive <- renderLeaflet({
    
    adolescent_birth_rate_dat <- adolescent_birth_rate |>
      filter(!is.na(COUNTRY)) |>
      filter(Dim2 == "AGEGROUP_YEARS15-19") |> 
      group_by(COUNTRY) |>
      slice_max(order_by = year, n = 1) |>
      ungroup() |>
      right_join(state_geo_reactive(), by = c("COUNTRY" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, 
                                      .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorNumeric(
      palette = "RdYlBu"
      , reverse = TRUE
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s in %s",
      adolescent_birth_rate_dat$country,
      format(adolescent_birth_rate_dat$Value, big.mark = ",", scientific = FALSE),
      adolescent_birth_rate_dat$YEAR
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  adolescent_birth_rate_dat, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "NumericValue")
    
  })
  
  ### child mortality, immunization ---------
  
  # Friendly message instead of an error if the data refresh has not been run yet
  need_object <- function(obj) {
    validate(need(exists(obj), paste0("Data not available yet (", obj,
                                      "): run code/external_data_OData.R and restart the app.")))
  }
  neighbors_msg <- "Select a country to see trends compared with its nearest neighbors."
  trend_cols <- function(id) {
    w <- session$clientData[[paste0("output_", id, "_width")]]
    if (!is.null(w) && w < 300) 2 else 3
  }
  
  
  # Under-5 / neonatal mortality: both sexes
  both_sexes <- function(d) {
    d <- ungroup(d)
    if ("Dim1" %in% names(d) && any(d$Dim1 %in% "SEX_BTSX")) d <- filter(d, Dim1 == "SEX_BTSX")
    d
  }
  
  
  ### Under-five mortality ------------
  output$u5mr_map_interactive <- renderLeaflet({
    need_object("under5_mortality")
    u5_dat <- latest_by_country_sf(both_sexes(under5_mortality), state_geo_reactive(), input$selected_SUR)
    pal <- colorNumeric(palette = "RdYlBu", reverse = TRUE, domain = NULL)
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s in %s",
      u5_dat$country,
      ifelse(is.na(u5_dat$NumericValue), "No data", format(round(u5_dat$NumericValue, 1), nsmall = 1)),
      u5_dat$YEAR
    ) |> lapply(htmltools::HTML)
    leaflet_function(data = u5_dat, pal_object = pal, hover_labels = hover_labels,
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(), lock_center = isTruthy(input$selected_SUR),
                     fill_outcome = "NumericValue")
  })
  
  output$u5mr_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), neighbors_msg))
    need_object("under5_mortality")
    neighbors_trend_data(both_sexes(under5_mortality) |> filter(YEAR >= 2000, Dim3=="WEALTHQUINTILE_TOTL"), input$selected_SUR) |>
      build_neighbors_trend_plot(title = "Trends in under-five mortality, 2000 onwards",
                                 y_lab = "Deaths per 1,000 live births",
                                 num_cols = trend_cols("u5mr_plot_neighbors"))
  })
  
  ### Neonatal mortality ------------
  output$nmr_map_interactive <- renderLeaflet({
    need_object("neonatal_mortality")
    nmr_dat <- latest_by_country_sf(both_sexes(neonatal_mortality), state_geo_reactive(), input$selected_SUR)
    pal <- colorNumeric(palette = "RdYlBu", reverse = TRUE, domain = NULL)
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s in %s",
      nmr_dat$country,
      ifelse(is.na(nmr_dat$NumericValue), "No data", format(round(nmr_dat$NumericValue, 1), nsmall = 1)),
      nmr_dat$YEAR
    ) |> lapply(htmltools::HTML)
    leaflet_function(data = nmr_dat, pal_object = pal, hover_labels = hover_labels,
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(), lock_center = isTruthy(input$selected_SUR),
                     fill_outcome = "NumericValue")
  })
  
  output$nmr_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), neighbors_msg))
    need_object("neonatal_mortality")
    neighbors_trend_data(both_sexes(neonatal_mortality) |> filter(YEAR >= 2000), input$selected_SUR) |>
      build_neighbors_trend_plot(title = "Trends in neonatal mortality, 2000 onwards",
                                 y_lab = "Deaths per 1,000 live births",
                                 num_cols = trend_cols("nmr_plot_neighbors"))
  })
  
  ### DTP3 immunization ------------
  output$dtp3_map_interactive <- renderLeaflet({
    need_object("DTP3_official")
    dtp_dat <- latest_by_country_sf(DTP3_official, state_geo_reactive(), input$selected_SUR)
    pal <- colorBin(palette = "RdYlBu", domain = NULL,
                    bins = c(0, 50, 60, 70, 80, 90, 95, 100, Inf), na.color = "grey")
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s in %s (official national estimate)",
      dtp_dat$country,
      ifelse(is.na(dtp_dat$NumericValue), "No data", paste0(round(dtp_dat$NumericValue), "&#37;")),
      dtp_dat$YEAR
    ) |> lapply(htmltools::HTML)
    leaflet_function(data = dtp_dat, pal_object = pal, hover_labels = hover_labels,
                     legend_title = "%",
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(), lock_center = isTruthy(input$selected_SUR),
                     fill_outcome = "NumericValue")
  })
  
  output$dtp3_plot_neighbors <- renderPlot({
    validate(need(isTruthy(input$selected_SUR), neighbors_msg))
    need_object("DTP3_official")
    dtp_both <- bind_rows(
      DTP3_official |> ungroup() |> transmute(COUNTRY, YEAR, NumericValue,
                                              source = "Official national estimate"),
      DTP3_coverage |> ungroup() |> transmute(COUNTRY, YEAR, NumericValue,
                                              source = "WHO/UNICEF estimate (WUENIC)")
    ) |> filter(YEAR >= 2000)
    neighbors_trend_data(dtp_both, input$selected_SUR) |>
      build_neighbors_trend_plot(title = "DTP3 coverage, 2000 onwards",
                                 y_lab = "Coverage (%)",
                                 num_cols = trend_cols("dtp3_plot_neighbors"),
                                 series = "source",
                                 series_colours = c("Official national estimate" = "tomato3",
                                                    "WHO/UNICEF estimate (WUENIC)" = "grey30"))
  })
  
  ## Constitutions ---------
  ### Right to health ----------
  
  #### Map - interactive ---------------------
  output$const_anyhealth_map_interactive <- renderLeaflet({
    
    constitution_data <- constitutions |> 
      select(-country) |> 
      right_join(state_geo_reactive(), by = c("iso3" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorFactor(
      # palette = "YlOrRd"
      palette = c("#de5e33", "#de9133", "#e3d191", "#548555")
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      constitution_data$country,
      constitution_data$const_anyhealth
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  constitution_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "const_anyhealth")
    
  })
  
  
  ### ICESCR - Status ------
  
  #### Map - interactive -------
  
  output$ICESCR_status_map_interactive <- renderLeaflet({
    
    ICESCR_data <- ICESCR |> 
      rename(convent_status = status) |> # avoid confusion with "status" column from state_geo_reactive()
      select(-country) |> 
      right_join(state_geo_reactive(), by = c("iso3" = "iso3")) |>
      mutate(selected_sur = case_when(country == input$selected_SUR ~ TRUE, .default = FALSE)) |> 
      st_as_sf() |> 
      st_set_geometry("polygon")
    
    pal <- colorFactor(
      palette = c("#548555", "#e3d191", "#de5e33")
      , domain = NULL
    )
    
    hover_labels <- sprintf(
      "<strong>%s</strong><br/>%s",
      ICESCR_data$country,
      ICESCR_data$label_text
    ) %>% lapply(htmltools::HTML)
    
    leaflet_function(data =  ICESCR_data, pal_object = pal, hover_labels = hover_labels, 
                     legend_title = NULL,
                     coord_selected_SUR = coord_selected_SUR(),
                     zoom_level = m_zoom(),lock_center = isTruthy(input$selected_SUR),
                     fill_outcome =  "convent_status")
    
  })
  
}

# 4. RUN APP ==================================================================
shinyApp(ui, server)