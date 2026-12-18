# Downstream Effects of Redlining
# Interactive Shiny application

# 1. Packages

library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(scales)
library(spdep)
library(leaflet)
library(htmltools)
library(ggplot2)

# Disable spherical geometry for spatial weights calculations
sf_use_s2(FALSE)


# 2. Visual settings

HRI_MIN <- 1
HRI_MAX <- 4
N_PERMUTATIONS <- 499
GLOBAL_RANDOM_SEED <- 123
LOCAL_RANDOM_SEED <- 1L
MIN_TRACTS <- 6
DEFAULT_SIGNIFICANCE_THRESHOLD <- 0.05

# Basemap
basemap_provider <- "Esri.WorldGrayCanvas"

# Sequential palettes for continuous data
income_palette <- colorRampPalette(
  c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
)(100)

hri_palette <- colorRampPalette(
  c("#fff5eb", "#fee6ce", "#fdd0a2", "#fdae6b", "#fd8d3c", "#d94801", "#8c2d04")
)(100)

# Categorical colors from the Okabe-Ito palette
col_blue <- "#0072B2"
col_vermilion <- "#D55E00"
col_green <- "#009E73"
col_purple <- "#CC79A7"
col_neutral <- "#BDBDBD"
col_missing <- "#777777"
col_locator <- "#6c757d"

# Historical HOLC grade colors
holc_colors <- c(
  "A - Best" = col_blue,
  "B - Still Desirable" = "#56B4E9",
  "C - Definitely Declining" = "#F0E442",
  "D - Hazardous" = col_vermilion,
  "Other / ungraded" = col_missing
)


# 3. Data and preparation

# Load pre-processed shapefile, combine Minneapolis & St. Paul into "Twin Cities",
# and transform to WGS84 (EPSG:4326) for Leaflet
tracts_sf <- read_sf("data/tract_HRI_cities_sf.shp") %>%
  mutate(
    city = case_when(
      city %in% c("Minneapolis", "St. Paul", "Saint Paul", "St Paul") ~ "Twin Cities",
      substr(GEOID, 1, 5) %in% c("27053", "27123") ~ "Twin Cities",
      TRUE ~ city
    )
  ) %>%
  st_transform(4326)

# Load original HOLC boundaries and match historical cities to the app
holc_sf <- read_sf("data/holc_zones.geojson") %>%
  mutate(
    urban_area = case_when(
      city %in% c("Minneapolis", "St. Paul") & state == "MN" ~ "Twin Cities",
      city %in% c("Bronx", "Brooklyn", "Manhattan", "Queens", "Staten Island") & state == "NY" ~ "New York",
      city == "Milwaukee Co." & state == "WI" ~ "Milwaukee",
      city == "Atlanta" & state == "GA" ~ "Atlanta",
      city == "Baltimore" & state == "MD" ~ "Baltimore",
      city == "Boston" & state == "MA" ~ "Boston",
      city == "Chicago" & state == "IL" ~ "Chicago",
      city == "Detroit" & state == "MI" ~ "Detroit",
      city == "Los Angeles" & state == "CA" ~ "Los Angeles",
      city == "New Orleans" & state == "LA" ~ "New Orleans",
      city == "Philadelphia" & state == "PA" ~ "Philadelphia",
      city == "Pittsburgh" & state == "PA" ~ "Pittsburgh",
      city == "San Diego" & state == "CA" ~ "San Diego",
      city == "San Francisco" & state == "CA" ~ "San Francisco",
      city == "St. Louis" & state == "MO" ~ "St. Louis"
    ),
    grade = trimws(grade),
    holc_grade = case_when(
      grade == "A" ~ "A - Best",
      grade == "B" ~ "B - Still Desirable",
      grade == "C" ~ "C - Definitely Declining",
      grade == "D" ~ "D - Hazardous",
      TRUE ~ "Other / ungraded"
    ),
    holc_grade = factor(holc_grade, levels = names(holc_colors))
  ) %>%
  filter(!is.na(urban_area), !st_is_empty(geometry)) %>%
  st_transform(4326)

# Prepare one locator point for each urban area
locator_sf <- tracts_sf %>%
  distinct(GEOID, .keep_all = TRUE) %>%
  filter(!is.na(city), !st_is_empty(geometry)) %>%
  st_transform(5070) %>%
  group_by(city) %>%
  summarise(do_union = FALSE, .groups = "drop")

st_geometry(locator_sf) <- st_centroid(st_geometry(locator_sf))
locator_sf <- st_transform(locator_sf, 4326)

# Demographic choices matching ACS race codes
race_choices <- c(
  "Household-Weighted Average (Groups A-G)" = "ALL",
  "White Alone (A)" = "A",
  "Black or African American Alone (B)" = "B",
  "American Indian & Alaska Native Alone (C)" = "C",
  "Asian Alone (D)" = "D",
  "Native Hawaiian & Pacific Islander Alone (E)" = "E",
  "Some Other Race Alone (F)" = "F",
  "Two or More Races (G)" = "G",
  "White Alone, Not Hispanic or Latino (H)" = "H",
  "Hispanic or Latino (I)" = "I"
)


# 4. Visualization functions

# Create consistent hover labels for maps
make_hover_labels <- function(df, cluster_col = NULL, cluster_label = "LISA Cluster", show_income = TRUE) {
  hri_str <- ifelse(is.na(df$HRI2020), "N/A (No HRI score)", sprintf("%.2f", df$HRI2020))
  income_line <- if (show_income) {
    inc_str <- ifelse(is.na(df$mean_inc), "N/A", dollar(round(df$mean_inc, 0)))
    hh_str <- ifelse(is.na(df$total_hh), "N/A", comma(df$total_hh))
    sprintf("<br/><b>Mean Income:</b> %s<br/><b>Total estimated households:</b> %s", inc_str, hh_str)
  } else {
    ""
  }

  cluster_line <- if (!is.null(cluster_col)) {
    sprintf("<br/><b>%s:</b> %s", cluster_label, as.character(df[[cluster_col]]))
  } else {
    ""
  }

  sprintf(
    "<div style='font-size: 12px; line-height: 1.4;'>
       <b style='font-size: 13px;'>%s</b><br/>
       <b>HRI 2020 Score:</b> %s%s%s
     </div>",
    htmlEscape(df$trct_nm), hri_str, income_line, cluster_line
  ) %>%
    lapply(HTML)
}

# Shorten legend labels without changing the cluster classifications
cluster_labels <- function(values) {
  labels <- sub(" \\(.*\\)$", "", values)
  labels
}

# Keep missing values separate from the continuous color scale
add_numeric_legend <- function(
    map, pal, values, title, missing_label,
    prefix = "", legend_values = values, bins = 4
) {
  valid_values <- legend_values[!is.na(legend_values)]

  if (length(unique(valid_values)) > 1) {
    map <- map %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = valid_values,
        title = title,
        bins = bins,
        labFormat = labelFormat(prefix = prefix),
        opacity = 0.88
      )
  } else if (length(valid_values) > 0) {
    map <- map %>%
      addLegend(
        position = "bottomright",
        colors = pal(valid_values[1]),
        labels = paste0(prefix, comma(valid_values[1])),
        title = title,
        opacity = 0.88
      )
  }

  if (anyNA(values)) {
    map <- map %>%
      addLegend(
        position = "bottomright",
        colors = col_missing,
        labels = missing_label,
        opacity = 0.88
      )
  }

  map
}

# Build a Leaflet choropleth
build_choropleth_leaflet <- function(df, pal, values, legend_title, labels) {
  keep <- !st_is_empty(df$geometry)
  df <- df[keep, ] %>% st_cast("MULTIPOLYGON", warn = FALSE)
  vals_chr <- as.character(values[keep])
  df$fill_hex <- as.character(pal(vals_chr))
  labels <- labels[keep]

  leaflet(
    df,
    options = leafletOptions(scrollWheelZoom = FALSE)
  ) %>%
    addProviderTiles(basemap_provider) %>%
    addPolygons(
      fillColor = ~fill_hex,
      fillOpacity = 0.82,
      color = "#ffffff",
      weight = 0.8,
      opacity = 1,
      highlightOptions = highlightOptions(
        weight = 2.5,
        color = "#222222",
        fillOpacity = 0.94,
        bringToFront = TRUE
      ),
      label = labels,
      labelOptions = labelOptions(
        style = list("padding" = "6px 10px", "border-radius" = "4px"),
        direction = "auto"
      )
    ) %>%
    addLegend(
      position = "bottomright",
      colors = pal(levels(values)),
      labels = cluster_labels(levels(values)),
      title = legend_title,
      opacity = 0.88
    )
}

# Build a continuous comparison map using the analytical sample
build_comparison_map <- function(df, value_col, legend_title, income = FALSE) {
  df <- df[!st_is_empty(df$geometry), ]
  values <- df[[value_col]]

  if (income) {
    # Share the same income scale for focal and neighboring values
    domain <- c(df$focal_income, df$neighbor_income)
    domain <- domain[is.finite(domain)]
    pal <- colorNumeric(
      palette = income_palette,
      domain = if (length(domain) == 0) c(0, 1) else domain,
      na.color = col_missing
    )
    value_label <- ifelse(is.na(values), "N/A", dollar(round(values, 0)))
    prefix <- "$"
    bins <- 4
  } else {
    domain <- c(HRI_MIN, HRI_MAX)
    pal <- colorNumeric(
      palette = hri_palette,
      domain = domain,
      na.color = col_missing
    )
    value_label <- ifelse(is.na(values), "N/A", sprintf("%.2f", values))
    prefix <- ""
    bins <- HRI_MIN:HRI_MAX
  }

  df$fill_hex <- pal(values)
  labels <- sprintf(
    "<div style='font-size: 12px; line-height: 1.4;'>
       <b style='font-size: 13px;'>%s</b><br/>
       <b>%s:</b> %s<br/>
       <b>Included neighbors:</b> %s
     </div>",
    htmlEscape(df$trct_nm), legend_title, value_label,
    ifelse(is.na(df$neighbor_count), "Not in sample", as.character(df$neighbor_count))
  ) %>%
    lapply(HTML)

  leaflet(
    df,
    options = leafletOptions(scrollWheelZoom = FALSE)
  ) %>%
    addProviderTiles(basemap_provider) %>%
    addPolygons(
      fillColor = ~fill_hex,
      fillOpacity = 0.82,
      color = "#ffffff",
      weight = 0.8,
      opacity = 1,
      highlightOptions = highlightOptions(
        weight = 2.5,
        color = "#222222",
        fillOpacity = 0.94,
        bringToFront = TRUE
      ),
      label = labels
    ) %>%
    add_numeric_legend(
      pal = pal,
      values = values,
      title = legend_title,
      missing_label = "Missing / excluded",
      prefix = prefix,
      legend_values = domain,
      bins = bins
    )
}

# Build a four-quadrant Moran scatterplot
build_moran_scatterplot <- function(
    x_scaled, lag_scaled, cluster_vec,
    x_lab, y_lab, title_str, moran_i, p_val,
    palette_map
) {
  plot_df <- data.frame(
    x = x_scaled,
    y = lag_scaled,
    cluster = cluster_vec
  ) %>%
    filter(is.finite(x), is.finite(y))

  x_rng <- range(plot_df$x, na.rm = TRUE)
  y_rng <- range(plot_df$y, na.rm = TRUE)

  # Shapes distinguish the four quadrants in addition to color
  shape_map <- setNames(c(16, 17, 15, 18, 1, 4), names(palette_map))

  ggplot(plot_df, aes(x = x, y = y)) +
    geom_hline(
      yintercept = 0, linetype = "dashed",
      color = "#666666", linewidth = 0.6
    ) +
    geom_vline(
      xintercept = 0, linetype = "dashed",
      color = "#666666", linewidth = 0.6
    ) +
    geom_point(aes(color = cluster, shape = cluster), alpha = 0.85, size = 2.4) +
    geom_smooth(
      method = "lm", formula = y ~ x, se = FALSE,
      color = "#111111", linewidth = 0.9
    ) +
    scale_color_manual(
      values = palette_map, name = "LISA Cluster", labels = cluster_labels
    ) +
    scale_shape_manual(
      values = shape_map, name = "LISA Cluster", labels = cluster_labels
    ) +
    guides(color = guide_legend(ncol = 2)) +
    annotate("text", x = x_rng[2] * 0.85, y = y_rng[2] * 0.92, label = "High-High",
             color = "#555555", fontface = "bold", size = 3.2) +
    annotate("text", x = x_rng[1] * 0.85, y = y_rng[1] * 0.92, label = "Low-Low",
             color = "#555555", fontface = "bold", size = 3.2) +
    annotate("text", x = x_rng[2] * 0.85, y = y_rng[1] * 0.92, label = "High-Low",
             color = "#555555", fontface = "bold", size = 3.2) +
    annotate("text", x = x_rng[1] * 0.85, y = y_rng[2] * 0.92, label = "Low-High",
             color = "#555555", fontface = "bold", size = 3.2) +
    labs(
      title = title_str,
      subtitle = sprintf("Global Moran's I = %.3f (p = %.4f)", moran_i, p_val),
      x = x_lab,
      y = y_lab
    ) +
    theme_minimal(base_size = 13) +
    theme(
      plot.title = element_text(face = "bold", size = 14),
      plot.subtitle = element_text(color = "#555555", size = 11),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
}


# 5. Spatial weights

# Project to meters for planar contiguity and remove isolated tracts
build_connected_weights <- function(sf_sub) {
  sf_planar <- st_transform(sf_sub, 3857)
  nb <- spdep::poly2nb(sf_planar, queen = TRUE)
  has_neighbors <- spdep::card(nb) > 0

  while (!all(has_neighbors)) {
    validate(need(sum(has_neighbors) >= MIN_TRACTS, "Not enough tracts with usable neighbors (at least six required)."))
    sf_sub <- sf_sub[has_neighbors, ]
    sf_planar <- sf_planar[has_neighbors, ]
    nb <- spdep::poly2nb(sf_planar, queen = TRUE)
    has_neighbors <- spdep::card(nb) > 0
  }
  validate(need(nrow(sf_sub) >= MIN_TRACTS, "Not enough tracts with usable neighbors (at least six required)."))

  list(
    sf = sf_sub,
    lw = spdep::nb2listw(nb, style = "W", zero.policy = FALSE)
  )
}


# Use the same seeded permutation test for both directions of the bivariate association.
calculate_bivariate_moran <- function(x, y, listw) {
  set.seed(GLOBAL_RANDOM_SEED)
  global_bv <- moran_bv(x = x, y = y, listw = listw, nsim = N_PERMUTATIONS)
  obs_I <- as.numeric(global_bv$t0)[1]
  sim_I <- as.numeric(global_bv$t)
  p_val_global <- (sum(abs(sim_I) >= abs(obs_I)) + 1) / (length(sim_I) + 1)

  list(obs_I = obs_I, p_val_global = p_val_global)
}


# 6. UI functions

inline_stat_card <- function(title, value, subtitle, accent) {
  bslib::card(
    class = "mb-2",
    style = paste0("border-top: 5px solid ", accent, ";"),
    bslib::card_body(
      padding = "12px",
      div(style = "font-size: 1rem; font-weight: 600;", title),
      div(style = "font-size: 1.65rem; font-weight: 600;", value),
      div(style = "font-size: 0.9rem;", subtitle)
    )
  )
}


# 7. User interface

ui <- page_sidebar(
  title = div(
    div(
      style = "line-height: 1.2;",
      "Historical Redlining & Contemporary Income Explorer"
    ),
    div(
      style = "font-size: 0.85rem; font-weight: 400; opacity: 0.85; margin-top: 2px;",
      "Historical HOLC grades, household income and spatial patterns across 15 U.S. urban areas"
    )
  ),
  theme = bs_theme(
    bootswatch = "flatly",
    primary = col_blue,
    secondary = col_locator,
    warning = col_vermilion,
    danger = col_vermilion,
    info = col_blue,
    success = col_green
  ),

  sidebar = sidebar(
    width = 310,

    # 1. Plain-language visualization guides (now at the top)
    conditionalPanel(
      condition = "input.main_tabs == 'Historical Redlining'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Digitized boundaries of neighborhoods assessed by the Home Owners' Loan Corporation (HOLC) in the 1930s and early 1940s. ",
        "These are original historical zones, not contemporary census tracts or HRI scores."
      ),
      tags$ul(
        style = "font-size: 0.88rem; padding-left: 1.1rem;",
        tags$li(tags$b("Blue (A):"), " Best."),
        tags$li(tags$b("Light blue (B):"), " Still Desirable."),
        tags$li(tags$b("Yellow (C):"), " Definitely Declining."),
        tags$li(tags$b("Vermilion (D):"), " Hazardous."),
        tags$li(tags$b("Dark gray:"), " Other or ungraded areas.")
      ),
      p(
        style = "font-size: 0.88rem;",
        "These terms reflect HOLC's historical assessments, not our own. ",
        "Historical survey boundaries may differ from today's city boundaries."
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'Mean Income'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Mean household income across census tracts, using the 2020-2024 American Community Survey five-year estimates. ",
        tags$b("Darker blue"), " indicates higher income; ",
        tags$b("dark gray"), " indicates no income estimate. ",
        "The income scale varies with the selected city and demographic group."
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'HRI & Income'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Compare the Historic Redlining Indicator (HRI) for contemporary census tracts (left) with mean household income (right). ",
        tags$b("Darker orange"), " indicates a less favorable historical assessment; ",
        tags$b("darker blue"), " indicates higher income. ",
        "Dark gray indicates a missing estimate or HRI score."
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'Income Clusters'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Shows how relatively high and low household incomes cluster across neighboring tracts."
      ),
      tags$ul(
        style = "font-size: 0.88rem; padding-left: 1.1rem;",
        tags$li(tags$b("Blue (High-High):"), " High income surrounded by high income."),
        tags$li(tags$b("Vermilion (Low-Low):"), " Low income surrounded by low income."),
        tags$li(tags$b("Green (High-Low):"), " High income surrounded by low income."),
        tags$li(tags$b("Purple (Low-High):"), " Low income surrounded by high income.")
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'HRI Clusters'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Shows how relatively high and low Historic Redlining Indicator (HRI) scores cluster across neighboring tracts. Higher scores indicate less favorable historical assessments. HRI scores do not depend on the demographic selection."
      ),
      tags$ul(
        style = "font-size: 0.88rem; padding-left: 1.1rem;",
        tags$li(tags$b("Vermilion (High-High):"), " High HRI surrounded by high HRI."),
        tags$li(tags$b("Blue (Low-Low):"), " Low HRI surrounded by low HRI."),
        tags$li(tags$b("Purple (High-Low):"), " High HRI surrounded by low HRI."),
        tags$li(tags$b("Green (Low-High):"), " Low HRI surrounded by high HRI.")
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'HRI / Neighbor Income'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Compares the Historic Redlining Indicator (HRI) of each focal tract with the average of its neighbors' mean household incomes. Higher HRI indicates a less favorable historical assessment."
      ),
      tags$ul(
        style = "font-size: 0.88rem; padding-left: 1.1rem;",
        tags$li(tags$b("Blue:"), " Low HRI, high neighboring income."),
        tags$li(tags$b("Vermilion:"), " High HRI, low neighboring income."),
        tags$li(tags$b("Green:"), " High HRI, high neighboring income."),
        tags$li(tags$b("Purple:"), " Low HRI, low neighboring income.")
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'Income / Neighbor HRI'",
      h6(strong("What You're Looking At")),
      p(
        style = "font-size: 0.9rem;",
        "Compares the mean household income of each focal tract with the average Historic Redlining Indicator (HRI) of its neighbors. Higher HRI indicates a less favorable historical assessment."
      ),
      tags$ul(
        style = "font-size: 0.88rem; padding-left: 1.1rem;",
        tags$li(tags$b("Blue:"), " High income, low neighboring HRI."),
        tags$li(tags$b("Vermilion:"), " Low income, high neighboring HRI."),
        tags$li(tags$b("Green:"), " Low income, low neighboring HRI."),
        tags$li(tags$b("Purple:"), " High income, high neighboring HRI.")
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs != 'Historical Redlining' && input.main_tabs != 'Mean Income' && input.main_tabs != 'HRI & Income'",
      p(
        style = "font-size: 0.88rem;",
        "Local Indicators of Spatial Association (LISA) identify patterns for individual census tracts and their neighbors. ",
        "High and low refer to values relative to the analytical sample mean. ",
        tags$b("Light gray"), " indicates no classified significant local pattern at the selected threshold; ",
        tags$b("dark gray"), " indicates missing data, no usable neighbors or an unavailable local test."
      ),
      p(
        style = "font-size: 0.88rem;",
        "The comparison maps below show the value for each focal tract and the average for its included neighbors. ",
        "Neighbors share an edge or corner and have the data required for this analysis. ",
        "Each neighboring tract receives equal weight. Hover to see the value and number of neighbors. ",
        "Dark gray on the comparison maps indicates missing required data or no usable neighbors. A tract may have usable values even if its local significance test is unavailable."
      ),
      p(
        style = "font-size: 0.88rem;",
        "The Moran scatterplot compares standardized focal values with standardized values averaged across neighbors. ",
        "Global Moran's I summarizes the overall spatial association. Global univariate tests assess positive autocorrelation; global bivariate tests use two-sided joint permutations of paired values. Local tests are two-sided (analytical for univariate, 499 conditional simulations without replacement for bivariate). Local tests are exploratory and are not adjusted for multiple testing. Interpret very small samples cautiously. ",
        "These patterns show associations, not causal effects of redlining."
      )
    ),

    hr(),

    # 2. Explore the Maps controls (now below the guide)
    div(
      class = "mb-2",
      h6(strong("Explore the Maps"), style = "margin-bottom: 2px;"),
      div(
        style = "font-size: 0.85rem; opacity: 0.85;",
        "Filter by city & view plain-language guides"
      )
    ),
    selectInput(
      "city",
      "Urban Area:",
      choices = sort(unique(tracts_sf$city)),
      selected = "Atlanta"
    ),
    leafletOutput("map_locator", height = "200px"),
    helpText("Click a point to select an urban area."),
    conditionalPanel(
      condition = "input.main_tabs != 'Historical Redlining' && input.main_tabs != 'HRI Clusters'",
      selectInput(
        "race_cd",
        "Demographic Group:",
        choices = race_choices,
        selected = "ALL"
      ),
      helpText("The household-weighted average combines race groups A-G with available income estimates. Some households may be excluded from the calculation. HRI scores are not demographic-specific.")
    ),
    conditionalPanel(
      condition = "input.main_tabs != 'Historical Redlining' && input.main_tabs != 'Mean Income' && input.main_tabs != 'HRI & Income'",
      selectInput(
        "p_thresh",
        "Significance Threshold:",
        choices = c(
          "Standard (p < 0.05)" = DEFAULT_SIGNIFICANCE_THRESHOLD,
          "Strict (p < 0.01)" = 0.01,
          "Broad (p < 0.10)" = 0.10
        ),
        selected = DEFAULT_SIGNIFICANCE_THRESHOLD
      ),
      helpText("The threshold determines which local patterns are labeled statistically significant.")
    ),

    hr(),

    # 3. Tips at the bottom
    conditionalPanel(
      condition = "input.main_tabs == 'Historical Redlining'",
      helpText(
        style = "font-size: 0.85rem;",
        tags$b("Tip:"), " Hover over a historical zone to see its original label, city and grade."
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs != 'Historical Redlining' && input.main_tabs != 'HRI Clusters'",
      helpText(
        style = "font-size: 0.85rem;",
        tags$b("Tip:"), " Hover over a tract to see its available income estimate, HRI score (1 = more favorable, 4 = less favorable), and cluster classification where applicable."
      )
    ),
    conditionalPanel(
      condition = "input.main_tabs == 'HRI Clusters'",
      helpText(
        style = "font-size: 0.85rem;",
        tags$b("Tip:"), " Hover over a tract to see its HRI score and local cluster classification."
      )
    )
  ),

  navset_card_underline(
    id = "main_tabs",
    nav_panel(
      "Historical Redlining",
      bslib::card_body(
        fill = FALSE,
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Historical HOLC Residential Security Grades"),
          leafletOutput("map_holc", height = "620px"),
          bslib::card_footer(
            tags$small(
              "Source: ",
              tags$a(
                "Mapping Inequality",
                href = "https://dsl.richmond.edu/panorama/redlining/",
                target = "_blank",
                rel = "noopener noreferrer"
              ),
              ". Digitized historical HOLC survey boundaries and grades."
            )
          )
        )
      )
    ),
    nav_panel(
      "Mean Income",
      bslib::card_body(
        fill = FALSE,
        bslib::card(
          full_screen = TRUE,
          bslib::card_header("Contemporary Mean Household Income by Census Tract"),
          leafletOutput("map_income", height = "620px")
        )
      )
    ),
    nav_panel(
      "HRI & Income",
      bslib::card_body(
        fill = FALSE,
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Historic Redlining Indicator (HRI 2020)"),
            leafletOutput("map_sbs_hri", height = "580px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Mean Household Income"),
            leafletOutput("map_sbs_inc", height = "580px")
          )
        )
      )
    ),
    nav_panel(
      "Income Clusters",
      bslib::card_body(
        fill = FALSE,
        uiOutput("vbox_moran_inc"),
        p(
          class = "text-muted mb-2",
          "Scroll down to compare focal tract values and neighboring averages."
        ),
        bslib::layout_columns(
          col_widths = c(7, 5),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Income Clusters (LISA)"),
            leafletOutput("map_lisa_inc", height = "500px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Tract Income vs. Neighboring Income"),
            plotOutput("plot_moran_inc", height = "500px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Focal Tract Mean Income"),
            leafletOutput("map_inc_focal", height = "420px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Mean Income of Neighboring Tracts"),
            leafletOutput("map_inc_neighbor", height = "420px")
          )
        )
      )
    ),
    nav_panel(
      "HRI Clusters",
      bslib::card_body(
        fill = FALSE,
        uiOutput("vbox_moran_hri"),
        p(
          class = "text-muted mb-2",
          "Scroll down to compare focal tract values and neighboring averages."
        ),
        bslib::layout_columns(
          col_widths = c(7, 5),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("HRI Clusters (LISA)"),
            leafletOutput("map_lisa_hri", height = "500px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Tract HRI vs. Neighboring HRI"),
            plotOutput("plot_moran_hri", height = "500px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Focal Tract HRI"),
            leafletOutput("map_hri_focal", height = "420px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Mean HRI of Neighboring Tracts"),
            leafletOutput("map_hri_neighbor", height = "420px")
          )
        )
      )
    ),
    nav_panel(
      "HRI / Neighbor Income",
      bslib::card_body(
        fill = FALSE,
        uiOutput("vbox_biv_1"),
        p(
          class = "text-muted mb-2",
          "Scroll down to compare focal tract values and neighboring averages."
        ),
        bslib::layout_columns(
          col_widths = c(7, 5),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("HRI and Neighboring Income (LISA)"),
            leafletOutput("map_biv_1", height = "500px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Tract HRI vs. Neighbors' Income"),
            plotOutput("plot_biv_1", height = "500px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Focal Tract HRI"),
            leafletOutput("map_biv1_focal", height = "420px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Mean Income of Neighboring Tracts"),
            leafletOutput("map_biv1_neighbor", height = "420px")
          )
        )
      )
    ),
    nav_panel(
      "Income / Neighbor HRI",
      bslib::card_body(
        fill = FALSE,
        uiOutput("vbox_biv_2"),
        p(
          class = "text-muted mb-2",
          "Scroll down to compare focal tract values and neighboring averages."
        ),
        bslib::layout_columns(
          col_widths = c(7, 5),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Income and Neighboring HRI (LISA)"),
            leafletOutput("map_biv_2", height = "500px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Tract Income vs. Neighbors' HRI"),
            plotOutput("plot_biv_2", height = "500px")
          )
        ),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Focal Tract Mean Income"),
            leafletOutput("map_biv2_focal", height = "420px")
          ),
          bslib::card(
            full_screen = TRUE,
            bslib::card_header("Mean HRI of Neighboring Tracts"),
            leafletOutput("map_biv2_neighbor", height = "420px")
          )
        )
      )
    )
  )
)


# 8. Server

server <- function(input, output, session) {

  # Data filtering

  # Aggregate or filter to one row per GEOID for the selected city and race
  city_tracts <- reactive({
    req(input$city, input$race_cd)

    df <- tracts_sf %>% filter(city == input$city)

    if (input$race_cd == "ALL") {
      df %>%
        filter(race_cd %in% LETTERS[1:7]) %>%
        group_by(GEOID, trct_nm) %>%
        summarise(
          HRI2020 = first(HRI2020),
          total_hh = if (all(is.na(hoshlds))) NA_real_ else sum(hoshlds, na.rm = TRUE),
          mean_inc = sum(men_ncm * hoshlds, na.rm = TRUE) / sum(hoshlds[!is.na(men_ncm)], na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(mean_inc = ifelse(is.nan(mean_inc), NA_real_, mean_inc))
    } else {
      df %>%
        filter(race_cd == input$race_cd) %>%
        select(GEOID, trct_nm, HRI2020, total_hh = hoshlds, mean_inc = men_ncm)
    }
  })

  # Locator map

  output$map_locator <- renderLeaflet({
    req(input$city)

    df <- locator_sf %>%
      mutate(selected = city == input$city)

    leaflet(
      df,
      options = leafletOptions(
        zoomControl = FALSE,
        scrollWheelZoom = FALSE
      )
    ) %>%
      addProviderTiles(basemap_provider) %>%
      addCircleMarkers(
        radius = ~ifelse(selected, 7, 5),
        color = "#ffffff",
        weight = 1.5,
        fillColor = ~ifelse(selected, col_blue, col_locator),
        fillOpacity = 1,
        label = ~city,
        layerId = ~city
      ) %>%
      fitBounds(
        lng1 = -125,
        lat1 = 24,
        lng2 = -66,
        lat2 = 50
      )
  })

  # Update urban area selection when a locator point is clicked
  observeEvent(input$map_locator_marker_click, {
    updateSelectInput(
      session,
      "city",
      selected = input$map_locator_marker_click$id
    )
  })

  # Historical HOLC map

  output$map_holc <- renderLeaflet({
    req(input$city)

    df <- holc_sf %>% filter(urban_area == input$city)
    validate(need(nrow(df) > 0, "No historical HOLC zones available for this area."))

    pal <- colorFactor(
      palette = unname(holc_colors),
      levels = names(holc_colors)
    )

    labels <- sprintf(
      "<div style='font-size: 12px; line-height: 1.4;'>
         <b style='font-size: 13px;'>Historical area %s</b><br/>
         <b>City:</b> %s, %s<br/>
         <b>HOLC grade:</b> %s<br/>
         <b>Historical classification:</b> %s
       </div>",
      htmlEscape(ifelse(is.na(df$label) | trimws(df$label) == "", "(unlabeled)", df$label)),
      htmlEscape(df$city),
      htmlEscape(df$state),
      htmlEscape(ifelse(is.na(df$grade) | df$grade == "", "Ungraded", df$grade)),
      htmlEscape(ifelse(is.na(df$category) | trimws(df$category) == "", "Not recorded", df$category))
    ) %>%
      lapply(HTML)

    build_choropleth_leaflet(
      df,
      pal,
      df$holc_grade,
      "Historical HOLC Grade",
      labels
    )
  })

  # Mean household income map

  output$map_income <- renderLeaflet({
    df <- city_tracts()

    pal <- colorNumeric(
      palette = income_palette,
      domain = if (all(is.na(df$mean_inc))) c(0, 1) else df$mean_inc,
      reverse = FALSE,
      na.color = col_missing
    )

    labels <- make_hover_labels(df)

    leaflet(
      df,
      options = leafletOptions(scrollWheelZoom = FALSE)
    ) %>%
      addProviderTiles(basemap_provider) %>%
      addPolygons(
        fillColor = ~pal(mean_inc),
        fillOpacity = 0.82,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(
          weight = 2.5,
          color = "#222222",
          fillOpacity = 0.94,
          bringToFront = TRUE
        ),
        label = labels
      ) %>%
      add_numeric_legend(
        pal = pal,
        values = df$mean_inc,
        title = "Mean Income",
        missing_label = "No income estimate",
        prefix = "$"
      )
  })

  # Side-by-side HRI and income maps

  output$map_sbs_hri <- renderLeaflet({
    df <- city_tracts()

    pal_hri <- colorNumeric(
      palette = hri_palette,
      domain = c(HRI_MIN, HRI_MAX),
      reverse = FALSE,
      na.color = col_missing
    )

    labels <- make_hover_labels(df)

    leaflet(
      df,
      options = leafletOptions(scrollWheelZoom = FALSE)
    ) %>%
      addProviderTiles(basemap_provider) %>%
      addPolygons(
        fillColor = ~pal_hri(HRI2020),
        fillOpacity = 0.82,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#222222", bringToFront = TRUE),
        label = labels
      ) %>%
      add_numeric_legend(
        pal = pal_hri,
        values = df$HRI2020,
        title = "HRI (1-4)",
        missing_label = "No HRI score",
        legend_values = c(HRI_MIN, HRI_MAX),
        bins = HRI_MIN:HRI_MAX
      )
  })

  output$map_sbs_inc <- renderLeaflet({
    df <- city_tracts()

    pal_inc <- colorNumeric(
      palette = income_palette,
      domain = if (all(is.na(df$mean_inc))) c(0, 1) else df$mean_inc,
      reverse = FALSE,
      na.color = col_missing
    )

    labels <- make_hover_labels(df)

    leaflet(
      df,
      options = leafletOptions(scrollWheelZoom = FALSE)
    ) %>%
      addProviderTiles(basemap_provider) %>%
      addPolygons(
        fillColor = ~pal_inc(mean_inc),
        fillOpacity = 0.82,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#222222", bringToFront = TRUE),
        label = labels
      ) %>%
      add_numeric_legend(
        pal = pal_inc,
        values = df$mean_inc,
        title = "Mean Income",
        missing_label = "No income estimate",
        prefix = "$"
      )
  })

  # Univariate LISA: income

  lisa_inc_data <- reactive({
    df <- city_tracts()
    inc_valid <- df %>% filter(is.finite(mean_inc))
    validate(need(nrow(inc_valid) >= MIN_TRACTS, "Not enough valid tracts to compute spatial autocorrelation."))

    conn <- build_connected_weights(inc_valid)
    inc_valid <- conn$sf
    lw_inc <- conn$lw
    validate(need(is.finite(sd(inc_valid$mean_inc)) && sd(inc_valid$mean_inc) > 0,
                  "Income estimates do not vary sufficiently in this sample."))

    moran_res <- moran.test(inc_valid$mean_inc, lw_inc, alternative = "greater", zero.policy = FALSE)
    local_m <- localmoran(inc_valid$mean_inc, lw_inc, alternative = "two.sided", zero.policy = FALSE)

    inc_scaled <- as.numeric(scale(inc_valid$mean_inc))
    lag_scaled <- as.numeric(lag.listw(lw_inc, inc_scaled, zero.policy = TRUE))
    p_vals <- as.numeric(local_m[, 5])
    thresh <- as.numeric(input$p_thresh)

    levels_inc <- c(
      "High-High (Affluent Cluster)",
      "Low-Low (Low-Income Cluster)",
      "High-Low (High Outlier)",
      "Low-High (Low Outlier)",
      "Not Significant",
      "Missing / excluded"
    )

    res_df <- inc_valid %>%
      st_drop_geometry() %>%
      mutate(
        lisa_cluster = case_when(
          !is.finite(p_vals) | p_vals < 0 | p_vals > 1 ~ "Missing / excluded",
          p_vals >= thresh | inc_scaled == 0 | lag_scaled == 0 ~ "Not Significant",
          inc_scaled > 0 & lag_scaled > 0 ~ "High-High (Affluent Cluster)",
          inc_scaled < 0 & lag_scaled < 0 ~ "Low-Low (Low-Income Cluster)",
          inc_scaled > 0 & lag_scaled < 0 ~ "High-Low (High Outlier)",
          inc_scaled < 0 & lag_scaled > 0 ~ "Low-High (Low Outlier)",
          TRUE ~ "Missing / excluded"
        )
      ) %>%
      select(GEOID, lisa_cluster)

    plot_sf <- df %>%
      left_join(res_df, by = "GEOID") %>%
      mutate(lisa_cluster = factor(coalesce(lisa_cluster, "Missing / excluded"), levels = levels_inc))

    # Prepare focal and neighboring values in their original units
    neighbor_count <- spdep::card(lw_inc$neighbours)
    comparison_data <- inc_valid %>%
      st_drop_geometry() %>%
      transmute(
        GEOID,
        neighbor_count = neighbor_count,
        focal_income = ifelse(neighbor_count > 0, mean_inc, NA_real_),
        neighbor_income = ifelse(
          neighbor_count > 0,
          lag.listw(lw_inc, mean_inc, zero.policy = TRUE),
          NA_real_
        )
      )

    comparison_sf <- df %>%
      left_join(comparison_data, by = "GEOID")

    list(
      comparison_sf = comparison_sf,
      sf = plot_sf,
      moran = moran_res,
      levels = levels_inc,
      x_scaled = inc_scaled,
      lag_scaled = lag_scaled,
      clusters = res_df$lisa_cluster
    )
  })

  # Univariate LISA: HRI

  lisa_hri_data <- reactive({
    req(input$city)
    df <- tracts_sf %>%
      filter(city == input$city) %>%
      distinct(GEOID, .keep_all = TRUE) %>%
      select(GEOID, trct_nm, HRI2020) %>%
      arrange(GEOID)
    hri_valid <- df %>% filter(is.finite(HRI2020))
    validate(need(nrow(hri_valid) >= MIN_TRACTS, "Not enough tracts with HRI scores in this city."))

    conn <- build_connected_weights(hri_valid)
    hri_valid <- conn$sf
    lw_hri <- conn$lw
    validate(need(is.finite(sd(hri_valid$HRI2020)) && sd(hri_valid$HRI2020) > 0,
                  "HRI scores do not vary sufficiently in this sample."))

    moran_res <- moran.test(hri_valid$HRI2020, lw_hri, alternative = "greater", zero.policy = FALSE)
    local_m <- localmoran(hri_valid$HRI2020, lw_hri, alternative = "two.sided", zero.policy = FALSE)

    hri_scaled <- as.numeric(scale(hri_valid$HRI2020))
    lag_scaled <- as.numeric(lag.listw(lw_hri, hri_scaled, zero.policy = TRUE))
    p_vals <- as.numeric(local_m[, 5])
    thresh <- as.numeric(input$p_thresh)

    levels_hri <- c(
      "High-High (High HRI Cluster)",
      "Low-Low (Low HRI Cluster)",
      "High-Low (High Outlier)",
      "Low-High (Low Outlier)",
      "Not Significant",
      "Missing / excluded"
    )

    res_df <- hri_valid %>%
      st_drop_geometry() %>%
      mutate(
        lisa_cluster = case_when(
          !is.finite(p_vals) | p_vals < 0 | p_vals > 1 ~ "Missing / excluded",
          p_vals >= thresh | hri_scaled == 0 | lag_scaled == 0 ~ "Not Significant",
          hri_scaled > 0 & lag_scaled > 0 ~ "High-High (High HRI Cluster)",
          hri_scaled < 0 & lag_scaled < 0 ~ "Low-Low (Low HRI Cluster)",
          hri_scaled > 0 & lag_scaled < 0 ~ "High-Low (High Outlier)",
          hri_scaled < 0 & lag_scaled > 0 ~ "Low-High (Low Outlier)",
          TRUE ~ "Missing / excluded"
        )
      ) %>%
      select(GEOID, lisa_cluster)

    plot_sf <- df %>%
      left_join(res_df, by = "GEOID") %>%
      mutate(lisa_cluster = factor(coalesce(lisa_cluster, "Missing / excluded"), levels = levels_hri))

    # Prepare focal and neighboring values in their original units
    neighbor_count <- spdep::card(lw_hri$neighbours)
    comparison_data <- hri_valid %>%
      st_drop_geometry() %>%
      transmute(
        GEOID,
        neighbor_count = neighbor_count,
        focal_hri = ifelse(neighbor_count > 0, HRI2020, NA_real_),
        neighbor_hri = ifelse(
          neighbor_count > 0,
          lag.listw(lw_hri, HRI2020, zero.policy = TRUE),
          NA_real_
        )
      )

    comparison_sf <- df %>%
      left_join(comparison_data, by = "GEOID")

    list(
      comparison_sf = comparison_sf,
      sf = plot_sf,
      moran = moran_res,
      levels = levels_hri,
      x_scaled = hri_scaled,
      lag_scaled = lag_scaled,
      clusters = res_df$lisa_cluster
    )
  })

  # Bivariate LISA

  biv_lisa_data <- reactive({
    df <- city_tracts()
    biv_data <- df %>% filter(is.finite(HRI2020), is.finite(mean_inc))
    validate(need(nrow(biv_data) >= MIN_TRACTS, "Not enough complete cases (HRI + Income) for bivariate analysis."))

    conn <- build_connected_weights(biv_data)
    biv_data <- conn$sf
    lw_biv <- conn$lw
    validate(
      need(is.finite(sd(biv_data$HRI2020)) && sd(biv_data$HRI2020) > 0,
           "HRI scores do not vary sufficiently in this sample."),
      need(is.finite(sd(biv_data$mean_inc)) && sd(biv_data$mean_inc) > 0,
           "Income estimates do not vary sufficiently in this sample.")
    )

    hri_scaled <- as.numeric(scale(biv_data$HRI2020))
    inc_scaled <- as.numeric(scale(biv_data$mean_inc))
    lag_inc_scaled <- as.numeric(lag.listw(lw_biv, inc_scaled, zero.policy = TRUE))
    lag_hri_scaled <- as.numeric(lag.listw(lw_biv, hri_scaled, zero.policy = TRUE))
    thresh <- as.numeric(input$p_thresh)

    # HRI (focal) vs. neighboring income
    levels_biv1 <- c(
      "High HRI - High Income",
      "Low HRI - Low Income",
      "High HRI - Low Income",
      "Low HRI - High Income",
      "Not Significant",
      "Missing / excluded"
    )

    local_bv_1 <- localmoran_bv(
      x = biv_data$HRI2020,
      y = biv_data$mean_inc,
      listw = lw_biv,
      nsim = N_PERMUTATIONS,
      alternative = "two.sided",
      iseed = LOCAL_RANDOM_SEED,
      no_repeat_in_row = TRUE,
      zero.policy = FALSE
    )
    p_vals_1 <- as.numeric(local_bv_1[, "Pr(z != E(Ibvi)) Sim"])

    biv_res_1 <- biv_data %>%
      st_drop_geometry() %>%
      mutate(
        biv_cluster_1 = case_when(
          !is.finite(p_vals_1) | p_vals_1 < 0 | p_vals_1 > 1 ~ "Missing / excluded",
          p_vals_1 >= thresh | hri_scaled == 0 | lag_inc_scaled == 0 ~ "Not Significant",
          hri_scaled > 0 & lag_inc_scaled > 0 ~ "High HRI - High Income",
          hri_scaled < 0 & lag_inc_scaled < 0 ~ "Low HRI - Low Income",
          hri_scaled > 0 & lag_inc_scaled < 0 ~ "High HRI - Low Income",
          hri_scaled < 0 & lag_inc_scaled > 0 ~ "Low HRI - High Income",
          TRUE ~ "Missing / excluded"
        )
      ) %>%
      select(GEOID, biv_cluster_1)

    plot_df_1 <- df %>%
      left_join(biv_res_1, by = "GEOID") %>%
      mutate(biv_cluster_1 = factor(coalesce(biv_cluster_1, "Missing / excluded"), levels = levels_biv1))

    # Mean income (focal) vs. neighboring HRI
    levels_biv2 <- c(
      "High Income - High HRI",
      "Low Income - Low HRI",
      "High Income - Low HRI",
      "Low Income - High HRI",
      "Not Significant",
      "Missing / excluded"
    )

    global_bv <- calculate_bivariate_moran(
      x = biv_data$mean_inc,
      y = biv_data$HRI2020,
      listw = lw_biv
    )
    obs_I <- global_bv$obs_I
    p_val_global <- global_bv$p_val_global

    local_bv_2 <- localmoran_bv(
      x = biv_data$mean_inc,
      y = biv_data$HRI2020,
      listw = lw_biv,
      nsim = N_PERMUTATIONS,
      alternative = "two.sided",
      iseed = LOCAL_RANDOM_SEED,
      no_repeat_in_row = TRUE,
      zero.policy = FALSE
    )
    p_vals_2 <- as.numeric(local_bv_2[, "Pr(z != E(Ibvi)) Sim"])

    biv_res_2 <- biv_data %>%
      st_drop_geometry() %>%
      mutate(
        biv_cluster_2 = case_when(
          !is.finite(p_vals_2) | p_vals_2 < 0 | p_vals_2 > 1 ~ "Missing / excluded",
          p_vals_2 >= thresh | inc_scaled == 0 | lag_hri_scaled == 0 ~ "Not Significant",
          inc_scaled > 0 & lag_hri_scaled > 0 ~ "High Income - High HRI",
          inc_scaled < 0 & lag_hri_scaled < 0 ~ "Low Income - Low HRI",
          inc_scaled > 0 & lag_hri_scaled < 0 ~ "High Income - Low HRI",
          inc_scaled < 0 & lag_hri_scaled > 0 ~ "Low Income - High HRI",
          TRUE ~ "Missing / excluded"
        )
      ) %>%
      select(GEOID, biv_cluster_2)

    plot_df_2 <- df %>%
      left_join(biv_res_2, by = "GEOID") %>%
      mutate(biv_cluster_2 = factor(coalesce(biv_cluster_2, "Missing / excluded"), levels = levels_biv2))

    global_bv_1 <- calculate_bivariate_moran(x = biv_data$HRI2020, y = biv_data$mean_inc, listw = lw_biv)
    obs_I_1 <- global_bv_1$obs_I
    p_val_global_1 <- global_bv_1$p_val_global

    # Prepare focal and neighboring values in their original units
    neighbor_count <- spdep::card(lw_biv$neighbours)
    comparison_data <- biv_data %>%
      st_drop_geometry() %>%
      transmute(
        GEOID,
        neighbor_count = neighbor_count,
        focal_income = ifelse(neighbor_count > 0, mean_inc, NA_real_),
        neighbor_income = ifelse(
          neighbor_count > 0,
          lag.listw(lw_biv, mean_inc, zero.policy = TRUE),
          NA_real_
        ),
        focal_hri = ifelse(neighbor_count > 0, HRI2020, NA_real_),
        neighbor_hri = ifelse(
          neighbor_count > 0,
          lag.listw(lw_biv, HRI2020, zero.policy = TRUE),
          NA_real_
        )
      )

    comparison_sf <- df %>%
      left_join(comparison_data, by = "GEOID")

    list(
      comparison_sf = comparison_sf,
      df1 = plot_df_1,
      df2 = plot_df_2,
      levels1 = levels_biv1,
      levels2 = levels_biv2,
      hri_scaled = hri_scaled,
      inc_scaled = inc_scaled,
      lag_inc_scaled = lag_inc_scaled,
      lag_hri_scaled = lag_hri_scaled,
      clusters1 = biv_res_1$biv_cluster_1,
      clusters2 = biv_res_2$biv_cluster_2,
      obs_I_1 = obs_I_1,
      p_val_global_1 = p_val_global_1,
      obs_I = obs_I,
      p_val_global = p_val_global
    )
  })

  # Comparison maps

  output$map_inc_focal <- renderLeaflet({
    res <- lisa_inc_data()
    build_comparison_map(
      res$comparison_sf,
      "focal_income",
      "Mean income",
      income = TRUE
    )
  })

  output$map_inc_neighbor <- renderLeaflet({
    res <- lisa_inc_data()
    build_comparison_map(
      res$comparison_sf,
      "neighbor_income",
      "Neighboring mean income",
      income = TRUE
    )
  })

  output$map_hri_focal <- renderLeaflet({
    res <- lisa_hri_data()
    build_comparison_map(
      res$comparison_sf,
      "focal_hri",
      "HRI (1-4)"
    )
  })

  output$map_hri_neighbor <- renderLeaflet({
    res <- lisa_hri_data()
    build_comparison_map(
      res$comparison_sf,
      "neighbor_hri",
      "Neighboring HRI (1-4)"
    )
  })

  output$map_biv1_focal <- renderLeaflet({
    res <- biv_lisa_data()
    build_comparison_map(
      res$comparison_sf,
      "focal_hri",
      "HRI (1-4)"
    )
  })

  output$map_biv1_neighbor <- renderLeaflet({
    res <- biv_lisa_data()
    build_comparison_map(
      res$comparison_sf,
      "neighbor_income",
      "Neighboring mean income",
      income = TRUE
    )
  })

  output$map_biv2_focal <- renderLeaflet({
    res <- biv_lisa_data()
    build_comparison_map(
      res$comparison_sf,
      "focal_income",
      "Mean income",
      income = TRUE
    )
  })

  output$map_biv2_neighbor <- renderLeaflet({
    res <- biv_lisa_data()
    build_comparison_map(
      res$comparison_sf,
      "neighbor_hri",
      "Neighboring HRI (1-4)"
    )
  })

  # LISA maps, summary cards and scatterplots

  output$map_lisa_inc <- renderLeaflet({
    res <- lisa_inc_data()

    pal <- colorFactor(
      palette = c(col_blue, col_vermilion, col_green, col_purple, col_neutral, col_missing),
      levels = res$levels
    )

    labels <- make_hover_labels(res$sf, cluster_col = "lisa_cluster", cluster_label = "Income LISA")
    build_choropleth_leaflet(
      res$sf,
      pal,
      res$sf$lisa_cluster,
      paste0("Income LISA (p < ", input$p_thresh, ")"),
      labels
    )
  })

  output$vbox_moran_inc <- renderUI({
    res <- lisa_inc_data()
    n_hh <- sum(res$clusters == "High-High (Affluent Cluster)", na.rm = TRUE)
    n_ll <- sum(res$clusters == "Low-Low (Low-Income Cluster)", na.rm = TRUE)

    bslib::layout_columns(
      col_widths = c(7, 5),
      inline_stat_card(
        title = "High-income tracts surrounded by high-income neighbors",
        value = paste(n_hh, "tracts"),
        subtitle = p("High-High income"),
        accent = col_blue
      ),
      inline_stat_card(
        title = "Low-income tracts surrounded by low-income neighbors",
        value = paste(n_ll, "tracts"),
        subtitle = p("Low-Low income"),
        accent = col_vermilion
      )
    )
  })

  output$plot_moran_inc <- renderPlot({
    res <- lisa_inc_data()
    pal_map <- c(
      "High-High (Affluent Cluster)" = col_blue,
      "Low-Low (Low-Income Cluster)" = col_vermilion,
      "High-Low (High Outlier)" = col_green,
      "Low-High (Low Outlier)" = col_purple,
      "Not Significant" = col_neutral,
      "Missing / excluded" = col_missing
    )
    build_moran_scatterplot(
      x_scaled = res$x_scaled,
      lag_scaled = res$lag_scaled,
      cluster_vec = res$clusters,
      x_lab = "Standardized Mean Income (Z-Score)",
      y_lab = "Spatial Lag of Mean Income",
      title_str = "Moran Scatterplot: Mean Income",
      moran_i = as.numeric(res$moran$estimate[1]),
      p_val = res$moran$p.value,
      palette_map = pal_map
    )
  })

  output$vbox_moran_hri <- renderUI({
    res <- lisa_hri_data()
    n_hh <- sum(res$clusters == "High-High (High HRI Cluster)", na.rm = TRUE)
    n_ll <- sum(res$clusters == "Low-Low (Low HRI Cluster)", na.rm = TRUE)

    bslib::layout_columns(
      col_widths = c(7, 5),
      inline_stat_card(
        title = "High-HRI tracts surrounded by high-HRI neighbors",
        value = paste(n_hh, "tracts"),
        subtitle = p("High-High HRI"),
        accent = col_vermilion
      ),
      inline_stat_card(
        title = "Low-HRI tracts surrounded by low-HRI neighbors",
        value = paste(n_ll, "tracts"),
        subtitle = p("Low-Low HRI"),
        accent = col_blue
      )
    )
  })

  output$map_lisa_hri <- renderLeaflet({
    res <- lisa_hri_data()

    pal <- colorFactor(
      palette = c(col_vermilion, col_blue, col_purple, col_green, col_neutral, col_missing),
      levels = res$levels
    )

    labels <- make_hover_labels(res$sf, cluster_col = "lisa_cluster", cluster_label = "HRI LISA", show_income = FALSE)
    build_choropleth_leaflet(
      res$sf,
      pal,
      res$sf$lisa_cluster,
      paste0("HRI LISA (p < ", input$p_thresh, ")"),
      labels
    )
  })

  output$plot_moran_hri <- renderPlot({
    res <- lisa_hri_data()
    pal_map <- c(
      "High-High (High HRI Cluster)" = col_vermilion,
      "Low-Low (Low HRI Cluster)" = col_blue,
      "High-Low (High Outlier)" = col_purple,
      "Low-High (Low Outlier)" = col_green,
      "Not Significant" = col_neutral,
      "Missing / excluded" = col_missing
    )
    build_moran_scatterplot(
      x_scaled = res$x_scaled,
      lag_scaled = res$lag_scaled,
      cluster_vec = res$clusters,
      x_lab = "Standardized HRI 2020 Score (Z-Score)",
      y_lab = "Spatial Lag of HRI 2020",
      title_str = "Moran Scatterplot: Historic Redlining Indicator",
      moran_i = as.numeric(res$moran$estimate[1]),
      p_val = res$moran$p.value,
      palette_map = pal_map
    )
  })

  output$map_biv_1 <- renderLeaflet({
    res <- biv_lisa_data()

    pal <- colorFactor(
      palette = c(col_green, col_purple, col_vermilion, col_blue, col_neutral, col_missing),
      levels = res$levels1
    )

    labels <- make_hover_labels(res$df1, cluster_col = "biv_cluster_1", cluster_label = "Bivariate LISA")
    build_choropleth_leaflet(
      res$df1,
      pal,
      res$df1$biv_cluster_1,
      paste0("Bivariate LISA (p < ", input$p_thresh, ")"),
      labels
    )
  })

  output$vbox_biv_1 <- renderUI({
    res <- biv_lisa_data()
    n_lh <- sum(res$clusters1 == "Low HRI - High Income", na.rm = TRUE)
    n_hl <- sum(res$clusters1 == "High HRI - Low Income", na.rm = TRUE)

    bslib::layout_columns(
      col_widths = c(7, 5),
      inline_stat_card(
        title = "Low-HRI tracts surrounded by high-income neighbors",
        value = paste(n_lh, "tracts"),
        subtitle = p("Low HRI / high neighboring income"),
        accent = col_blue
      ),
      inline_stat_card(
        title = "High-HRI tracts surrounded by low-income neighbors",
        value = paste(n_hl, "tracts"),
        subtitle = p("High HRI / low neighboring income"),
        accent = col_vermilion
      )
    )
  })

  output$plot_biv_1 <- renderPlot({
    res <- biv_lisa_data()
    pal_map <- c(
      "High HRI - High Income" = col_green,
      "Low HRI - Low Income" = col_purple,
      "High HRI - Low Income" = col_vermilion,
      "Low HRI - High Income" = col_blue,
      "Not Significant" = col_neutral,
      "Missing / excluded" = col_missing
    )
    build_moran_scatterplot(
      x_scaled = res$hri_scaled,
      lag_scaled = res$lag_inc_scaled,
      cluster_vec = res$clusters1,
      x_lab = "Focal Tract HRI 2020 (Z-Score)",
      y_lab = "Neighbors' Mean Income (Spatial Lag)",
      title_str = "Bivariate Moran: HRI vs. Neighbor Income",
      moran_i = res$obs_I_1,
      p_val = res$p_val_global_1,
      palette_map = pal_map
    )
  })

  output$map_biv_2 <- renderLeaflet({
    res <- biv_lisa_data()

    pal <- colorFactor(
      palette = c(col_purple, col_green, col_blue, col_vermilion, col_neutral, col_missing),
      levels = res$levels2
    )

    labels <- make_hover_labels(res$df2, cluster_col = "biv_cluster_2", cluster_label = "Bivariate LISA")
    build_choropleth_leaflet(
      res$df2,
      pal,
      res$df2$biv_cluster_2,
      paste0("Bivariate LISA (p < ", input$p_thresh, ")"),
      labels
    )
  })

  output$vbox_biv_2 <- renderUI({
    res <- biv_lisa_data()
    n_lh <- sum(res$clusters2 == "Low Income - High HRI", na.rm = TRUE)
    n_hl <- sum(res$clusters2 == "High Income - Low HRI", na.rm = TRUE)

    bslib::layout_columns(
      col_widths = c(7, 5),
      inline_stat_card(
        title = "High-income tracts surrounded by low-HRI neighbors",
        value = paste(n_hl, "tracts"),
        subtitle = p("High Income / Low-HRI Neighbors"),
        accent = col_blue
      ),
      inline_stat_card(
        title = "Low-income tracts surrounded by high-HRI neighbors",
        value = paste(n_lh, "tracts"),
        subtitle = p("Low Income / High-HRI Neighbors"),
        accent = col_vermilion
      )
    )
  })

  output$plot_biv_2 <- renderPlot({
    res <- biv_lisa_data()
    pal_map <- c(
      "High Income - High HRI" = col_purple,
      "Low Income - Low HRI" = col_green,
      "High Income - Low HRI" = col_blue,
      "Low Income - High HRI" = col_vermilion,
      "Not Significant" = col_neutral,
      "Missing / excluded" = col_missing
    )
    build_moran_scatterplot(
      x_scaled = res$inc_scaled,
      lag_scaled = res$lag_hri_scaled,
      cluster_vec = res$clusters2,
      x_lab = "Focal Tract Mean Income (Z-Score)",
      y_lab = "Neighbors' HRI 2020 (Spatial Lag)",
      title_str = "Bivariate Moran: Income vs. Neighbor HRI",
      moran_i = res$obs_I,
      p_val = res$p_val_global,
      palette_map = pal_map
    )
  })
}


# 9. Run application

shinyApp(ui, server)
