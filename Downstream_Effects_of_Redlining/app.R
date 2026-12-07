#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)
library(bslib)
library(sf)
library(dplyr)
library(scales)
library(spdep)
library(leaflet)
library(htmltools)
library(bsicons)
library(ggplot2)

# Disable spherical geometry issues during spatial weights calculation
sf_use_s2(FALSE)

# Load pre-processed shapefile, combine Minneapolis & St. Paul into "Twin Cities",
# and transform to WGS84 (EPSG:4326) for Leaflet
tracts_sf <- read_sf("../data/processed/tract_HRI_twincities_sf2.shp") %>%
  mutate(
    city = case_when(
      city %in% c("Minneapolis", "St. Paul", "Saint Paul", "St Paul") ~ "Twin Cities",
      substr(GEOID, 1, 5) %in% c("27053", "27123") ~ "Twin Cities",
      TRUE ~ city
    )
  ) %>%
  st_transform(4326)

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

# Helper to build rich HTML hover tooltips consistently across maps
make_hover_labels <- function(df, cluster_col = NULL, cluster_label = "LISA Cluster") {
  hri_str <- ifelse(is.na(df$HRI2020), "N/A (Outside HOLC)", sprintf("%.2f", df$HRI2020))
  inc_str <- ifelse(is.na(df$mean_inc), "N/A", dollar(round(df$mean_inc, 0)))
  hh_str  <- ifelse(is.na(df$total_hh), "0", comma(df$total_hh))

  cluster_line <- if (!is.null(cluster_col)) {
    sprintf("<br/><b>%s:</b> %s", cluster_label, as.character(df[[cluster_col]]))
  } else {
    ""
  }

  sprintf(
    "<div style='font-size: 12px; line-height: 1.4;'>
       <b style='font-size: 13px;'>%s</b><br/>
       <b>HRI 2020 Score:</b> %s<br/>
       <b>Mean Income:</b> %s<br/>
       <b>Households:</b> %s%s
     </div>",
    df$trct_nm, hri_str, inc_str, hh_str, cluster_line
  ) %>%
    lapply(HTML)
}

# Reusable base leaflet map builder
build_choropleth_leaflet <- function(df, pal, values, legend_title, labels) {
  keep        <- !st_is_empty(df$geometry)
  df          <- df[keep, ] %>% st_cast("MULTIPOLYGON", warn = FALSE)
  vals_chr    <- as.character(values[keep])
  df$fill_hex <- as.character(pal(vals_chr))
  labels      <- labels[keep]

  leaflet(df) %>%
    addProviderTiles(providers$CartoDB.Positron) %>%
    addPolygons(
      fillColor = ~fill_hex,
      fillOpacity = 0.78,
      color = "#ffffff",
      weight = 0.8,
      opacity = 1,
      highlightOptions = highlightOptions(
        weight = 2.5,
        color = "#222222",
        fillOpacity = 0.92,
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
      labels = levels(values),
      title = legend_title,
      opacity = 0.85
    )
}

# Reusable 4-Quadrant Moran Scatterplot Builder
build_moran_scatterplot <- function(x_scaled, lag_scaled, cluster_vec,
                                    x_lab, y_lab, title_str, moran_i, p_val,
                                    palette_map) {
  plot_df <- data.frame(
    x = x_scaled,
    y = lag_scaled,
    cluster = cluster_vec
  ) %>%
    filter(!is.na(x), !is.na(y))

  # Compute quadrant label coordinates cleanly inside plot bounds
  x_rng <- range(plot_df$x, na.rm = TRUE)
  y_rng <- range(plot_df$y, na.rm = TRUE)

  ggplot(plot_df, aes(x = x, y = y, color = cluster)) +
    # Quadrant dividers at (0, 0)
    geom_hline(yintercept = 0, linetype = "dashed", color = "#666666", linewidth = 0.6) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#666666", linewidth = 0.6) +
    # Scatter points
    geom_point(alpha = 0.8, size = 2.4) +
    # OLS slope equals Global Moran's I
    geom_smooth(method = "lm", se = FALSE, color = "#111111", linewidth = 0.9) +
    scale_color_manual(values = palette_map, name = "LISA Cluster") +
    # Subtle quadrant corner annotations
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
      subtitle = sprintf("Global Moran's I = %.3f (p = %.4f) — Line slope equals Global I", moran_i, p_val),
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

# Helper: Project to meters for planar poly2nb() and drop 0-neighbor isolates
build_connected_weights <- function(sf_sub) {
  sf_planar     <- st_transform(sf_sub, 3857)
  nb            <- spdep::poly2nb(sf_planar, queen = TRUE)
  has_neighbors <- spdep::card(nb) > 0

  while (!all(has_neighbors) && sum(has_neighbors) > 5) {
    sf_sub        <- sf_sub[has_neighbors, ]
    sf_planar     <- sf_planar[has_neighbors, ]
    nb            <- spdep::poly2nb(sf_planar, queen = TRUE)
    has_neighbors <- spdep::card(nb) > 0
  }

  list(
    sf = sf_sub,
    lw = spdep::nb2listw(nb, style = "W", zero.policy = TRUE)
  )
}

# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------
ui <- page_sidebar(
  title = "Historical Redlining & Contemporary Income Explorer",
  theme = bs_theme(bootswatch = "flatly"),

  sidebar = sidebar(
    width = 300,
    selectInput(
      "city",
      "Metropolitan Area:",
      choices = sort(unique(tracts_sf$city)),
      selected = "Atlanta"
    ),
    selectInput(
      "race_cd",
      "Demographic Group:",
      choices = race_choices,
      selected = "ALL"
    ),
    selectInput(
      "p_thresh",
      "LISA Significance Threshold (p-value):",
      choices = c("p < 0.05" = 0.05, "p < 0.01" = 0.01, "p < 0.10" = 0.10),
      selected = 0.05
    ),
    hr(),
    helpText(
      "Hover over any census tract to inspect its name, HRI 2020 score (1 = Best, 4 = Hazardous), ",
      "mean household income, and spatial cluster classification."
    )
  ),

  navset_card_underline(
    nav_panel(
      "1. Mean Income",
      card_body(
        fill = FALSE,
        leafletOutput("map_income", height = "650px")
      )
    ),
    nav_panel(
      "2. HRI vs. Income Side-by-Side",
      bslib::card_body(
        fill = FALSE,
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            bslib::card_header("Historical Redlining Index (HRI 2020)"),
            leafletOutput("map_sbs_hri", height = "580px")
          ),
          bslib::card(
            bslib::card_header("Mean Household Income"),
            leafletOutput("map_sbs_inc", height = "580px")
          )
        )
      )
    ),
    nav_panel(
      "3. Univariate LISA (Income)",
      card_body(
        fill = FALSE,
        uiOutput("vbox_moran_inc"),
        layout_columns(
          col_widths = c(7, 5),
          leafletOutput("map_lisa_inc", height = "540px"),
          plotOutput("plot_moran_inc", height = "540px")
        )
      )
    ),
    nav_panel(
      "4. Univariate LISA (HRI 2020)",
      card_body(
        fill = FALSE,
        uiOutput("vbox_moran_hri"),
        layout_columns(
          col_widths = c(7, 5),
          leafletOutput("map_lisa_hri", height = "540px"),
          plotOutput("plot_moran_hri", height = "540px")
        )
      )
    ),
    nav_panel(
      "5. Bivariate LISA: HRI -> Neighbor Income",
      card_body(
        fill = FALSE,
        uiOutput("vbox_biv_1"),
        layout_columns(
          col_widths = c(7, 5),
          leafletOutput("map_biv_1", height = "540px"),
          plotOutput("plot_biv_1", height = "540px")
        )
      )
    ),
    nav_panel(
      "6. Bivariate LISA: Income -> Neighbor HRI",
      card_body(
        fill = FALSE,
        uiOutput("vbox_biv_2"),
        layout_columns(
          col_widths = c(7, 5),
          leafletOutput("map_biv_2", height = "540px"),
          plotOutput("plot_biv_2", height = "540px")
        )
      )
    )
  )
)
# ------------------------------------------------------------------------------
# SERVER
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # Reactive: Aggregate or filter tracts to 1 row per GEOID for selected city & race
  city_tracts <- reactive({
    req(input$city, input$race_cd)

    df <- tracts_sf %>% filter(city == input$city)

    if (input$race_cd == "ALL") {
      df %>%
        filter(race_cd %in% LETTERS[1:7]) %>%
        group_by(GEOID, trct_nm) %>%
        summarise(
          HRI2020  = first(HRI2020),
          total_hh = sum(hoshlds, na.rm = TRUE),
          mean_inc = sum(men_ncm * hoshlds, na.rm = TRUE) / sum(hoshlds[!is.na(men_ncm)], na.rm = TRUE),
          .groups  = "drop"
        ) %>%
        mutate(mean_inc = ifelse(is.nan(mean_inc), NA_real_, mean_inc))
    } else {
      df %>%
        filter(race_cd == input$race_cd) %>%
        select(GEOID, trct_nm, HRI2020, total_hh = hoshlds, mean_inc = men_ncm)
    }
  })

  # ----------------------------------------------------------------------------
  # MAP 1: Mean Household Income Choropleth
  # ----------------------------------------------------------------------------
  output$map_income <- renderLeaflet({
    df <- city_tracts()

    pal <- colorNumeric(
      palette = "magma",
      domain = df$mean_inc,
      reverse = TRUE,
      na.color = "#d9d9d9"
    )

    labels <- make_hover_labels(df)

    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal(mean_inc),
        fillOpacity = 0.78,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(
          weight = 2.5,
          color = "#222222",
          fillOpacity = 0.92,
          bringToFront = TRUE
        ),
        label = labels
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = ~mean_inc,
        title = "Mean Income",
        labFormat = labelFormat(prefix = "$"),
        opacity = 0.85,
        na.label = "Zero HH / Suppressed"
      )
  })

  # ----------------------------------------------------------------------------
  # MAP 2: Side-by-Side HRI vs. Income
  # ----------------------------------------------------------------------------
  output$map_sbs_hri <- renderLeaflet({
    df <- city_tracts()

    pal_hri <- colorNumeric(
      palette = "plasma",
      domain = c(1, 4),
      reverse = TRUE,
      na.color = "#d9d9d9"
    )

    labels <- make_hover_labels(df)

    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal_hri(HRI2020),
        fillOpacity = 0.78,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#222222", bringToFront = TRUE),
        label = labels
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal_hri,
        values = ~HRI2020,
        title = "HRI (1-4)",
        opacity = 0.85,
        na.label = "No HOLC Grade"
      )
  })

  output$map_sbs_inc <- renderLeaflet({
    df <- city_tracts()

    pal_inc <- colorNumeric(
      palette = "viridis",
      domain = df$mean_inc,
      reverse = FALSE,
      na.color = "#d9d9d9"
    )

    labels <- make_hover_labels(df)

    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.Positron) %>%
      addPolygons(
        fillColor = ~pal_inc(mean_inc),
        fillOpacity = 0.78,
        color = "#ffffff",
        weight = 0.8,
        opacity = 1,
        highlightOptions = highlightOptions(weight = 2.5, color = "#222222", bringToFront = TRUE),
        label = labels
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal_inc,
        values = ~mean_inc,
        title = "Mean Income",
        labFormat = labelFormat(prefix = "$"),
        opacity = 0.85,
        na.label = "Zero HH / Suppressed"
      )
  })

  # ----------------------------------------------------------------------------
  # MAP 3: Univariate LISA — Mean Income
  # ----------------------------------------------------------------------------
  lisa_inc_data <- reactive({
    df <- city_tracts()
    inc_valid <- df %>% filter(!is.na(mean_inc))
    validate(need(nrow(inc_valid) > 5, "Not enough valid tracts to compute spatial autocorrelation."))

    conn <- build_connected_weights(inc_valid)
    inc_valid <- conn$sf
    lw_inc    <- conn$lw
    validate(need(nrow(inc_valid) > 5, "Not enough connected tracts for spatial autocorrelation."))

    moran_res <- moran.test(inc_valid$mean_inc, lw_inc, zero.policy = TRUE)
    local_m   <- localmoran(inc_valid$mean_inc, lw_inc, zero.policy = TRUE)

    inc_scaled <- as.numeric(unlist(scale(inc_valid$mean_inc)))
    lag_scaled <- as.numeric(unlist(lag.listw(lw_inc, inc_scaled, zero.policy = TRUE)))
    p_vals     <- as.numeric(unlist(local_m[, 5]))
    thresh     <- as.numeric(input$p_thresh)

    levels_inc <- c(
      "High-High (Affluent Cluster)",
      "Low-Low (Low-Income Cluster)",
      "High-Low (High Outlier)",
      "Low-High (Low Outlier)",
      "Not Significant",
      "Missing / Isolated"
    )

    res_df <- inc_valid %>%
      st_drop_geometry() %>%
      mutate(
        lisa_cluster = case_when(
          p_vals >= thresh                  ~ "Not Significant",
          inc_scaled > 0 & lag_scaled > 0   ~ "High-High (Affluent Cluster)",
          inc_scaled < 0 & lag_scaled < 0   ~ "Low-Low (Low-Income Cluster)",
          inc_scaled > 0 & lag_scaled < 0   ~ "High-Low (High Outlier)",
          inc_scaled < 0 & lag_scaled > 0   ~ "Low-High (Low Outlier)"
        )
      ) %>%
      select(GEOID, lisa_cluster)

    plot_sf <- df %>%
      left_join(res_df, by = "GEOID") %>%
      mutate(lisa_cluster = factor(coalesce(lisa_cluster, "Missing / Isolated"), levels = levels_inc))

    list(
      sf         = plot_sf,
      moran      = moran_res,
      levels     = levels_inc,
      x_scaled   = inc_scaled,
      lag_scaled = lag_scaled,
      clusters   = res_df$lisa_cluster
    )
  })

  # ----------------------------------------------------------------------------
  # MAP 4: Univariate LISA — HRI 2020
  # ----------------------------------------------------------------------------
  lisa_hri_data <- reactive({
    df <- city_tracts()
    hri_valid <- df %>% filter(!is.na(HRI2020))
    validate(need(nrow(hri_valid) > 5, "Not enough tracts with HRI scores in this city."))

    conn <- build_connected_weights(hri_valid)
    hri_valid <- conn$sf
    lw_hri    <- conn$lw
    validate(need(nrow(hri_valid) > 5, "Not enough connected HRI tracts in this city."))

    moran_res <- moran.test(hri_valid$HRI2020, lw_hri, zero.policy = TRUE)
    local_m   <- localmoran(hri_valid$HRI2020, lw_hri, zero.policy = TRUE)

    hri_scaled <- as.numeric(unlist(scale(hri_valid$HRI2020)))
    lag_scaled <- as.numeric(unlist(lag.listw(lw_hri, hri_scaled, zero.policy = TRUE)))
    p_vals     <- as.numeric(unlist(local_m[, 5]))
    thresh     <- as.numeric(input$p_thresh)

    levels_hri <- c(
      "High-High (High HRI Cluster)",
      "Low-Low (Low HRI Cluster)",
      "High-Low (High Outlier)",
      "Low-High (Low Outlier)",
      "Not Significant",
      "No HRI / Isolated"
    )

    res_df <- hri_valid %>%
      st_drop_geometry() %>%
      mutate(
        lisa_cluster = case_when(
          p_vals >= thresh                  ~ "Not Significant",
          hri_scaled > 0 & lag_scaled > 0   ~ "High-High (High HRI Cluster)",
          hri_scaled < 0 & lag_scaled < 0   ~ "Low-Low (Low HRI Cluster)",
          hri_scaled > 0 & lag_scaled < 0   ~ "High-Low (High Outlier)",
          hri_scaled < 0 & lag_scaled > 0   ~ "Low-High (Low Outlier)"
        )
      ) %>%
      select(GEOID, lisa_cluster)

    plot_sf <- df %>%
      left_join(res_df, by = "GEOID") %>%
      mutate(lisa_cluster = factor(coalesce(lisa_cluster, "No HRI / Isolated"), levels = levels_hri))

    list(
      sf         = plot_sf,
      moran      = moran_res,
      levels     = levels_hri,
      x_scaled   = hri_scaled,
      lag_scaled = lag_scaled,
      clusters   = res_df$lisa_cluster
    )
  })

  # ----------------------------------------------------------------------------
  # MAPS 5 & 6: Bivariate LISA (Shared Computation)
  # ----------------------------------------------------------------------------
  biv_lisa_data <- reactive({
    df <- city_tracts()
    biv_data <- df %>% filter(!is.na(HRI2020), !is.na(mean_inc))
    validate(need(nrow(biv_data) > 5, "Not enough complete cases (HRI + Income) for bivariate analysis."))

    conn <- build_connected_weights(biv_data)
    biv_data <- conn$sf
    lw_biv   <- conn$lw
    validate(need(nrow(biv_data) > 5, "Not enough connected complete cases for bivariate analysis."))

    hri_scaled     <- as.numeric(unlist(scale(biv_data$HRI2020)))
    inc_scaled     <- as.numeric(unlist(scale(biv_data$mean_inc)))
    lag_inc_scaled <- as.numeric(unlist(lag.listw(lw_biv, inc_scaled, zero.policy = TRUE)))
    lag_hri_scaled <- as.numeric(unlist(lag.listw(lw_biv, hri_scaled, zero.policy = TRUE)))
    thresh         <- as.numeric(input$p_thresh)

    # Map 1: HRI (Focal) vs Neighboring Income
    levels_biv1 <- c(
      "High HRI - High Income",
      "Low HRI - Low Income",
      "High HRI - Low Income",
      "Low HRI - High Income",
      "Not Significant",
      "No HRI / Isolated"
    )

    set.seed(123)
    local_bv_1 <- localmoran_bv(
      x           = biv_data$HRI2020,
      y           = biv_data$mean_inc,
      listw       = lw_biv,
      nsim        = 499,
      zero.policy = TRUE
    )
    p_vals_1 <- as.numeric(unlist(local_bv_1[, "Pr(folded) Sim"]))

    biv_res_1 <- biv_data %>%
      st_drop_geometry() %>%
      mutate(
        biv_cluster_1 = case_when(
          p_vals_1 >= thresh                  ~ "Not Significant",
          hri_scaled > 0 & lag_inc_scaled > 0 ~ "High HRI - High Income",
          hri_scaled < 0 & lag_inc_scaled < 0 ~ "Low HRI - Low Income",
          hri_scaled > 0 & lag_inc_scaled < 0 ~ "High HRI - Low Income",
          hri_scaled < 0 & lag_inc_scaled > 0 ~ "Low HRI - High Income"
        )
      ) %>%
      select(GEOID, biv_cluster_1)

    plot_df_1 <- df %>%
      left_join(biv_res_1, by = "GEOID") %>%
      mutate(biv_cluster_1 = factor(coalesce(biv_cluster_1, "No HRI / Isolated"), levels = levels_biv1))

    # Map 2: Mean Income (Focal) vs Neighboring HRI
    levels_biv2 <- c(
      "High Income - High HRI",
      "Low Income - Low HRI",
      "High Income - Low HRI",
      "Low Income - High HRI",
      "Not Significant",
      "No HRI / Isolated"
    )

    set.seed(123)
    global_bv <- moran_bv(
      x           = biv_data$mean_inc,
      y           = biv_data$HRI2020,
      listw       = lw_biv,
      nsim        = 499
    )
    obs_I        <- as.numeric(unlist(global_bv$t0))[1]
    sim_I        <- as.numeric(unlist(global_bv$t))
    p_val_global <- (sum(abs(sim_I) >= abs(obs_I)) + 1) / (length(sim_I) + 1)

    set.seed(123)
    local_bv_2 <- localmoran_bv(
      x           = biv_data$mean_inc,
      y           = biv_data$HRI2020,
      listw       = lw_biv,
      nsim        = 499,
      zero.policy = TRUE
    )
    p_vals_2 <- as.numeric(unlist(local_bv_2[, "Pr(folded) Sim"]))

    biv_res_2 <- biv_data %>%
      st_drop_geometry() %>%
      mutate(
        biv_cluster_2 = case_when(
          p_vals_2 >= thresh                  ~ "Not Significant",
          inc_scaled > 0 & lag_hri_scaled > 0 ~ "High Income - High HRI",
          inc_scaled < 0 & lag_hri_scaled < 0 ~ "Low Income - Low HRI",
          inc_scaled > 0 & lag_hri_scaled < 0 ~ "High Income - Low HRI",
          inc_scaled < 0 & lag_hri_scaled > 0 ~ "Low Income - High HRI"
        )
      ) %>%
      select(GEOID, biv_cluster_2)

    plot_df_2 <- df %>%
      left_join(biv_res_2, by = "GEOID") %>%
      mutate(biv_cluster_2 = factor(coalesce(biv_cluster_2, "No HRI / Isolated"), levels = levels_biv2))

    spearman_res <- cor.test(
      biv_data$HRI2020,
      biv_data$mean_inc,
      method = "spearman",
      exact = FALSE
    )
    # Add Global Bivariate Moran's I for Direction 1 (x = HRI, y = Income)
    set.seed(123)
    global_bv_1    <- moran_bv(x = biv_data$HRI2020, y = biv_data$mean_inc, listw = lw_biv, nsim = 499)
    obs_I_1        <- as.numeric(unlist(global_bv_1$t0))[1]
    sim_I_1        <- as.numeric(unlist(global_bv_1$t))
    p_val_global_1 <- (sum(abs(sim_I_1) >= abs(obs_I_1)) + 1) / (length(sim_I_1) + 1)

    list(
      df1            = plot_df_1,
      df2            = plot_df_2,
      levels1        = levels_biv1,
      levels2        = levels_biv2,
      hri_scaled     = hri_scaled,
      inc_scaled     = inc_scaled,
      lag_inc_scaled = lag_inc_scaled,
      lag_hri_scaled = lag_hri_scaled,
      clusters1      = biv_res_1$biv_cluster_1,
      clusters2      = biv_res_2$biv_cluster_2,
      obs_I_1        = obs_I_1,
      p_val_global_1 = p_val_global_1,
      obs_I          = obs_I,
      p_val_global   = p_val_global,
      spearman       = spearman_res
    )
  })

  # ----------------------------------------------------------------------------
  # OUTPUTS FOR TABS 3-6
  # ----------------------------------------------------------------------------
  output$map_lisa_inc <- renderLeaflet({
    res <- lisa_inc_data()

    pal <- colorFactor(
      palette = c("#2b5c8f", "#d95f02", "#a6bddb", "#fdb863", "#d9d9d9", "#f2f2f2"),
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
    res   <- lisa_inc_data()
    i_val <- as.numeric(res$moran$estimate[1])
    p_val <- res$moran$p.value
    n_hh  <- sum(res$clusters == "High-High (Affluent Cluster)", na.rm = TRUE)
    n_ll  <- sum(res$clusters == "Low-Low (Low-Income Cluster)", na.rm = TRUE)

    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Global Moran's I (Income)",
        value = sprintf("%.3f", i_val),
        showcase = bs_icon("diagram-3"),
        theme = ifelse(p_val < 0.05, "primary", "secondary"),
        p(sprintf("p-value: %s", format.pval(p_val, digits = 3, eps = 0.0001)))
      ),
      value_box(
        title = "Affluent Clusters (High-High)",
        value = paste(n_hh, "Tracts"),
        showcase = bs_icon("arrow-up-right-circle"),
        theme = "info",
        p("High-income tracts surrounded by high-income neighbors")
      ),
      value_box(
        title = "Low-Income Clusters (Low-Low)",
        value = paste(n_ll, "Tracts"),
        showcase = bs_icon("arrow-down-right-circle"),
        theme = "warning",
        p("Low-income tracts surrounded by low-income neighbors")
      )
    )
  })

  output$plot_moran_inc <- renderPlot({
    res <- lisa_inc_data()
    pal_map <- c(
      "High-High (Affluent Cluster)" = "#2b5c8f",
      "Low-Low (Low-Income Cluster)" = "#d95f02",
      "High-Low (High Outlier)"      = "#a6bddb",
      "Low-High (Low Outlier)"       = "#fdb863",
      "Not Significant"              = "#b3b3b3"
    )
    build_moran_scatterplot(
      x_scaled    = res$x_scaled,
      lag_scaled  = res$lag_scaled,
      cluster_vec = res$clusters,
      x_lab       = "Standardized Mean Income (Z-Score)",
      y_lab       = "Spatial Lag of Mean Income",
      title_str   = "Moran Scatterplot: Mean Income",
      moran_i     = as.numeric(res$moran$estimate[1]),
      p_val       = res$moran$p.value,
      palette_map = pal_map
    )
  })

  output$vbox_moran_hri <- renderUI({
    res   <- lisa_hri_data()
    i_val <- as.numeric(res$moran$estimate[1])
    p_val <- res$moran$p.value
    n_hh  <- sum(res$clusters == "High-High (High HRI Cluster)", na.rm = TRUE)
    n_ll  <- sum(res$clusters == "Low-Low (Low HRI Cluster)", na.rm = TRUE)

    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Global Moran's I (HRI 2020)",
        value = sprintf("%.3f", i_val),
        showcase = bs_icon("grid-3x3-gap"),
        theme = ifelse(p_val < 0.05, "primary", "secondary"),
        p(sprintf("p-value: %s", format.pval(p_val, digits = 3, eps = 0.0001)))
      ),
      value_box(
        title = "Redlined Cores (High-High HRI)",
        value = paste(n_hh, "Tracts"),
        showcase = bs_icon("exclamation-triangle"),
        theme = "danger",
        p("Contiguous historically Grade C/D neighborhoods")
      ),
      value_box(
        title = "Greenlined Cores (Low-Low HRI)",
        value = paste(n_ll, "Tracts"),
        showcase = bs_icon("shield-check"),
        theme = "success",
        p("Contiguous historically Grade A/B neighborhoods")
      )
    )
  })

  output$map_lisa_hri <- renderLeaflet({
    res <- lisa_hri_data()

    pal <- colorFactor(
      palette = c("#2b5c8f", "#d95f02", "#a6bddb", "#fdb863", "#d9d9d9", "#f2f2f2"),
      levels = res$levels
    )

    labels <- make_hover_labels(res$sf, cluster_col = "lisa_cluster", cluster_label = "HRI LISA")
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
      "High-High (High HRI Cluster)" = "#2b5c8f",
      "Low-Low (Low HRI Cluster)"   = "#d95f02",
      "High-Low (High Outlier)"      = "#a6bddb",
      "Low-High (Low Outlier)"       = "#fdb863",
      "Not Significant"              = "#b3b3b3"
    )
    build_moran_scatterplot(
      x_scaled    = res$x_scaled,
      lag_scaled  = res$lag_scaled,
      cluster_vec = res$clusters,
      x_lab       = "Standardized HRI 2020 Score (Z-Score)",
      y_lab       = "Spatial Lag of HRI 2020",
      title_str   = "Moran Scatterplot: Historical Redlining Index",
      moran_i     = as.numeric(res$moran$estimate[1]),
      p_val       = res$moran$p.value,
      palette_map = pal_map
    )
  })

  output$map_biv_1 <- renderLeaflet({
    res <- biv_lisa_data()

    pal <- colorFactor(
      palette = c("#a6bddb", "#fdb863", "#d95f02", "#2b5c8f", "#cccccc", "#f2f2f2"),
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
    res    <- biv_lisa_data()
    rho    <- as.numeric(res$spearman$estimate)
    rho_p  <- res$spearman$p.value
    n_hl   <- sum(res$clusters1 == "High HRI - Low Income", na.rm = TRUE)

    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Bivariate Moran's I",
        value = sprintf("%.3f", res$obs_I_1),
        showcase = bs_icon("intersect"),
        theme = "primary",
        p(sprintf("Permutation p = %.4f", res$p_val_global_1))
      ),
      value_box(
        title = "Spearman Rank Correlation",
        value = sprintf("ρ = %.3f", rho),
        showcase = bs_icon("graph-down"),
        theme = "secondary",
        p(sprintf("Within-tract HRI vs. Income (p = %s)", format.pval(rho_p, digits = 3)))
      ),
      value_box(
        title = "Redlined & Low-Income Spillover",
        value = paste(n_hl, "Tracts"),
        showcase = bs_icon("geo-alt-fill"),
        theme = "warning",
        p("High HRI tracts bordered by low-income neighbors")
      )
    )
  })

  output$plot_biv_1 <- renderPlot({
    res <- biv_lisa_data()
    pal_map <- c(
      "High HRI - High Income" = "#a6bddb",
      "Low HRI - Low Income"   = "#fdb863",
      "High HRI - Low Income"  = "#d95f02",
      "Low HRI - High Income"  = "#2b5c8f",
      "Not Significant"        = "#b3b3b3"
    )
    build_moran_scatterplot(
      x_scaled    = res$hri_scaled,
      lag_scaled  = res$lag_inc_scaled,
      cluster_vec = res$clusters1,
      x_lab       = "Focal Tract HRI 2020 (Z-Score)",
      y_lab       = "Neighbors' Mean Income (Spatial Lag)",
      title_str   = "Bivariate Moran: HRI vs. Neighbor Income",
      moran_i     = res$obs_I_1,
      p_val       = res$p_val_global_1,
      palette_map = pal_map
    )
  })

  output$map_biv_2 <- renderLeaflet({
    res <- biv_lisa_data()

    pal <- colorFactor(
      palette = c("#fdb863", "#a6bddb", "#2b5c8f", "#d95f02", "#cccccc", "#f2f2f2"),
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
    res  <- biv_lisa_data()
    n_lh <- sum(res$clusters2 == "Low Income - High HRI", na.rm = TRUE)
    n_hl <- sum(res$clusters2 == "High Income - Low HRI", na.rm = TRUE)

    layout_columns(
      col_widths = c(4, 4, 4),
      value_box(
        title = "Global Bivariate Moran's I",
        value = sprintf("%.3f", res$obs_I),
        showcase = bs_icon("intersect"),
        theme = "primary",
        p(sprintf("Permutation p = %.4f (499 sims)", res$p_val_global))
      ),
      value_box(
        title = "Low Income / High-HRI Neighbors",
        value = paste(n_lh, "Tracts"),
        showcase = bs_icon("house-exclamation"),
        theme = "warning",
        p("Low-income tracts embedded in redlined zones")
      ),
      value_box(
        title = "High Income / Low-HRI Neighbors",
        value = paste(n_hl, "Tracts"),
        showcase = bs_icon("house-check"),
        theme = "info",
        p("Affluent tracts embedded in greenlined zones")
      )
    )
  })

  output$plot_biv_2 <- renderPlot({
    res <- biv_lisa_data()
    pal_map <- c(
      "High Income - High HRI" = "#fdb863",
      "Low Income - Low HRI"   = "#a6bddb",
      "High Income - Low HRI"  = "#2b5c8f",
      "Low Income - High HRI"  = "#d95f02",
      "Not Significant"        = "#b3b3b3"
    )
    build_moran_scatterplot(
      x_scaled    = res$inc_scaled,
      lag_scaled  = res$lag_hri_scaled,
      cluster_vec = res$clusters2,
      x_lab       = "Focal Tract Mean Income (Z-Score)",
      y_lab       = "Neighbors' HRI 2020 (Spatial Lag)",
      title_str   = "Bivariate Moran: Income vs. Neighbor HRI",
      moran_i     = res$obs_I,
      p_val       = res$p_val_global,
      palette_map = pal_map
    )
  })
}

shinyApp(ui, server)
