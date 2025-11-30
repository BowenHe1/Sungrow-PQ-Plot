# P-Q plot
Server <- function(input, output, session){
  options(shiny.maxRequestSize=30*1024^2)
  
  # SG4400UD-MV-US ------------------------------------------------------------
  PQ_sg4400ud_mv_us <- callModule(module = PQ_Server, id = 'pq_sg4400UD_MV_US')  
  
  clicked_cosphi <- reactiveVal(NULL)
  clicked_bv <- reactiveVal(NULL)
  
  # Specific Function to compute bus voltage (bv)
  compute_bv_sg4400ud_mv_us <- function(cosphi, gridV) {
    if (is.null(cosphi)) return(NA)
    if (gridV == 1) {
      if (-0.85 < cosphi & cosphi <= -0.8) return(915)
      if (-0.9 < cosphi & cosphi <= -0.85) return(915)
      if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.95) return(0.0154 * cosphi + 915.0146)
      if (0.95 < cosphi & cosphi <= 1) return(-766.4650 * cosphi + 1681.4950)
      if (0.9 < cosphi & cosphi <= 0.95) return(-303.4932 * cosphi + 1241.6718)
      if (0.85 < cosphi & cosphi <= 0.9) return(-223.1102 * cosphi + 1169.3271)
      if (0.8 < cosphi & cosphi <= 0.85) return(-179.7231 * cosphi + 1132.4480)
    }else if(gridV == 0.95){
      if (-0.85 < cosphi & cosphi <= -0.8) return(915)
      if (-0.9 < cosphi & cosphi <= -0.85) return(915)
      if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.95) return(915.0146)
      if (0.95 < cosphi & cosphi <= 1) return(915.0146)
      if (0.9 < cosphi & cosphi <= 0.95) return(-158.53 * cosphi + 1065.6018)
      if (0.85 < cosphi & cosphi <= 0.9) return(-223.1102 * cosphi + 1123.73)
      if (0.8 < cosphi & cosphi <= 0.85) return(-179.7231 * cosphi + 1086.85)
    }else if(gridV == 0.9){
      if (-0.85 < cosphi & cosphi <= -0.8) return(915)
      if (-0.9 < cosphi & cosphi <= -0.85) return(915)
      if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.95) return(915.0146)
      if (0.95 < cosphi & cosphi <= 1) return(915.0146)
      if (0.9 < cosphi & cosphi <= 0.95) return(915.6018)
      if (0.85 < cosphi & cosphi <= 0.9) return(915)
      if (0.8 < cosphi & cosphi <= 0.85) return(915)
    }else if(gridV == 1.05){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-59.9077*cosphi + 888.1588)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-74.3701*cosphi + 875.8658)
      if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 851.7509)
      if (-1 < cosphi & cosphi <= -0.95) return(6.5510 * cosphi + 954.0805)
      if (0.95 < cosphi & cosphi <= 1) return(-766.4650 * cosphi + 1727.0965)
      if (0.9 < cosphi & cosphi <= 0.95) return(-303.4932 * cosphi + 1287.2733)
      if (0.85 < cosphi & cosphi <= 0.9) return(-223.1102 * cosphi + 1214.9286)
      if (0.8 < cosphi & cosphi <= 0.85) return(-179.7230 * cosphi + 1178.0495)
    }else if(gridV == 1.075){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-59.9077*cosphi + 910.9596)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-74.3701*cosphi + 898.6665)
      if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 874.5517)
      if (-1 < cosphi & cosphi <= -0.95) return(6.5510 * cosphi + 976.8813)
      if (0.95 < cosphi & cosphi <= 1) return(-766.4650 * cosphi + 1749.8972)
      if (0.9 < cosphi & cosphi <= 0.95) return(-303.4932 * cosphi + 1310.0741)
      if (0.85 < cosphi & cosphi <= 0.9) return(-223.1102 * cosphi + 1237.7294)
      if (0.8 < cosphi & cosphi <= 0.85) return(-179.7230 * cosphi + 1200.8503)
    }else if(gridV == 1.1){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-59.9077*cosphi + 933.7603)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-74.3701*cosphi + 921.4673)
      if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 897.3524)
      if (-1 < cosphi & cosphi <= -0.95) return(6.5510 * cosphi + 999.6820)
      if (0.95 < cosphi & cosphi <= 1) return(-766.4650 * cosphi + 1772.6980)
      if (0.9 < cosphi & cosphi <= 0.95) return(-303.4932 * cosphi + 1332.8748)
      if (0.85 < cosphi & cosphi <= 0.9) return(-223.1102 * cosphi + 1260.5301)
      if (0.8 < cosphi & cosphi <= 0.85) return(-179.7230 * cosphi + 1223.6510)
    }
  }
  generate_points_in_polygon <- function(n, polygon) {
    # Get bounding box of the polygon
    bbox <- data.frame(
      xmin = min(polygon$x), xmax = max(polygon$x),
      ymin = min(polygon$y), ymax = max(polygon$y)
    )
    
    points <- data.frame(x = numeric(), y = numeric())
    
    # Generate candidate points and filter by polygon
    while (nrow(points) < n) {
      candidates <- data.frame(
        x = runif(n, bbox$xmin, bbox$xmax),
        y = runif(n, bbox$ymin, bbox$ymax)
      )
      
      # Check which points are inside the polygon
      inside <- sp::point.in.polygon(candidates$x, candidates$y, polygon$x, polygon$y)
      points <- rbind(points, candidates[inside > 0, ])
    }
    
    points[1:n, ]  # Return exactly n points
  }
  observeEvent(event_data("plotly_click", source = "A"), {
    ed <- event_data("plotly_click", source = "A")
    req(ed)
    p <- ed$y
    q <- ed$x
    if (q < 0){
      cosphi <- -1 * p / sqrt(p^2 + q^2)
    } else{
      cosphi <- p / sqrt(p^2 + q^2)
    }
    clicked_cosphi(round(cosphi, 4))
    clicked_bv(compute_bv_sg4400ud_mv_us(cosphi, PQ_sg4400ud_mv_us()$gridV_pu))
  })
  
  # Specific random points function  
  random_points_sg4400ud_mv_us <- reactive({
    df_sg4400ud_mv_us <- PQ_calc_func_SG4400UD_MV_US(PQ_sg4400ud_mv_us()$temp, 
                                                     PQ_sg4400ud_mv_us()$pf, 
                                                     PQ_sg4400ud_mv_us()$gridV_pu,
                                                     PQ_sg4400ud_mv_us()$dc_voltage,
                                                     rated_power=4400,
                                                     PQ_sg4400ud_mv_us()$ap_derate_pct) 
    
    p_min_sg4400ud_mv_us <- df_sg4400ud_mv_us[df_sg4400ud_mv_us$q == min(df_sg4400ud_mv_us$q), ] %>% pull(p)
    p_max_sg4400ud_mv_us <- df_sg4400ud_mv_us[df_sg4400ud_mv_us$q == max(df_sg4400ud_mv_us$q), ] %>% pull(p)
    p0_sg4400ud_mv_us<- df_sg4400ud_mv_us[df_sg4400ud_mv_us$q == 0, ] %>% pull(p)
    cos_theta_value_sg4400ud_mv_us <- p_max_sg4400ud_mv_us/sqrt((max(df_sg4400ud_mv_us$q)^2 + p_max_sg4400ud_mv_us^2))
    
    sector_polygon_sg4400ud_mv_us <- data.frame(
      x = c(0, min(df_sg4400ud_mv_us$q), df_sg4400ud_mv_us$q, max(df_sg4400ud_mv_us$q), 0),      # Starting at (0, 0), then following the curve, and back to (0, 0)
      y = c(0, p_min_sg4400ud_mv_us, df_sg4400ud_mv_us$p, p_max_sg4400ud_mv_us, 0)           # Y values for the curve, and back to 0
    )
    
    # Generate 5000 points inside the sector polygon
    random_points_sg4400ud_mv_us <- generate_points_in_polygon(20000, sector_polygon_sg4400ud_mv_us)
    random_points_sg4400ud_mv_us$cosphi <- with(random_points_sg4400ud_mv_us, ifelse(x < 0, -1, 1) * y / sqrt(x^2 + y^2))
    random_points_sg4400ud_mv_us$bv <- sapply(random_points_sg4400ud_mv_us$cosphi, function(cosphi) compute_bv_sg4400ud_mv_us(cosphi, PQ_sg4400ud_mv_us()$gridV_pu))
    random_points_sg4400ud_mv_us <- random_points_sg4400ud_mv_us %>%
      mutate(text = ifelse(
        x > 0,
        paste0(round(y, 1), " kW + j ", round(x, 1), " kVAr\n",
               "DC Voltage Required ~ ", round(bv, 1), " V\n",
               "Pf = cosΦ = ", round(cosphi,2)),
        paste0(round(y, 1), " kW ", "- j ", round(abs(x),1), " kVAr\n",
               "DC Voltage Required ~ ", round(bv, 1), " V\n",
               "Pf = cosΦ = ", round(cosphi,2))
      ))
    
    return(random_points_sg4400ud_mv_us)
  })
  output$pq_plot_4400UD_MV_US <- renderPlotly({
    
    df <- PQ_calc_func_SG4400UD_MV_US(PQ_sg4400ud_mv_us()$temp, 
                                      PQ_sg4400ud_mv_us()$pf, 
                                      PQ_sg4400ud_mv_us()$gridV_pu,
                                      PQ_sg4400ud_mv_us()$dc_voltage,
                                      rated_power=4400,
                                      PQ_sg4400ud_mv_us()$ap_derate_pct) 
    
    
    
    p_min <- df[df$q == min(df$q), ] %>% pull(p)
    p_max <- df[df$q == max(df$q), ] %>% pull(p)
    p0<- df[df$q == 0, ] %>% pull(p)
    cos_theta_value <- p_max/sqrt((max(df$q)^2 + p_max^2))
    
    plt <- ggplot(df, aes(x = q, y = p)) + 
      geom_line() + 
      theme_bw() +
      scale_y_continuous(breaks = seq(0, max(df$p, na.rm = TRUE), by = 200), 
                         limits = c(-0.05 * max(df$p), max(df$p, na.rm = TRUE))) +
      geom_segment(aes(x = 0, y = 0, xend = min(q), yend = p_min), colour = "red" ) + 
      geom_segment(aes(x = 0, y = 0, xend = max(q), yend = p_max), colour = "red") +
      geom_segment(aes(x = min(q), y = p_min, xend = max(q), yend = p_max), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = min(q), y = p_min, xend = min(q), yend = 0), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = max(q), y = p_max, xend = max(q), yend = 0), colour = "black", linetype = "dotted") +
      geom_segment(aes(x = 0, y = 0, xend = 0, yend = p0), colour = "black", linetype = "dotted") +
      #annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.5, 
      #label = bquote("cos" * theta * "=" ~ .(cos_theta_value) * " degrees"), hjust = 0)
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.2, 
               label = "0.8<cosФ<1", hjust = 0) +
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * -0.05, 
               label = "This PQ curve only serves the situation under the 2000m altitude", hjust = 0) +
      geom_point(
        data = random_points_sg4400ud_mv_us(), 
        aes(x = x, y = y, text = text),
        color = "transparent"
      ) +
      labs(
        x = "Reactive Power Q (kVAr)",
        y = "Active Power P (kW)"
      )
    
    #annotate("text", x = min(df$q), y = -0.05 * max(df$p), label = "<-Leading", hjust = 0, vjust = 1, fontface = "bold", size = 4) +
    #annotate("text", x = max(df$q), y = -0.05 * max(df$p), label = "Lagging->", hjust = 1, vjust = 1, fontface = "bold", size = 4)
    
    # Display the plot
    
    ggplotly(plt, tooltip = "text", source = 'A') %>%
      layout(
        clickmode = 'event+select',   # Enable click events
        dragmode = 'select',          # Allow selecting areas on the plot
        hovermode = 'closest'         # Ensure hover works on points
      ) %>% 
      htmlwidgets::onRender("
function(el, x) {
  let traceWithPoints = el.data.findIndex(trace => trace.mode === 'markers');
  let traceWithCurve = el.data.findIndex(trace => trace.mode === 'lines');
  if (traceWithPoints === -1 || traceWithCurve === -1) return;

  let pointColors = Array(el.data[traceWithPoints].x.length).fill('rgba(0,0,0,0)');

  el.on('plotly_click', function(event) {
    let pointIndex = event.points[0].pointIndex;
    let clickedX = event.points[0].x;
    let clickedY = event.points[0].y;

    // Update point color
    pointColors.fill('rgba(0,0,0,0)');
    pointColors[pointIndex] = 'orange';
    Plotly.restyle(el, { 'marker.color': [pointColors] }, [traceWithPoints]);

    // Remove existing line
    let lineIndex = el.data.findIndex(t => t.name === 'clicked-line');
    if (lineIndex !== -1) Plotly.deleteTraces(el, lineIndex);

    // Compute angle of clicked point
    let clickedAngle = Math.atan2(clickedY, clickedX);

    // Find closest point on curve with matching angle
    let curveX = el.data[traceWithCurve].x;
    let curveY = el.data[traceWithCurve].y;

    let closest = { x: 0, y: 0, angleDiff: Infinity };
    for (let i = 0; i < curveX.length; i++) {
      let angle = Math.atan2(curveY[i], curveX[i]);
      let diff = Math.abs(clickedAngle - angle);
      if (diff < closest.angleDiff) {
        closest = { x: curveX[i], y: curveY[i], angleDiff: diff };
      }
    }

    // Add a new trace from origin to the edge of the curve
    let lineTrace = {
      x: [0, closest.x],
      y: [0, closest.y],
      mode: 'lines',
      name: 'clicked-line',
      line: {
        color: 'blue',
        width: 2,
        dash: 'dot'
      },
      hoverinfo: 'skip',
      showlegend: false
    };

    Plotly.addTraces(el, lineTrace);
  });
}
") %>% layout(
  margin = list(b = 80),  # increase bottom margin
  annotations = list(
    list(
      x = 0, y = -0.12,
      text = "<- Leading",
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "left", yanchor = "top",
      font = list(size = 15)
    ),
    list(
      x = 1, y = -0.12,
      text = "Lagging ->",
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "right", yanchor = "top",
      font = list(size = 15)
    )
  )
)
  })
  
  # #output$pq_clickinfo_4400UD_MV_US <- renderPrint({
  #   event_data <- event_data("plotly_click")
  #   if (is.null(event_data)) {
  #     "Click anywhere in the plot area to see P/Q values."
  #   } else {
  #     cosphi <- event_data$y/sqrt((event_data$y^2 + event_data$x^2))
  #     #clicked_cosphi(cosphi)
  #     
  #   bv  <- compute_bv(cosphi, PQ_sg4400ud_mv_us()$gridV_pu)
  #     cat(
  #       "You clicked on the plot!\n",
  #       "Here are the values:\n",
  #       paste("P-value (y):", event_data$y), "\n",
  #       paste("Q-value (x):", event_data$x), "\n",
  #       paste("CosPhi:", cosphi), "\n",
  #       paste("Bus Voltage value (V):", bv), "\n",
  #       "Thank you for interacting!"
  #     )
  #     
  #   }
  # })
  
  # output$bp_plot_4400UD_MV_US <- renderPlotly({
  #    
  #    df <- data.frame(CosPhi = c(-0.8, -0.85, -0.9, -0.95, 1, 0.95, 0.9, 0.85, 0.8), 
  #                     BusV1 = c(915, 915, 915, 914.99997,915.03, 953.35326, 968.53, 979.683365, 988.66952), 
  #                     BusV0.95 = c(915, 915, 915, 915, 915, 915, 922.92642, 934.081865, 943.06802), 
  #                     BusV0.9 = c(915, 915, 915, 915, 915, 915, 915, 915, 915), 
  #                     BusV1.05 = c(936.08496, 939.080385, 942.79886, 947.85705, 960.6315, 998.95476, 1014.12942, 1025.28495, 1034.2711), 
  #                     BusV1.075 = c(958.88576, 961.881085, 965.59966, 970.65785, 983.4322, 1021.75556, 1036.93022, 1048.08575, 1057.0719), 
  #                     BusV1.1 = c(981.68646, 984.681885, 988.40036, 993.45855, 1006.233, 1044.55626, 1059.73092, 1070.88645, 1079.8726)) 
  #    
  #    
  #    #df$CosPhi <- factor(df$CosPhi, levels = c(-0.8, -0.85, -0.9, -0.95, 1, 0.95, 0.9, 0.85, 0.8))
  #    
  #    custom_x_order <- c(-0.8, -0.85, -0.9, -0.95, 1, 0.95, 0.9, 0.85, 0.8)
  #    custom_x_positions <- seq(1, length(custom_x_order), by = 1)  # Even spacing
  #    
  #    # Define a function to map any CosPhi value to a proportional position
  #    cosphi_to_position <- function(cosphi) {
  #      approx(custom_x_order, custom_x_positions, xout = cosphi)$y
  #    }
  #    
  #    # Map each CosPhi to its proportional position
  #    df$CosPhiPosition <- sapply(df$CosPhi, cosphi_to_position)
  #    
  #    df_long <- df %>%
  #      pivot_longer(
  #        cols = starts_with("BusV"),         # All voltage columns
  #        names_to = "BusVoltage",
  #        values_to = "Voltage"
  #      )
  #    
  #    # Create the base plot
  #    plot <- ggplot(df_long, aes(x = CosPhiPosition, y = Voltage, color = BusVoltage, group = BusVoltage)) +
  #      geom_line() +
  #      geom_point() +
  #      theme_bw() +
  #      labs(
  #        title = "Bus Voltage vs. Power Factor (CosPhi)",
  #        x = "CosPhi",
  #        y = "Voltage (V)"
  #      ) +
  #      scale_x_continuous(
  #        breaks = custom_x_positions,
  #        labels = as.character(custom_x_order),
  #        expand = c(0, 0)
  #      ) +
  #      theme(
  #        plot.title = element_text(size = 16, face = "bold", hjust = 0.5, color = "darkblue"),
  #        axis.title.x = element_text(size = 14, face = "bold"),
  #        axis.title.y = element_text(size = 14, face = "bold"),
  #        axis.text.x = element_text(size = 12, angle = 45, hjust = 1, color = "gray20"),
  #        axis.text.y = element_text(size = 12, color = "gray20")
  #      )
  #    # Add a vertical line if a CosPhi value has been selected
  #    # Handle the clicked CosPhi value
  #    if (!is.null(clicked_cosphi_4400UD_MV_US())) {
  #      clicked_value <- clicked_cosphi_4400UD_MV_US()
  #      cat("Clicked CosPhi (numeric):", clicked_value, "\n")
  #      
  #      # Calculate the proportional position of the clicked value
  #      clicked_position <- cosphi_to_position(clicked_value)
  #      cat("Proportional position on x-axis:", clicked_position, "\n")
  #      
  #      if (!is.na(clicked_position)) {
  #        # Add vertical line at the proportional position
  #        plot <- plot + geom_vline(xintercept = clicked_position, linetype = "dashed", color = "red")
  #      } else {
  #        cat("Clicked CosPhi value not found in custom order.\n")
  #      }
  #    }
  #    
  #    # Convert the plot to a Plotly object
  #    ggplotly(plot)
  #  })
  
  #-----------------------------------------------------------------------------
  
  # SG3150UD-MV-US------------------------------------------------------------
  PQ_sg3150ud_mv_us <- callModule(module = PQ_Server, id = 'pq_sg3150UD_MV_US') 
  
  # Specific Function to compute bus voltage (bv)
  compute_bv_sg3150ud_mv_us <- function(cosphi, gridV) {
    if (is.null(cosphi)) return(NA)
    if (gridV == 1) {
      if (-0.85 < cosphi & cosphi <= -0.8) return(875)
      if (-0.9 < cosphi & cosphi <= -0.85) return(875)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.9) return(875)
      if (0.95 < cosphi & cosphi <= 1) return(15.5776 * cosphi + 889.7987)
      if (0.9 < cosphi & cosphi <= 0.95) return(-326.2552 * cosphi + 1214.5399)
      if (0.85 < cosphi & cosphi <= 0.9) return(-239.8435 * cosphi + 1136.7694)
      if (0.8 < cosphi & cosphi <= 0.85) return(-193.2023 * cosphi + 1097.1244)
    }else if(gridV == 0.95){
      if (-0.85 < cosphi & cosphi <= -0.8) return(875)
      if (-0.9 < cosphi & cosphi <= -0.85) return(875)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.9) return(875)
      if (0.95 < cosphi & cosphi <= 1) return(875)
      if (0.9 < cosphi & cosphi <= 0.95) return(-69.8050 * cosphi + 941.3148)
      if (0.85 < cosphi & cosphi <= 0.9) return(-239.8435 * cosphi + 1094.3494)
      if (0.8 < cosphi & cosphi <= 0.85) return(-193.2023 * cosphi + 1054.7044)
    }else if(gridV == 0.9){
      if (-0.85 < cosphi & cosphi <= -0.8) return(875)
      if (-0.9 < cosphi & cosphi <= -0.85) return(875)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(915)
      if (-1 < cosphi & cosphi <= -0.9) return(875)
      if (0.95 < cosphi & cosphi <= 1) return(875)
      if (0.9 < cosphi & cosphi <= 0.95) return(875)
      if (0.85 < cosphi & cosphi <= 0.9) return(875)
      if (0.8 < cosphi & cosphi <= 0.85) return(875)
    }else if(gridV == 1.05){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-64.4008*cosphi + 827.9119)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-79.9478*cosphi + 814.6969)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 851.7509)
      if (-1 < cosphi & cosphi <= -0.9) return(-108.7517 * cosphi + 788.7734)
      if (0.95 < cosphi & cosphi <= 1) return(28.9105 * cosphi + 919.5525)
      if (0.9 < cosphi & cosphi <= 0.95) return(-326.2552 * cosphi + 1256.959)
      if (0.85 < cosphi & cosphi <= 0.9) return(-239.8435 * cosphi + 1179.189)
      if (0.8 < cosphi & cosphi <= 0.85) return(-193.2023 * cosphi + 1139.544)
    }else if(gridV == 1.075){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-64.4008*cosphi + 849.1219)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-79.9478*cosphi + 835.9069)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 874.5517)
      if (-1 < cosphi & cosphi <= -0.9) return(-108.7517 * cosphi + 809.9834)
      if (0.95 < cosphi & cosphi <= 1) return(28.9105 * cosphi + 940.7625)
      if (0.9 < cosphi & cosphi <= 0.95) return(-326.2552 * cosphi + 1278.1699)
      if (0.85 < cosphi & cosphi <= 0.9) return(-239.8435 * cosphi + 1200.3994)
      if (0.8 < cosphi & cosphi <= 0.85) return(-193.2023 * cosphi + 1160.7544)
    }else if(gridV == 1.1){
      if (-0.85 < cosphi & cosphi <= -0.8) return(-64.4008*cosphi + 870.3319)
      if (-0.9 < cosphi & cosphi <= -0.85) return(-79.9478*cosphi + 857.1169)
      #if (-0.95 < cosphi & cosphi <= -0.9) return(-101.1644*cosphi + 897.3524)
      if (-1 < cosphi & cosphi <= -0.9) return(-108.7517 * cosphi + 831.1934)
      if (0.95 < cosphi & cosphi <= 1) return(28.9105 * cosphi + 961.9725)
      if (0.9 < cosphi & cosphi <= 0.95) return(-326.2552 * cosphi + 1299.3799)
      if (0.85 < cosphi & cosphi <= 0.9) return(-239.8435 * cosphi + 1221.6094)
      if (0.8 < cosphi & cosphi <= 0.85) return(-193.2023 * cosphi + 1181.9644)
    }
  }
  
  observeEvent(event_data("plotly_click", source = "A"), {
    ed <- event_data("plotly_click", source = "A")
    req(ed)
    p <- ed$y
    q <- ed$x
    cosphi <- p / sqrt(p^2 + q^2)
    clicked_cosphi(round(cosphi, 4))
    clicked_bv(compute_bv_sg3150ud_mv_us(cosphi, PQ_sg3150ud_mv_us()$gridV_pu))
  })
  
  # Specific random points function  
  random_points_sg3150ud_mv_us <- reactive({
    df_sg3150ud_mv_us <- PQ_calc_func_SG3150UD_MV_US(PQ_sg3150ud_mv_us()$temp, 
                                                     PQ_sg3150ud_mv_us()$pf, 
                                                     PQ_sg3150ud_mv_us()$gridV_pu,
                                                     PQ_sg3150ud_mv_us()$dc_voltage,
                                                     rated_power=3150,
                                                     PQ_sg3150ud_mv_us()$ap_derate_pct) 
    
    p_min_sg3150ud_mv_us <- df_sg3150ud_mv_us[df_sg3150ud_mv_us$q == min(df_sg3150ud_mv_us$q), ] %>% pull(p)
    p_max_sg3150ud_mv_us <- df_sg3150ud_mv_us[df_sg3150ud_mv_us$q == max(df_sg3150ud_mv_us$q), ] %>% pull(p)
    p0_sg3150ud_mv_us<- df_sg3150ud_mv_us[df_sg3150ud_mv_us$q == 0, ] %>% pull(p)
    cos_theta_value_sg3150ud_mv_us <- p_max_sg3150ud_mv_us/sqrt((max(df_sg3150ud_mv_us$q)^2 + p_max_sg3150ud_mv_us^2))
    
    sector_polygon_sg3150ud_mv_us <- data.frame(
      x = c(0, min(df_sg3150ud_mv_us$q), df_sg3150ud_mv_us$q, max(df_sg3150ud_mv_us$q), 0),      # Starting at (0, 0), then following the curve, and back to (0, 0)
      y = c(0, p_min_sg3150ud_mv_us, df_sg3150ud_mv_us$p, p_max_sg3150ud_mv_us, 0)           # Y values for the curve, and back to 0
    )
    
    # Generate 5000 points inside the sector polygon
    random_points_sg3150ud_mv_us <- generate_points_in_polygon(20000, sector_polygon_sg3150ud_mv_us)
    random_points_sg3150ud_mv_us$cosphi <- with(random_points_sg3150ud_mv_us, ifelse(x < 0, -1 , 1) * y / sqrt(x^2 + y^2))
    random_points_sg3150ud_mv_us$bv <- sapply(random_points_sg3150ud_mv_us$cosphi, function(cosphi) compute_bv_sg3150ud_mv_us(cosphi, PQ_sg3150ud_mv_us()$gridV_pu))
    random_points_sg3150ud_mv_us <- random_points_sg3150ud_mv_us %>%
      mutate(text = ifelse(
        x > 0,
        paste0(round(y, 1), " kW + j ", round(x, 1), " kVAr\n",
               "DC Voltage Required ~ ", round(bv, 1), " V\n",
               "Pf = cosΦ = ", round(cosphi,2)),
        paste0(round(y, 1),  " kW ", "- j ", round(abs(x),1), " kVAr\n",
               "DC Voltage Required ~ ", round(bv, 1), " V\n",
               "Pf = cosΦ = ", round(cosphi,2))
      ))
    
    return(random_points_sg3150ud_mv_us)
  })
  output$pq_plot_3150UD_MV_US <- renderPlotly({
    
    df <- PQ_calc_func_SG3150UD_MV_US(PQ_sg3150ud_mv_us()$temp, 
                                      PQ_sg3150ud_mv_us()$pf, 
                                      PQ_sg3150ud_mv_us()$gridV_pu,
                                      PQ_sg3150ud_mv_us()$dc_voltage,
                                      rated_power=3150,
                                      PQ_sg3150ud_mv_us()$ap_derate_pct) 
    
    p_min <- df[df$q == min(df$q), ] %>% pull(p)
    p_max <- df[df$q == max(df$q), ] %>% pull(p)
    p0<- df[df$q == 0, ] %>% pull(p)
    cos_theta_value <- p_max/sqrt((max(df$q)^2 + p_max^2))
    
    plt <- ggplot(df, aes(x = q, y = p)) + 
      geom_line() + 
      theme_bw() +
      scale_y_continuous(breaks = seq(0, max(df$p, na.rm = TRUE), by = 200), 
                         limits = c(-0.05 * max(df$p), max(df$p, na.rm = TRUE))) +
      geom_segment(aes(x = 0, y = 0, xend = min(q), yend = p_min), colour = "red") + 
      geom_segment(aes(x = 0, y = 0, xend = max(q), yend = p_max), colour = "red") +
      geom_segment(aes(x = min(q), y = p_min, xend = max(q), yend = p_max), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = min(q), y = p_min, xend = min(q), yend = 0), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = max(q), y = p_max, xend = max(q), yend = 0), colour = "black", linetype = "dotted") +
      geom_segment(aes(x = 0, y = 0, xend = 0, yend = p0), colour = "black", linetype = "dotted") +
      #annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.5, 
      #label = bquote("cos" * theta * "=" ~ .(cos_theta_value) * " degrees"), hjust = 0)
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.2, 
               label = "0.8<cosФ<1", hjust = 0) +
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * -0.05, 
               label = "This PQ curve only serves the situation under the 2000m altitude", hjust = 0) +
      geom_point(
        data = random_points_sg3150ud_mv_us(), 
        aes(x = x, y = y, text = text),
        color = "transparent"
      ) + labs(
        x = "Reactive Power Q (kVAr)",
        y = "Active Power P (kW)"
      ) 
    
    # Display the plot
    
    ggplotly(plt, tooltip = "text", source = 'A') %>%
      layout(
        clickmode = 'event+select',   # Enable click events
        dragmode = 'select',          # Allow selecting areas on the plot
        hovermode = 'closest'         # Ensure hover works on points
      ) %>%
      htmlwidgets::onRender("
function(el, x) {
  let traceWithPoints = el.data.findIndex(trace => trace.mode === 'markers');
  let traceWithCurve = el.data.findIndex(trace => trace.mode === 'lines');
  if (traceWithPoints === -1 || traceWithCurve === -1) return;

  let pointColors = Array(el.data[traceWithPoints].x.length).fill('rgba(0,0,0,0)');

  el.on('plotly_click', function(event) {
    let pointIndex = event.points[0].pointIndex;
    let clickedX = event.points[0].x;
    let clickedY = event.points[0].y;

    // Update point color
    pointColors.fill('rgba(0,0,0,0)');
    pointColors[pointIndex] = 'orange';
    Plotly.restyle(el, { 'marker.color': [pointColors] }, [traceWithPoints]);

    // Remove existing line
    let lineIndex = el.data.findIndex(t => t.name === 'clicked-line');
    if (lineIndex !== -1) Plotly.deleteTraces(el, lineIndex);

    // Compute angle of clicked point
    let clickedAngle = Math.atan2(clickedY, clickedX);

    // Find closest point on curve with matching angle
    let curveX = el.data[traceWithCurve].x;
    let curveY = el.data[traceWithCurve].y;

    let closest = { x: 0, y: 0, angleDiff: Infinity };
    for (let i = 0; i < curveX.length; i++) {
      let angle = Math.atan2(curveY[i], curveX[i]);
      let diff = Math.abs(clickedAngle - angle);
      if (diff < closest.angleDiff) {
        closest = { x: curveX[i], y: curveY[i], angleDiff: diff };
      }
    }

    // Add a new trace from origin to the edge of the curve
    let lineTrace = {
      x: [0, closest.x],
      y: [0, closest.y],
      mode: 'lines',
      name: 'clicked-line',
      line: {
        color: 'blue',
        width: 2,
        dash: 'dot'
      },
      hoverinfo: 'skip',
      showlegend: false
    };

    Plotly.addTraces(el, lineTrace);
  });
}
")%>% layout(
  margin = list(b = 80),  # increase bottom margin
  annotations = list(
    list(
      x = 0, y = -0.12,
      text = "<- Leading",
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "left", yanchor = "top",
      font = list(size = 15)
    ),
    list(
      x = 1, y = -0.12,
      text = "Lagging ->",
      xref = "paper", yref = "paper",
      showarrow = FALSE,
      xanchor = "right", yanchor = "top",
      font = list(size = 15)
    )
  )
)
    
  })
  
  #clicked_cosphi_3150UD_MV_US <- reactiveVal(NULL)
  
  # #output$pq_clickinfo_3150UD_MV_US <- renderPrint({
  #   event_data <- event_data("plotly_click")
  #   if (is.null(event_data)) {
  #     "Click anywhere in the plot area to see P/Q values."
  #   } else {
  #     cosphi <- event_data$y/sqrt((event_data$y^2 + event_data$x^2))
  #     clicked_cosphi_3150UD_MV_US(cosphi)
  #     
  #     if(PQ_sg3150ud_mv_us()$gridV_pu == 1) {
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- 875
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- 875
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- 875
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 15.5776*cosphi + 889.7987
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- -326.2552*cosphi + 1214.5399
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- -239.8435*cosphi + 1136.7694
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- -193.2023*cosphi + 1097.1244
  #       }
  #     }else if(PQ_sg3150ud_mv_us()$gridV_pu == 0.95){
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- 875
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- 875
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- 875
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 875
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- -69.8050*cosphi + 941.3148
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- -239.8435*cosphi + 1094.3494
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- -193.2023*cosphi + 1054.7044
  #       }
  #     }else if(PQ_sg3150ud_mv_us()$gridV_pu == 0.9){
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- 875
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- 875
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- 875
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 875
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- 875
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- 875
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- 875
  #       }
  #     }else if(PQ_sg3150ud_mv_us()$gridV_pu == 1.05){
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- -64.4008*cosphi + 827.9119
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- -79.9478*cosphi + 814.6969
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- -108.7517*cosphi + 788.7734
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 28.9105*cosphi + 919.5525
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- -326.2552*cosphi + 1256.9599
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- -239.8435*cosphi + 1179.1894
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- -193.2023*cosphi + 1139.5444
  #       }
  #     }else if(PQ_sg3150ud_mv_us()$gridV_pu == 1.075){
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- -64.4008*cosphi + 849.1219
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- -79.9478*cosphi + 835.9069
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- -108.7517*cosphi + 809.9834
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 28.9105*cosphi + 940.7625
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- -326.2552*cosphi + 1278.1699
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- -239.8435*cosphi + 1200.3994
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- -193.2023*cosphi + 1160.7544
  #       }
  #     }else if(PQ_sg3150ud_mv_us()$gridV_pu == 1.1){
  #       if (-0.85 < cosphi & cosphi < -0.8){
  #         bv <- -64.4008*cosphi + 870.3319
  #       }else if (-0.9 < cosphi & cosphi < -0.85){
  #         bv <- -79.9478*cosphi + 857.1169
  #       }else if (-1 < cosphi & cosphi < -0.9){
  #         bv <- -108.7517*cosphi + 831.1934
  #       }else if (0.95 < cosphi & cosphi < 1){
  #         bv <- 28.9105*cosphi + 961.9725
  #       }else if (0.9 < cosphi & cosphi <0.95){
  #         bv <- -326.2552*cosphi + 1299.3799
  #       }else if(0.85 < cosphi & cosphi< 0.9){
  #         bv <- -239.8435*cosphi + 1221.6094
  #       }else if(0.8 < cosphi & cosphi< 0.85){
  #         bv <- -193.2023*cosphi + 1181.9644
  #       }
  #     }else {
  #       bv <- "Your selected grid voltage is not within the 6 scenarios shown here"
  #     }
  #     cat(
  #       "You clicked on the plot!\n",
  #       "Here are the values:\n",
  #       paste("P-value (y):", event_data$y), "\n",
  #       paste("Q-value (x):", event_data$x), "\n",
  #       paste("CosPhi:", cosphi), "\n",
  #       paste("Bus Voltage value (V):", bv), "\n",
  #       "Thank you for interacting!"
  #     )
  #     
  #   }
  # })
  
  # #output$bp_plot_3150UD_MV_US <- renderPlotly({
  #   
  #   df <- data.frame(CosPhi = c(-0.8, -0.85, -0.9, 1, 0.95, 0.9, 0.85, 0.8), 
  #                    BusV1 = c(875, 875, 875, 905.3763, 904.59746, 920.91025, 932.902445, 942.56256), 
  #                    BusV0.95 = c(875, 875, 875, 875, 875, 878.49025, 890.482445, 900.14256), 
  #                    BusV0.9 = c(875, 875, 875, 875, 875, 875, 875, 875), 
  #                    BusV1.05 = c(879.43254, 882.65253, 886.64993, 948.465, 947.01656, 963.32985, 975.3222045, 984.98216), 
  #                    BusV1.075 = c(900.64254, 903.86253, 907.85993, 969.673, 968.22746, 984.54025, 996.532445, 1006.19256), 
  #                    BusV1.1 = c(921.85254, 925.07253, 929.06993, 990.883, 989.43746, 1005.75025, 1017.74244, 1027.40256)) 
  #   
  #   custom_x_order <- c(-0.8, -0.85, -0.9, 1, 0.95, 0.9, 0.85, 0.8)
  #   custom_x_positions <- seq(1, length(custom_x_order), by = 1)  # Even spacing
  #   
  #   # Define a function to map any CosPhi value to a proportional position
  #   cosphi_to_position <- function(cosphi) {
  #     approx(custom_x_order, custom_x_positions, xout = cosphi)$y
  #   }
  #   
  #   # Map each CosPhi to its proportional position
  #   df$CosPhiPosition <- sapply(df$CosPhi, cosphi_to_position)
  #   
  #   df_long <- df %>%
  #     pivot_longer(
  #       cols = starts_with("BusV"),         # All voltage columns
  #       names_to = "BusVoltage",
  #       values_to = "Voltage"
  #     )
  #   
  #   plot<- ggplot(df_long, aes(x = CosPhiPosition, y = Voltage, color = BusVoltage, group = BusVoltage)) +
  #     geom_line() +
  #     geom_point() +
  #     theme_bw() +
  #     labs(
  #       title = "Bus Voltage vs. Power Factor (CosPhi)",
  #       x = "CosPhi",
  #       y = "Voltage (V)"
  #     )+
  #     scale_x_continuous(
  #       breaks = custom_x_positions,
  #       labels = as.character(custom_x_order),
  #       expand = c(0, 0)
  #     ) +
  #     theme(
  #       # Title customization
  #       plot.title = element_text(size = 16, face = "bold", hjust = 0.5, color = "darkblue"),  # Centered title
  #       
  #       # Axis title customization
  #       axis.title.x = element_text(size = 14, face = "bold", hjust = 0.5, color = "black"),
  #       axis.title.y = element_text(size = 14, face = "bold", hjust = 0.5, color = "black"),
  #       
  #       # Axis text (tick labels) customization
  #       axis.text.x = element_text(size = 12, angle = 45, hjust = 1, vjust = 1, color = "gray20"),
  #       axis.text.y = element_text(size = 12, color = "gray20")
  #     )
  #   # Add a vertical line if a CosPhi value has been selected
  #   # Handle the clicked CosPhi value
  #   if (!is.null(clicked_cosphi_3150UD_MV_US())) {
  #     clicked_value <- clicked_cosphi_3150UD_MV_US()
  #     cat("Clicked CosPhi (numeric):", clicked_value, "\n")
  #     
  #     # Calculate the proportional position of the clicked value
  #     clicked_position <- cosphi_to_position(clicked_value)
  #     cat("Proportional position on x-axis:", clicked_position, "\n")
  #     
  #     if (!is.na(clicked_position)) {
  #       # Add vertical line at the proportional position
  #       plot <- plot + geom_vline(xintercept = clicked_position, linetype = "dashed", color = "red")
  #     } else {
  #       cat("Clicked CosPhi value not found in custom order.\n")
  #     }
  #   }
  #   ggplotly(plot)
  # })
  #-----------------------------------------------------------------------------
  
  # SG3600UD-MV
  PQ_sg3600ud_mv <- callModule(module = PQ_Server, id = 'pq_sg3600UD_MV') 
  output$pq_plot_3600UD_MV <- renderPlotly({
    
    df <- PQ_calc_func_SG3600UD_MV(PQ_sg3600ud_mv()$temp, 
                                   PQ_sg3600ud_mv()$pf, 
                                   PQ_sg3600ud_mv()$gridV_pu,
                                   PQ_sg3600ud_mv()$dc_voltage,
                                   rated_power=3600,
                                   PQ_sg3600ud_mv()$ap_derate_pct) 
    
    p_min <- df[df$q == min(df$q), ] %>% pull(p)
    p_max <- df[df$q == max(df$q), ] %>% pull(p)
    p0<- df[df$q == 0, ] %>% pull(p)
    cos_theta_value <- p_max/sqrt((max(df$q)^2 + p_max^2))
    
    plt <- ggplot(df, aes(x = q, y = p)) + 
      geom_line() + 
      theme_bw() +
      scale_y_continuous(breaks = seq(0, max(df$p, na.rm = TRUE), by = 200), 
                         limits = c(0, max(df$p, na.rm = TRUE))) +
      geom_segment(aes(x = 0, y = 0, xend = min(q), yend = p_min), colour = "red" ) + 
      geom_segment(aes(x = 0, y = 0, xend = max(q), yend = p_max), colour = "red") +
      geom_segment(aes(x = min(q), y = p_min, xend = max(q), yend = p_max), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = min(q), y = p_min, xend = min(q), yend = 0), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = max(q), y = p_max, xend = max(q), yend = 0), colour = "black", linetype = "dotted") +
      geom_segment(aes(x = 0, y = 0, xend = 0, yend = p0), colour = "black", linetype = "dotted") +
      #annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.5, 
      #label = bquote("cos" * theta * "=" ~ .(cos_theta_value) * " degrees"), hjust = 0)
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.2, 
               label = paste0("cos(θ) =", round(cos_theta_value, 2)), hjust = 0) +
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.05, 
               label = "This PQ curve only serves the situation under the 2000m altitude", hjust = 0)
    # Display the plot
    
    ggplotly(plt)
    
    
  })
  #_-------------------------------------------------------------------------
  
  # SG3425UD-MV
  PQ_sg3425ud_mv <- callModule(module = PQ_Server, id = 'pq_sg3425UD_MV') 
  output$pq_plot_3425UD_MV <- renderPlotly({
    
    df <- PQ_calc_func_SG3425UD_MV(PQ_sg3425ud_mv()$temp, 
                                   PQ_sg3425ud_mv()$pf, 
                                   PQ_sg3425ud_mv()$gridV_pu,
                                   PQ_sg3425ud_mv()$dc_voltage,
                                   rated_power=3425,
                                   PQ_sg3425ud_mv()$ap_derate_pct) 
    
    p_min <- df[df$q == min(df$q), ] %>% pull(p)
    p_max <- df[df$q == max(df$q), ] %>% pull(p)
    p0<- df[df$q == 0, ] %>% pull(p)
    cos_theta_value <- p_max/sqrt((max(df$q)^2 + p_max^2))
    
    plt <- ggplot(df, aes(x = q, y = p)) + 
      geom_line() + 
      theme_bw() +
      scale_y_continuous(breaks = seq(0, max(df$p, na.rm = TRUE), by = 200), 
                         limits = c(0, max(df$p, na.rm = TRUE))) +
      geom_segment(aes(x = 0, y = 0, xend = min(q), yend = p_min), colour = "red" ) + 
      geom_segment(aes(x = 0, y = 0, xend = max(q), yend = p_max), colour = "red") +
      geom_segment(aes(x = min(q), y = p_min, xend = max(q), yend = p_max), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = min(q), y = p_min, xend = min(q), yend = 0), colour = "black", linetype = "dotted")+
      geom_segment(aes(x = max(q), y = p_max, xend = max(q), yend = 0), colour = "black", linetype = "dotted") +
      geom_segment(aes(x = 0, y = 0, xend = 0, yend = p0), colour = "black", linetype = "dotted") +
      #annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.5, 
      #label = bquote("cos" * theta * "=" ~ .(cos_theta_value) * " degrees"), hjust = 0)
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.2, 
               label = paste0("cos(θ) =", round(cos_theta_value, 2)), hjust = 0) +
      annotate("text", x = 1, y = max(df$p, na.rm = TRUE) * 0.05, 
               label = "This PQ curve only serves the situation under the 2000m altitude", hjust = 0)
    # Display the plot
    
    ggplotly(plt)
    
    
  })
}
#--------------------------------------------------------------------------------