# CTSVA - Clinical Trial Sample Size Estimator
# This application calculates sample size based on three common endpoint types:
# Continuous, Binary (Proportions), and Time-to-Event (Survival).

# Load necessary Shiny and statistical libraries
library(shiny)
library(pwr) # Core package for power and sample size calculations
library(dplyr) # For better data handling
library(ggplot2) # New: Required for generating the Power Curve plots

# --- UI (User Interface) Definition ---
ui <- fluidPage(
  
  # Set up custom look using Tailwind CSS principles
  tags$head(
    tags$style(HTML("
      @import url('https://fonts.com/css2?family=Inter:wght@400;600;700&display=swap');
      body {
        background-color: #f3f4f6;
        font-family: 'Inter', sans-serif;
      }
      .panel-title {
        font-size: 1.5rem;
        font-weight: 700;
        color: #1f2937;
        margin-bottom: 1rem;
        border-bottom: 2px solid #e5e7eb;
        padding-bottom: 0.5rem;
      }
      .well {
        background-color: #ffffff;
        border-radius: 0.75rem;
        box-shadow: 0 4px 6px -1px rgba(0, 0, 0, 0.1), 0 2px 4px -2px rgba(0, 0, 0, 0.1);
        padding: 2rem;
      }
      .result-box {
        background-color: #ecfdf5;
        border-left: 5px solid #059669;
        padding: 1rem;
        margin-top: 1.5rem;
        border-radius: 0.5rem;
        font-size: 1.25rem;
        font-weight: 600;
        color: #047857;
      }
      .input-label {
        font-weight: 600;
        color: #374151;
      }
    "))
  ),
  
  titlePanel(
    div(
      class = "text-center text-3xl font-bold p-6 text-gray-800",
      "Clinical Trial Sample Size Estimator"
    )
  ),
  
  hr(),
  
  # Global MathJax dependency loading
  withMathJax( 
    sidebarLayout(
      
      # Left Sidebar: Input Controls
      sidebarPanel(
        class = "well",
        width = 4,
        h3("Study Design Inputs", class = "panel-title"),
        
        # Model Selector
        selectInput("model_choice", 
                    label = "Select Endpoint Type:", # Simple string label
                    choices = c("Continuous Outcomes (T-Test)" = "continuous",
                                "Binary Outcomes (Proportions)" = "binary",
                                "Time-to-Event (Log-Rank)" = "survival")),
        
        hr(),
        
        h4("Statistical Assumptions"),
        
        # Alpha and Power Inputs
        numericInput("alpha", 
                     label = withMathJax("Significance Level (Alpha, \\(\\alpha\\)):"),
                     value = 0.05, min = 0.001, max = 0.1),
        
        numericInput("power", 
                     label = withMathJax("Target Power (\\(1 - \\beta\\)):"),
                     value = 0.80, min = 0.70, max = 0.99),
        
        # Group Ratio (applicable to Continuous and Binary)
        numericInput("ratio", 
                     label = withMathJax("Group Size Ratio (\\(k = n_2 / n_1\\)):"),
                     value = 1, min = 0.1, max = 10),
        
        hr(),
        
        h4("Model-Specific Parameters"),
        
        # Dynamic UI for model-specific inputs
        uiOutput("dynamic_inputs")
        
      ),
      
      # Main Panel: Results and Justification
      mainPanel(
        class = "well",
        width = 8,
        
        h3(textOutput("model_output_title"), class = "panel-title"),
        
        # Main Result Box
        div(class = "result-box",
            htmlOutput("sample_size_output")
        ),
        
        hr(),
        
        h3("Input Summary and Formulas"),
        
        # Detailed Calculation Breakdown
        htmlOutput("calculation_justification"),
        
        hr(),
        
        h3("Power Curve Visualization", class = "panel-title"),
        
        # New plot output for the power curve
        plotOutput("power_curve_plot")
      )
    )
  ) # End of withMathJax
)

# --- Server Logic ---
server <- function(input, output) {
  
  # Reactive expression to dynamically generate input fields based on model choice
  output$dynamic_inputs <- renderUI({
    
    withMathJax({
      
      if (input$model_choice == "continuous") {
        list(
          numericInput("mean_control", 
                       label = withMathJax("Control Group Mean (\\(\\mu_1\\)):"), 
                       value = 10, min = 0),
          numericInput("mean_treatment", 
                       label = withMathJax("Treatment Group Mean (\\(\\mu_2\\)):"), 
                       value = 12, min = 0),
          numericInput("sd_pooled", 
                       label = withMathJax("Pooled Standard Deviation (\\(\\sigma\\)):"), 
                       value = 5, min = 0.1)
        )
      } else if (input$model_choice == "binary") {
        list(
          numericInput("prop_control", 
                       label = withMathJax("Control Group Proportion (\\(p_1\\)):"), 
                       value = 0.30, min = 0.01, max = 0.99),
          numericInput("prop_treatment", 
                       label = withMathJax("Treatment Group Proportion (\\(p_2\\)):"), 
                       value = 0.50, min = 0.01, max = 0.99)
        )
      } else if (input$model_choice == "survival") {
        list(
          numericInput("hr_target", 
                       label = withMathJax("Target Hazard Ratio (HR):"), 
                       value = 0.65, min = 0.01, max = 1.0),
          numericInput("prob_event", 
                       label = withMathJax("Proportion of Subjects with Event (\\(P_{\\text{events}}\\)):"), 
                       value = 0.70, min = 0.01, max = 1.0)
        )
      }
    })
  })
  
  # Reactive Title for the main output panel
  output$model_output_title <- renderText({
    if (input$model_choice == "continuous") {
      "Required Sample Size: Continuous Outcomes"
    } else if (input$model_choice == "binary") {
      "Required Sample Size: Binary Outcomes"
    } else {
      "Required Sample Size: Time-to-Event Outcomes"
    }
  })
  
  # --- CORE SAMPLE SIZE CALCULATION ---
  
  sample_size_result <- reactive({
    
    # 1. Basic Validation for all models
    req(input$alpha, input$power, input$ratio)
    
    # Ensure Power and Alpha are within valid ranges (and not NULL or 0)
    alpha <- as.numeric(input$alpha)
    power <- as.numeric(input$power)
    ratio <- as.numeric(input$ratio)
    
    # Calculate Z-scores for two-sided test
    Z_alpha <- qnorm(1 - alpha / 2)
    Z_beta <- qnorm(power)
    
    if (input$model_choice == "continuous") {
      
      # 2. Continuous Model Logic
      req(input$mean_control, input$mean_treatment, input$sd_pooled)
      
      mean1 <- as.numeric(input$mean_control)
      mean2 <- as.numeric(input$mean_treatment)
      sd <- as.numeric(input$sd_pooled)
      
      # Ensure SD is positive
      if (sd <= 0) return(list(n1 = NA, total = NA, effect_size = 0, warning = "Error: Pooled SD must be greater than zero."))
      
      # Calculate Cohen's d
      effect_size <- abs(mean1 - mean2) / sd
      
      # Use an iterative function to solve for n1 using pwr.t2n.test
      power_check_cont <- function(n1_val) {
        n2_val <- ceiling(n1_val * ratio)
        if (n1_val <= 0 || n2_val <= 0) return(0)
        pwr_calc <- pwr.t2n.test(n1 = n1_val, 
                                 n2 = n2_val, 
                                 d = effect_size, 
                                 sig.level = alpha, 
                                 alternative = "two.sided")
        return(pwr_calc$power)
      }
      
      n1_min <- 2 
      max_n_limit <- 10000 
      while (power_check_cont(n1_min) < power && n1_min < max_n_limit) {
        n1_min <- n1_min + 1
      }
      
      # Final sizes
      n1 <- n1_min
      n2 <- ceiling(n1 * ratio)
      total <- n1 + n2
      
      if (n1 >= max_n_limit) {
        return(list(n1 = NA, total = NA, warning = "Error: Sample size exceeds limit. Consider a larger effect size."))
      }
      
      return(list(n1 = n1, n2 = n2, total = total, effect_size = effect_size, type = "continuous"))
      
    } else if (input$model_choice == "binary") {
      
      # 3. Binary Model Logic
      req(input$prop_control, input$prop_treatment)
      
      p1 <- as.numeric(input$prop_control)
      p2 <- as.numeric(input$prop_treatment)
      
      # Ensure proportions are valid and not equal
      if (p1 == p2) return(list(n1 = NA, total = NA, warning = "Error: Proportions must be different to detect an effect."))
      
      # Calculate Cohen's h effect size
      h <- 2 * (asin(sqrt(p2)) - asin(sqrt(p1)))
      
      # Use an iterative function to solve for n1 using pwr.2p2n.test
      power_check_binary <- function(n1_val) {
        n2_val <- ceiling(n1_val * ratio)
        if (n1_val <= 0 || n2_val <= 0) return(0)
        pwr_calc <- pwr.2p2n.test(n1 = n1_val, 
                                  n2 = n2_val, 
                                  h = h, 
                                  sig.level = alpha, 
                                  alternative = "two.sided")
        return(pwr_calc$power)
      }
      
      n1_min <- 2 
      max_n_limit <- 10000 
      while (power_check_binary(n1_min) < power && n1_min < max_n_limit) {
        n1_min <- n1_min + 1
      }
      
      # Final sizes
      n1 <- n1_min
      n2 <- ceiling(n1 * ratio)
      total <- n1 + n2
      
      if (n1 >= max_n_limit) {
        return(list(n1 = NA, total = NA, warning = "Error: Sample size exceeds limit. Consider a larger effect size."))
      }
      
      return(list(n1 = n1, n2 = n2, total = total, effect_size = abs(h), type = "binary"))
      
    } else if (input$model_choice == "survival") {
      
      # 4. Survival Model Logic (Log-Rank Test)
      req(input$hr_target, input$prob_event)
      
      hr <- as.numeric(input$hr_target)
      prob_event <- as.numeric(input$prob_event)
      
      # HR must not be 1 (no effect)
      if (hr == 1) return(list(n_events = NA, total = NA, warning = "Error: Hazard Ratio must not be 1 (no treatment effect)."))
      
      # Formula for Required Number of Events (E)
      n_events <- ((Z_alpha + Z_beta)^2) / (log(hr)^2) * 4 # Standard formula factor of 4 is usually needed for 1:1 ratio
      
      # Total Sample Size (N) = E / P_events
      total_n <- n_events / prob_event
      
      # Distribute N across groups (using the ratio 'k' from the global inputs)
      n1 <- ceiling(total_n / (1 + ratio))
      n2 <- ceiling(n1 * ratio)
      total <- n1 + n2
      
      return(list(n1 = n1, n2 = n2, total = total, n_events = ceiling(n_events), type = "survival"))
    }
    return(NULL)
  })
  
  # --- Output Renderer ---
  
  output$sample_size_output <- renderUI({
    result <- sample_size_result()
    
    # Check for custom errors/warnings
    if (!is.null(result$warning)) {
      return(div(class = "text-red-600 font-bold", result$warning))
    }
    
    # Check if calculation returned valid numbers
    req(result$total)
    
    if (result$type == "survival") {
      
      # Survival Output
      div(
        paste0("Required Total Sample Size (N): ", result$total),
        tags$br(),
        paste0("Required Total Events (E): ", result$n_events),
        tags$br(),
        paste0("Group 1 Size: ", result$n1),
        tags$br(),
        paste0("Group 2 Size: ", result$n2)
      )
      
    } else {
      
      # Continuous and Binary Output
      div(
        paste0("Required Total Sample Size (N): ", result$total),
        tags$br(),
        paste0("Group 1 Size (Control): ", result$n1),
        tags$br(),
        paste0("Group 2 Size (Treatment): ", result$n2)
      )
      
    }
  })
  
  # --- Justification and Formula Output ---
  
  output$calculation_justification <- renderUI({
    result <- sample_size_result()
    
    # Stop rendering if no valid result
    req(result, !is.null(result$total))
    
    alpha <- as.numeric(input$alpha)
    power <- as.numeric(input$power)
    ratio <- as.numeric(input$ratio)
    
    base_justification <- paste0(
      "<p><strong>Target Significance (\\(\\alpha\\)):</strong> ", alpha, "</p>",
      "<p><strong>Target Power (\\(1 - \\beta\\)):</strong> ", power, "</p>",
      "<p><strong>Group Size Ratio (\\(k\\)):</strong> ", ratio, "</p>"
    )
    
    if (result$type == "continuous") {
      # Continuous justification
      mean1 <- as.numeric(input$mean_control)
      mean2 <- as.numeric(input$mean_treatment)
      sd <- as.numeric(input$sd_pooled)
      
      html_output <- paste0(
        "<h4>Continuous Outcomes (Two-Sample T-Test)</h4>",
        base_justification,
        "<p><strong>Control Mean (\\(\\mu_1\\)):</strong> ", mean1, "</p>",
        "<p><strong>Treatment Mean (\\(\\mu_2\\)):</strong> ", mean2, "</p>",
        "<p><strong>Pooled Standard Deviation (\\(\\sigma\\)):</strong> ", sd, "</p>",
        "<p><strong>Calculated Effect Size (Cohen's \\(d\\)):</strong> ", round(result$effect_size, 4), "</p>",
        "<h5>Formula Used (Based on Z-approximation):</h5>",
        "$$ n_1 \\approx \\frac{(Z_{1-\\alpha/2} + Z_{1-\\beta})^2 \\cdot (1 + 1/k)}{d^2} $$"
      )
      
    } else if (result$type == "binary") {
      # Binary justification
      p1 <- as.numeric(input$prop_control)
      p2 <- as.numeric(input$prop_treatment)
      
      html_output <- paste0(
        "<h4>Binary Outcomes (Two-Proportions Test)</h4>",
        base_justification,
        "<p><strong>Control Proportion (\\(p_1\\)):</strong> ", p1, "</p>",
        "<p><strong>Treatment Proportion (\\(p_2\\)):</strong> ", p2, "</p>",
        "<p><strong>Calculated Effect Size (Cohen's \\(h\\)):</strong> ", round(result$effect_size, 4), "</p>",
        "<h5>Formula Used (Based on Z-approximation):</h5>",
        "$$ n_1 \\approx \\frac{(Z_{1-\\alpha/2} + Z_{1-\\beta})^2 \\cdot (1 + 1/k)}{h^2} $$"
      )
      
    } else if (result$type == "survival") {
      # Survival justification
      hr <- as.numeric(input$hr_target)
      prob_event <- as.numeric(input$prob_event)
      
      # Formula for Required Events (E)
      formula_mathjax <- "$$ E \\approx \\frac{(Z_{1-\\alpha/2} + Z_{1-\\beta})^2 \\cdot 4}{(\\ln(\\text{HR}))^2} \\quad \\text{and} \\quad N = \\frac{E}{P_{\\text{events}}} $$"
      
      html_output <- paste0(
        "<h4>Time-to-Event Outcomes (Log-Rank Test)</h4>",
        base_justification,
        "<p><strong>Target Hazard Ratio (HR):</strong> ", hr, "</p>",
        "<p><strong>Proportion of Subjects with Event (\\(P_{\\text{events}}\\)):</strong> ", prob_event, "</p>",
        "<p><strong>Required Total Events (E):</strong> ", result$n_events, "</p>",
        "<h5>Formula Used:</h5>",
        formula_mathjax
      )
      
    } else {
      # Fallback
      html_output <- "<p>Select an endpoint type above to see the calculation details.</p>"
    }
    
    # Enable MathJax to render LaTeX formulas
    withMathJax(HTML(html_output))
  })
  
  
  # --- POWER CURVE PLOT ---
  output$power_curve_plot <- renderPlot({
    
    result <- sample_size_result()
    req(result)
    
    # 1. Setup common parameters
    alpha <- as.numeric(input$alpha)
    ratio <- as.numeric(input$ratio)
    
    # Define a range for total sample size (N) for the plot
    # Set max N to be 1.5x the calculated N, up to a sensible limit (e.g., 500 or 1000)
    max_n <- min(1000, max(50, result$total * 1.5)) 
    N_range <- seq(from = 10, to = max_n, by = 10)
    
    plot_data <- data.frame(N = N_range, Power = NA)
    
    # 2. Calculate Power based on Model
    if (result$type == "continuous") {
      # Continuous Model Plot
      req(input$mean_control, input$mean_treatment, input$sd_pooled)
      effect_size <- result$effect_size
      plot_title <- paste0("Power Curve for Continuous Outcomes (Cohen's d = ", round(effect_size, 3), ")")
      
      for (i in 1:length(N_range)) {
        N <- N_range[i]
        n1 <- floor(N / (1 + ratio))
        n2 <- N - n1
        
        # Check for minimum sample size required for the t-test
        if (n1 >= 2 & n2 >= 2) {
          pwr_calc <- pwr.t2n.test(n1 = n1, n2 = n2, d = effect_size, sig.level = alpha, alternative = "two.sided")
          plot_data$Power[i] <- pwr_calc$power
        }
      }
      
    } else if (result$type == "binary") {
      # Binary Model Plot
      req(input$prop_control, input$prop_treatment)
      effect_size <- result$effect_size # Cohen's h
      plot_title <- paste0("Power Curve for Binary Outcomes (Cohen's h = ", round(effect_size, 3), ")")
      
      for (i in 1:length(N_range)) {
        N <- N_range[i]
        n1 <- floor(N / (1 + ratio))
        n2 <- N - n1
        
        if (n1 >= 2 & n2 >= 2) {
          pwr_calc <- pwr.2p2n.test(n1 = n1, n2 = n2, h = effect_size, sig.level = alpha, alternative = "two.sided")
          plot_data$Power[i] <- pwr_calc$power
        }
      }
      
    } else if (result$type == "survival") {
      # Survival Model Plot (Log-Rank Test)
      req(input$hr_target, input$prob_event)
      hr <- as.numeric(input$hr_target)
      prob_event <- as.numeric(input$prob_event)
      plot_title <- paste0("Power Curve for Time-to-Event Outcomes (HR = ", hr, ")")
      
      Z_alpha <- qnorm(1 - alpha / 2)
      
      for (i in 1:length(N_range)) {
        N <- N_range[i]
        N_events <- N * prob_event
        
        if (N_events > 0) {
          # Standard approximation formula for log-rank test power:
          # Z_beta = [ |ln(HR)| * sqrt(N_events) ] / 2 - Z_alpha
          Z_beta <- (abs(log(hr)) * sqrt(N_events)) / 2 - Z_alpha
          plot_data$Power[i] <- pnorm(Z_beta)
        }
      }
    }
    
    # 3. Generate the Plot (using ggplot2)
    p <- ggplot(plot_data, aes(x = N, y = Power)) +
      geom_line(color = "#059669", linewidth = 1.5) +
      geom_point(color = "#047857", size = 2) +
      
      # Mark the target N and Power
      geom_hline(yintercept = input$power, linetype = "dashed", color = "gray50", alpha = 0.7) +
      geom_vline(xintercept = result$total, linetype = "dashed", color = "#dc2626", alpha = 0.7) +
      geom_point(aes(x = result$total, y = input$power), color = "#dc2626", size = 4) +
      
      # Aesthetics
      theme_minimal() +
      labs(
        title = plot_title,
        x = "Total Sample Size (N)",
        y = expression("Statistical Power (1 - " * beta * ")") # Use expression for LaTeX-like beta
      ) +
      scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.1)) +
      scale_x_continuous(breaks = scales::pretty_breaks(n = 10)) +
      theme(
        plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
        axis.title = element_text(size = 14, color = "#374151"),
        axis.text = element_text(size = 12),
        panel.grid.minor = element_blank()
      )
    
    # Render the plot
    print(p)
  })
}

# Run the application
shinyApp(ui = ui, server = server)