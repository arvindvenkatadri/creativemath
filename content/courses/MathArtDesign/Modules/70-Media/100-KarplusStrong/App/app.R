library(shiny)
library(tidyverse)
library(tuneR)
library(base64enc)

# ---------- Karplus-Strong function ----------
karplus_strong <- function(freq, decay, lp_mix, duration = 1.5, sample_rate = 44100) {
  N <- round(sample_rate / freq)
  total_samples <- round(duration * sample_rate)

  delay_line <- numeric(N)
  output <- numeric(total_samples)

  noise_left <- round(sample_rate * 0.005) # 5 ms noise burst
  write_index <- 1

  for (i in seq_len(total_samples)) {
    # 1. Excitation
    if (noise_left > 0) {
      excitation <- runif(1, -1, 1)
      noise_left <- noise_left - 1
    } else {
      excitation <- 0
    }

    # 2. Read two neighboring samples
    s0 <- delay_line[write_index]
    s1 <- delay_line[(write_index %% N) + 1]

    # 3. Low-pass filter
    filtered <- s0 * (1 - lp_mix) + s1 * lp_mix

    # 4. Feedback with loss
    new_sample <- excitation + decay * filtered

    # 5. Write back
    delay_line[write_index] <- new_sample

    # 6. Output
    output[i] <- new_sample * 0.45

    write_index <- (write_index %% N) + 1
  }

  list(
    delay_line = delay_line,
    output = output,
    N = N,
    freq = freq,
    sample_rate = sample_rate
  )
}

# ---------- UI ----------
ui <- fluidPage(
  titlePanel("Karplus-Strong — Pedagogical Explorer"),
  sidebarLayout(
    sidebarPanel(
      sliderInput("freq", "Frequency (Hz)",
        min = 80, max = 800, value = 220, step = 1
      ),
      sliderInput("decay", "Decay (feedback)",
        min = 0.98, max = 0.9995, value = 0.995, step = 0.0005
      ),
      sliderInput("lp_mix", "Low-pass mix",
        min = 0, max = 1, value = 0.5, step = 0.01
      ),
      sliderInput("duration", "Duration (seconds)",
        min = 0.5, max = 3, value = 1.5, step = 0.1
      ),
      uiOutput("audio_player"),
      hr(),
      helpText("Blue = delay line (tiled). Orange = output waveform."),
      helpText("Use the audio controls above to play the sound.")
    ),
    mainPanel(
      plotOutput("delay_plot", height = "250px"),
      plotOutput("output_plot", height = "250px"),
      verbatimTextOutput("info")
    )
  )
)

# ---------- Server ----------
server <- function(input, output, session) {
  result <- reactive({
    karplus_strong(
      freq = input$freq,
      decay = input$decay,
      lp_mix = input$lp_mix,
      duration = input$duration
    )
  })

  output$delay_plot <- renderPlot({
    res <- result()
    samples_to_draw <- 800
    tiled <- tibble(
      i = seq_len(samples_to_draw),
      value = res$delay_line[((seq_len(samples_to_draw) - 1) %% res$N) + 1]
    )

    ggplot(tiled, aes(i, value)) +
      geom_line(color = "#46BEFF", linewidth = 0.6) +
      labs(
        title = "Delay line (tiled to match output time scale)",
        x = "sample", y = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(size = 12))
  })

  output$output_plot <- renderPlot({
    res <- result()
    n_show <- min(2000, length(res$output))
    output_df <- tibble(
      time = seq_len(n_show) / res$sample_rate,
      value = tail(res$output, n_show)
    )

    ggplot(output_df, aes(time, value)) +
      geom_line(color = "#FFA03C", linewidth = 0.6) +
      labs(
        title = "Output waveform (what you hear)",
        x = "time (s)", y = NULL
      ) +
      theme_minimal(base_size = 13) +
      theme(plot.title = element_text(size = 12))
  })

  output$info <- renderText({
    res <- result()
    sprintf("N = %d samples    %.1f Hz", res$N, res$freq)
  })

  # Browser audio player with correct 16-bit scaling
  output$audio_player <- renderUI({
    req(result())
    res <- result()

    # Normalize and scale to 16-bit integer range
    samples <- res$output
    max_abs <- max(abs(samples), 1e-8)
    samples <- samples / max_abs
    samples_int <- as.integer(round(samples * 32767))

    wav <- tuneR::Wave(samples_int, samp.rate = res$sample_rate, bit = 16)
    tmp <- tempfile(fileext = ".wav")
    tuneR::writeWave(wav, tmp)

    b64 <- base64enc::base64encode(tmp)
    unlink(tmp)

    tags$div(
      tags$audio(
        controls = "controls",
        preload = "auto",
        src = paste0("data:audio/wav;base64,", b64)
      ),
      tags$p(
        style = "font-size: 0.85em; color: #555; margin-top: 4px;",
        "Click the play button on the player above."
      )
    )
  })
}

shinyApp(ui, server)
