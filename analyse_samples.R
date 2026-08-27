

library(tidyverse)
library(vampr) # Seb's vampr wrapper devtools::install_github("sebsilas/vampr")
library(melsim) # devtools::install_github("sebsilas/melsim")

samples <- tibble(
  audio_path = list.files(
    "Samples",
    pattern = "\\.wav$",
    full.names = TRUE
  ) |>
    normalizePath()
) |>
  mutate(
    audio_file = basename(audio_path),

    onsets = map(audio_path, function(f) {
      tryCatch(
        vampr::onset_detection(shQuote(f)),
        error = function(err) {
          logging::logerror("Error: %s", err)
          NULL
        }
      )
    })
  )


samples2 <- samples |>
  rowwise() |>

  mutate(

    melsim_obj = list ( melsim::melody_factory$new(mel_data = onsets |> dplyr::select(onset) |> mutate(pitch = 60),
                                           mel_meta = list(name = audio_file )) )

  ) |>
  ungroup()

melsim_objs <- samples2$melsim_obj

sim_matrix <- melsim::melsim(melsim_objs, sim_measures = c("dtw", "rhytfuzz"))


sim_matrix_df <- sim_matrix$as_tibble() |>
  filter(melody1 != melody2)


options(scipen = 999) # I don't like scientific notation

sim_matrix_df |>
  dplyr::select(sim_dtw, sim_rhytfuzz) |>
  pivot_longer(
    everything(),
    names_to = "metric",
    values_to = "similarity"
  ) |>
  group_by(metric) |>
  mutate(
    range_label = sprintf(
      "Range: %.2f–%.2f",
      min(similarity, na.rm = TRUE),
      max(similarity, na.rm = TRUE)
    )
  ) |>
  ggplot(aes(x = similarity)) +
  geom_histogram(bins = 30) +
  geom_text(
    aes(
      x = Inf,
      y = Inf,
      label = range_label
    ),
    hjust = 1.1,
    vjust = 1.5,
    size = 4
  ) +
  facet_wrap(~ metric, scales = "free_x") +
  labs(
    x = "Similarity",
    y = "Count"
  ) +
  theme_minimal()
