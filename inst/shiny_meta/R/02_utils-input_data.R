# Utility functions for handling input dataframes and aligning them to JSON schema

generate_desc_template <- function(df_rxsmeta){
  site_species_counts <- df_rxsmeta |>
    dplyr::group_by(site_label, species_code) |>
    dplyr::summarise(n = dplyr::n_distinct(tree_label), .groups = "drop") |>
    dplyr::mutate(n_species = glue::glue("{n} {species_code} tree{ifelse(n>1,'s','')}")) |>
    dplyr::group_by(site_label) |>
    dplyr::summarise(species_counts = and_collapse(n_species)) |>
    glue::glue_data("{species_counts} collected at site {site_label}") |>
    and_collapse(oxford_comma = TRUE)

  desc <- glue::glue("
  This dataset contains data from {site_species_counts}, 
  covering the period from YYYY to YYYY [ADD INFO].

  [ADD INFO on site locations, characteristics].
  
  Study purpose: [ADD INFO on research questions and goals]
  
  Study design: [ADD INFO on sampling design, methods, etc.]
  ")
  desc
}

