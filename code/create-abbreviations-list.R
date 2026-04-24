# library -----------------------------------------------------------------

library(tidyverse)

# extract -----------------------------------------------------------------

pattern <- "\\w+ \\w+ \\w+ \\([:upper:]+\\)"

extract_abbreviations <- function(file_path, pattern) {
  content <- readLines(file_path, warn = FALSE)
  abbreviations <- str_extract_all(content, pattern)
  abbreviations <- unlist(abbreviations)
  abbreviations <- abbreviations[!is.na(abbreviations)]
  abbreviations <- unique(abbreviations)
  return(abbreviations)
}

quarto_dir <- here::here("chapters/")
quarto_files <- list.files(quarto_dir, pattern = "\\.qmd$", full.names = TRUE)
quarto_files <- quarto_files[!str_detect(quarto_files, "abbreviation|references.qmd")]

all_abbreviations <- unique(unlist(map(quarto_files, ~extract_abbreviations(., pattern))))

abb <- str_extract(all_abbreviations, "\\(.*\\)")
abb <- str_remove_all(abb, "\\(|\\)")
full <- str_remove(all_abbreviations, " \\(.*")

tab_abbs <- tibble(abb, full) |>
  distinct() |>
  arrange(abb)

save(tab_abbs, file = "data/tab_abbs.RData")

# write to quarto ---------------------------------------------------------

output_file <- here::here("chapters/abbreviations.qmd")

write_lines("# List of Abbreviations {.unnumbered}\n\n", output_file)

write_lines("```{r makeabbtable}\nload(here::here('data/tab_abbs.RData'))\nkableExtra::kable(tab_abbs)\n```",
            output_file, append = TRUE)
