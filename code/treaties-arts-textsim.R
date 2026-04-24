# library -----------------------------------------------------------------

library(tidyverse)
library(quanteda)
library(quanteda.textstats)
library(kableExtra)

# data --------------------------------------------------------------------

rawdat <- readxl::read_excel(here::here("data/manual/treaties-arts.xlsx")) |>
  filter(treaty %in% c("Amsterdam", "ECSC", "Euratom", "Lisbon",
                       "Maastricht", "Merger", "Nice", "Rome", "SEA"))

# SEA inherits Rome text for articles not present in SEA
sea_rome <- rawdat |>
  filter(treaty %in% c("Rome")) |>
  group_by(celex) |>
  summarise(text = str_c(content, collapse = "\n\n")) |>
  left_join(rawdat |> filter(treaty == "SEA") |> group_by(celex) |>
              summarise(text2 = str_c(content, collapse = "\n\n"))
            ) |>
  mutate(text = ifelse(is.na(text2), text, text2)) |>
  mutate(celex_treaty = str_c(celex, "SEA", sep = "_")) |>
  select(celex_treaty, text)

sea <- rawdat |>
  filter(treaty %in% c("SEA")) |>
  group_by(celex) |>
  summarise(text = str_c(content, collapse = "\n\n")) |>
  mutate(celex_treaty = str_c(celex, "SEA", sep = "_")) |>
  select(celex_treaty, text) |>
  filter(!celex_treaty %in% sea_rome$celex_treaty) |>
  bind_rows(sea_rome)

arts_texts <- rawdat |>
  filter(!treaty %in% c("SEA")) |>
  mutate(celex_treaty = str_c(celex, treaty, sep = "_")) |>
  group_by(celex_treaty) |>
  distinct(celex_treaty, content) |>
  summarise(text = str_flatten(content, collapse = "\n\n", na.rm = T)) |>
  bind_rows(sea) |>
  arrange(celex_treaty)

arts_dfm <- arts_texts |>
  quanteda::corpus(docid_field = "celex_treaty", text_field = "text") |>
  quanteda::tokens(remove_numbers = TRUE,
                   remove_punct = TRUE) |>
  quanteda::dfm(tolower = TRUE)

# similarity --------------------------------------------------------------

treaty_arts_sim <- function(celex_regex = NULL, subset = TRUE,
                            method = "ejaccard", margin = "documents"){

  stopifnot(is.character(celex_regex))

  # subset = TRUE restricts vocabulary to words in the selected texts
  if (subset == TRUE){

    out <- quanteda.textstats::textstat_simil(
      arts_dfm[str_detect(unique(rownames(arts_dfm)), celex_regex),] |> dfm_trim(min_termfreq = 1),
      margin = margin,
      method = method
    )

  }

  else {

    out <- quanteda.textstats::textstat_simil(
      arts_dfm[str_detect(unique(rownames(arts_dfm)), celex_regex),],
      margin = margin,
      method = method
    )

  }

  return(out)

}

# table builders ----------------------------------------------------------

make_treaty_sim_tab <- function(celex_regex = NULL, celex_label = NULL,
                                method = "ejaccard", round = 2L,
                                start = c("Rome", "SEA"),
                                policy = NA,
                                subset = TRUE, margin = "documents"){

  sim_mat <- treaty_arts_sim(celex_regex, method = method,
                             subset = subset, margin = margin) |>
    round(round)

  tab <- tibble(
    Article = celex_treaty_labeller(celex_label),
    Rome = NA,
    SEA = NA,
    Maastricht = NA,
    Amsterdam = NA,
    Nice = NA,
    Lisbon = NA
  )

  for (i in 2:nrow(sim_mat)){

    if (start == "Paris"){
      tab[1,i] <- sim_mat[i-1,i]
    }

    if (start == "Rome"){
      tab[1,i+1] <- sim_mat[i-1,i]
    }

    else if (start == "SEA"){
      if (i <= nrow(sim_mat)){
        tab[1,i+2] <- sim_mat[i-1,i]
      }
    }

    else if (start == "Maastricht"){
      if (i <= nrow(sim_mat)){
        tab[1,i+3] <- sim_mat[i-1,i]
      }
    }

    else if (start == "Amsterdam"){
      if (i <= nrow(sim_mat)){
        tab[1,i+4] <- sim_mat[i-1,i]
      }
    }

    else if (start == "Nice"){
      if (i <= nrow(sim_mat)){
        tab[1,i+5] <- sim_mat[i-1,i]
      }
    }

    else if (start == "Lisbon"){
      if (i <= nrow(sim_mat)){
        tab[1,i+6] <- sim_mat[i-1,i]
      }
    }

  }

  tab <- mutate(tab, Policy = policy, .before = 1)

  return(tab)

}

style_treaty_sim_tab <- function(tab){

  tab |>
    format_nums_df(decimals = 2, perc = FALSE) |>
    mutate(across(.cols = everything(), .fns = ~ifelse(is.na(.) | . == "NA", " ", .))) |>
    kable(align = "c")

}
