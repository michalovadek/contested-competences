# globals -----------------------------------------------------------------

source("code/globals.R")

# data --------------------------------------------------------------------

load(here::here("data/acts_data_rich.RData"))

source(here::here("code/treaties-equivalence.R"))

# standardize legal bases -------------------------------------------------

standardize_lb <- function(doc_lb, before = 3){

  stopifnot("lbs" %in% colnames(doc_lb))

  # collapse minor treaty changes into one celex
  doc_lb <- doc_lb |>
    mutate(lbs_standard = case_when(str_detect(lbs, "1201[:digit:](?=[E|M])") ~ str_replace(lbs, "1201[:digit:](?=[E|M])","12008"),
                                    str_detect(lbs, "12006(?=[E|M])") ~ str_replace(lbs, "12006(?=[E|M])","12002"),
                                    str_detect(lbs, "1201[:digit:](?=[A])") ~ str_replace(lbs, "1201[:digit:](?=[A])","11957"),
                                    T ~ lbs),
           .before = before)

  doc_lb <- doc_lb |>
    mutate(lbs_standard = str_to_upper(lbs_standard))

  return(doc_lb)

}

correct_para <- function(legalbase){

  if (is.na(legalbase)){
    return(legalbase)
  }

  if (!str_detect(legalbase, "-")){
    return(legalbase)
  }

  else {

    lb_match <- treaty_arts |>
      filter(str_detect(celex, str_remove(legalbase, "-.*")))

    has_P = any(!is.na(lb_match$paragraph))
    has_L = any(!is.na(lb_match$line))

    # if no P but L, the Ps should be Ls
    if (!has_P & has_L){
      out = str_replace(legalbase, "-P", "-L")
    }
    # if P but no L, the Ls should be Ps
    else if (has_P & !has_L){
      out = str_replace(legalbase, "-L", "-P")
    }
    else {
      out = legalbase
    }

  }

  return(out)

}

acts_data_rich_lbs <- acts_data_rich |>
  separate_rows(lbs, sep = "~~~") |>
  standardize_lb(before = 3)

acts_data_rich_lbs <- acts_data_rich_lbs |>
  rowwise() |>
  mutate(lbs_standard = correct_para(lbs_standard)) |>
  ungroup() |>
  mutate(lbs_standard = str_replace(lbs_standard, "(?<=-.{2,10})FR(?=[:digit:])", "F"))

# check Treaty LB year against adoption date
acts_data_rich_lbs <- acts_data_rich_lbs |>
  mutate(lbs_standard = case_when(
    str_detect(lbs_standard, "11957E") & (as.Date(date_doc) > as.Date("1993-11-06")) ~ str_replace(lbs_standard, "11957E", "11992E"),
    str_detect(lbs_standard, "11997E") & (as.Date(date_doc) > as.Date("2003-02-06")) ~ str_replace(lbs_standard, "11997E", "12002E"),
    T ~ lbs_standard
  ))

acts_data_rich_lbs <- acts_data_rich_lbs |>
  mutate(lbs_standard = case_when(
    str_detect(lbs_standard, "E300-P2F1") ~ str_replace(lbs_standard, "P2F1", "P2L1F1"),
    T ~ lbs_standard
  ))

# convert legal bases to T(F)EU numbering via equivalence chain
acts_data_rich_lbs <- acts_data_rich_lbs |>
  mutate(lbs_nosuffix = str_remove(lbs_standard, "-.*"), .before = 4) |>
  left_join(equi_table |> drop_na() |> distinct(Lisbon, celex),
            by = c("lbs_nosuffix"="celex")) |>
  relocate(lbs_lisbon = Lisbon, .after = lbs_nosuffix) |>
  mutate(lbs_lisbon = ifelse(is.na(lbs_lisbon) & str_detect(lbs_nosuffix, "^12008[E|M]"), lbs_nosuffix, lbs_lisbon))

lbs_only <- acts_data_rich_lbs |>
  group_by(celex) |>
  reframe(lbs = paste(sort(unique(lbs)), collapse = "~~~"),
          lbs_standard = paste(sort(unique(lbs_standard)), collapse = "~~~"),
          lbs_nosuffix = paste(sort(unique(lbs_nosuffix)), collapse = "~~~"),
          lbs_lisbon = paste(sort(unique(lbs_lisbon)), collapse = "~~~")) |>
  ungroup() |>
  mutate(across(where(is.character), ~na_if(., "")))

acts_data_rich <- acts_data_rich |>
  select(-lbs) |>
  left_join(lbs_only) |>
  arrange(celex)

save(acts_data_rich, file = here::here("data/acts_data_rich.RData"))
