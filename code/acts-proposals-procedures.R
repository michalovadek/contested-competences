# data --------------------------------------------------------------------

load(here::here("data/proposals.RData"))
load(here::here("data/acts_data_rich.RData"))

# change proposals in acts based on new proposal data ---------------------

reverse_props <- proposals |>
  filter(is.na(withdrawn)) |> 
  separate_longer_delim(celex_adopted, delim = ";") |> 
  filter(!is.na(celex_adopted)) |> 
  summarise(
    proposals = str_c(id_euprop, collapse = "~~~"),
    year_proposal = doc_year[which.min(doc_year)],
    date_proposal = date_doc[which.min(date_doc)],
    p_lbs = str_c(unique(unlist(str_split(lbs, pattern = "~~~"))), collapse = "~~~"),
    p_lbs_standard = str_c(unique(unlist(str_split(lbs_standard, pattern = "~~~"))), collapse = "~~~"),
    p_lbs_nosuffix = str_c(unique(unlist(str_split(lbs_nosuffix, pattern = "~~~"))), collapse = "~~~"),
    p_lbs_lisbon = str_c(unique(unlist(str_split(lbs_lisbon, pattern = "~~~"))), collapse = "~~~"),
    p_rule_council = str_c(unique(rule_council), collapse = "~~~"),
    p_rule_ep = str_c(unique(rule_ep), collapse = "~~~"),
    .by = "celex_adopted"
  ) |> 
  rename(celex = celex_adopted)

reverse_props <- reverse_props |>
  mutate(p_rule_council = case_when(
    str_detect(p_rule_council, "~~~") & str_detect(p_rule_council, "unanimity") ~ "unanimity",
    str_detect(p_rule_council, "~~~") & str_detect(p_rule_council, "vote") ~ "vote",
    T ~ p_rule_council
  )) |> 
  mutate(p_rule_ep = case_when(
    str_detect(p_rule_ep, "~~~") & str_detect(p_rule_ep, "codecision") ~ "codecision",
    str_detect(p_rule_ep, "~~~") & str_detect(p_rule_ep, "cooperation") ~ "cooperation",
    str_detect(p_rule_ep, "~~~") & str_detect(p_rule_ep, "consult") ~ "consult",
    str_detect(p_rule_ep, "~~~") & str_detect(p_rule_ep, "none") ~ "none",
    T ~ p_rule_ep
  ))

acts_data_rich <- acts_data_rich |>
  select(-proposals,-date_proposal) |>
  left_join(reverse_props)

# heuristic: if EP is COD or SYN, Council is vote
acts_data_rich <- acts_data_rich |>
  mutate(
    rule_council = ifelse(rule_ep %in% c("codecision","cooperation") & rule_council %in% c("none","unknown"),
                          "vote",
                          rule_council),
    p_rule_council = ifelse(p_rule_ep %in% c("codecision","cooperation") & p_rule_council %in% c("none","unknown"),
                            "vote",
                            p_rule_council)
  )

# legal basis deletion ----------------------------------------------------

# deleted LB signals dispute
acts_data_rich <- acts_data_rich |>
  mutate(lb_deleted = case_when(
    str_detect(lbs_standard, "\\b1(19|20)[:digit:]{2}[EM]\\b") &
      str_detect(p_lbs_standard, "1(19|20)[:digit:]{2}[EM]") &
      !str_detect(p_lbs_standard, "\\b1(19|20)[:digit:]{2}[EM]\\b") &
      !str_detect(lbs_standard, "PRO|TTP|CNV") ~ 1L,
    T ~ 0L
  ))

# if deleted LB, proc is unanimity-none
acts_data_rich <- acts_data_rich |>
  mutate(rule_ep = case_when(
    lb_deleted == 1L & rule_ep == "unknown" ~ "none",
    T ~ rule_ep
  )) |> 
  mutate(rule_council = case_when(
    lb_deleted == 1L & rule_council == "unknown" ~ "unanimity",
    T ~ rule_council
  ))

# code procedures by actor preference -------------------------------------

acts_data_rich <- acts_data_rich |>
  mutate(procedure = str_c(rule_ep, "-", rule_council),
         p_procedure = str_c(p_rule_ep, "-", p_rule_council))

acts_data_rich <- acts_data_rich |>
  left_join(proc_rank_theory) |>
  left_join(proc_rank_theory |> rename_with(.fn = ~str_c("p_",.)))

# differences between act-prop --------------------------------------------

keep_treaty_lbs <- function(x){

  if (any(is.null(x), is_empty(x), is.na(x))){
    return(NA_character_)
  }

  x_split <- x |>
    str_split("~~~") |>
    unlist() |>
    unique()

  x_split <- x_split[str_detect(x_split, "^1[12]")]
  x_split <- x_split[!str_detect(x_split, "11957E149|11992E189[ABC]|1(1997|2002)E25[012]|12008E29[34]")]
  x_split <- x_split[!str_detect(x_split, "TTE|PRO")]
  x_split <- str_remove_all(x_split, "PT.*")

  if (any(is.null(x_split), is_empty(x_split), is.na(x_split), x_split == "")){
    return(NA_character_)
  }

  x_pasted <- str_c(sort(unique(x_split)), collapse = "~~~")

  return(x_pasted)

}

acts_data_rich <- acts_data_rich |>
  rowwise() |>
  mutate(lbs_treaty = keep_treaty_lbs(lbs_standard),
         p_lbs_treaty = keep_treaty_lbs(p_lbs_standard),
         .after = lbs_lisbon) |>
  ungroup()

acts_data_rich <- acts_data_rich |>
  mutate(change_lb = as.integer(lbs_treaty != p_lbs_treaty & lbs_lisbon != p_lbs_lisbon))

acts_data_rich <- acts_data_rich |>
  mutate(change_proc = as.integer(procedure != p_procedure),
         change_proc = ifelse(str_detect(procedure, "unknown") | str_detect(p_procedure, "unknown"),
                              NA,
                              change_proc))

acts_data_rich <- acts_data_rich |>
  mutate(dif_rank_com = proc_rank_com - p_proc_rank_com,
         dif_rank_ep = proc_rank_ep - p_proc_rank_ep,
         dif_rank_council = proc_rank_council - p_proc_rank_council)

acts_data_rich$days_to_adopt <- as.integer(as.Date(acts_data_rich$date_doc) - as.Date(acts_data_rich$date_proposal))

save(acts_data_rich, file = "data/acts_data_rich.RData")
