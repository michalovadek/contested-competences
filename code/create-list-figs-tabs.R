# extract from rendered docx ----------------------------------------------

docx_obj <- officer::read_docx(list.files(here::here("_book/"), full.names = T))
docx_raw <- officer::docx_summary(docx_obj, preserve = TRUE)

list_figures <- docx_raw |>
  tibble::as_tibble() |>
  dplyr::mutate(text = stringr::str_squish(text)) |>
  dplyr::filter(stringr::str_detect(text, "Figure [:digit:]\\.[:digit:]+\\:")) |>
  dplyr::select(text) |>
  tidyr::separate_wider_delim(text, delim = ": ", names = c("fig","caption")) |>
  dplyr::mutate(page = "zz")

list_tables <- docx_raw |>
  tibble::as_tibble() |>
  dplyr::mutate(text = stringr::str_squish(text)) |>
  dplyr::filter(stringr::str_detect(text, "Table [:digit:]\\.[:digit:]+\\:")) |>
  dplyr::select(text) |>
  tidyr::separate_wider_delim(text, delim = ": ", names = c("tab","caption")) |>
  dplyr::mutate(page = "zz")

save(list_figures, list_tables, file = "data/list_figs_tabs.RData")

# link to figure labels ---------------------------------------------------

extract_fig <- function(qmd){
  
  file <- readLines(qmd)
  
  label <- stringr::str_extract_all(file, "(?<=label: )(fig)-.*") |> 
    unlist() |> 
    stringr::str_squish()
  
  if (length(label) < 1) {label <- "NA"}
  
  return(
    tibble::tibble(chapter = stringr::str_extract(qmd, "(?<=\\/)[:lower:]+(?=\\.qmd)"),
                   label = label,
                   no = 1:length(label))
  )
  
}

labs <- map(
  list.files("chapters/", pattern = ".qmd", full.names = T),
  extract_fig
) |> 
  bind_rows() |> 
  filter(label != "NA")

labs <- labs |> 
  mutate(
    chapter_no = case_when(
      chapter == "introduction" ~ 1,
      chapter == "institutions" ~ 2,
      chapter == "patterns" ~ 3,
      chapter == "market" ~ 4,
      chapter == "trade" ~ 5,
      chapter == "agriculture" ~ 6,
      chapter == "reservoir" ~ 7,
      chapter == "disputes" ~ 8,
      chapter == "coalitions" ~ 9,
      chapter == "conclusion" ~ 10,
      T ~ NA
    )
  )

labs <- labs |>
  mutate(no = ifelse(chapter_no == 5 & no > 3, no+1, no)) |>
  mutate(written = stringr::str_c("Figure ", chapter_no, ".", no))

file.copy(from = "chapters/figures/",
          to = here::here(),
          recursive = T)

file.rename(
  from = stringr::str_c("figures/", labs$label, "-1.png"),
  to = stringr::str_c("figures/", labs$written, ".png")
)

file.copy(
  from = "veto_right_decision_tree.PNG",
  to = "figures/Figure 5.4.png"
)
