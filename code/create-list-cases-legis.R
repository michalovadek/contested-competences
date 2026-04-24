# extract cases and legislation from rendered docx -----------------------

docx_obj <- officer::read_docx(list.files(here::here("_book/"), full.names = T))
docx_raw <- officer::docx_summary(docx_obj, preserve = TRUE)
footnotes <- tibble::tibble(text = xml2::xml_text(xml2::xml_find_all(docx_obj$footnotes$get(), "*")))

list_cases <- docx_raw |>
  tibble::as_tibble() |> 
  dplyr::bind_rows(footnotes) |> 
  dplyr::mutate(text = stringr::str_squish(text)) |> 
  dplyr::filter(stringr::str_detect(text, "[Cc]ase [CTF]?-?[:digit:]+|ECLI|[Oo]pinion [:digit:]+")) |> 
  dplyr::transmute(case = stringr::str_extract_all(text, "[Cc]ase [CTF]?-?[:digit:]+\\/[:digit:]+|ECLI\\:EU\\:[CTF]\\:[:digit:]+\\:[:digit:]+|[Oo]pinion [:digit:]+\\/[:digit:]+"),
                   page = "zz") |> 
  tidyr::unnest(case) |> 
  dplyr::mutate(case = stringr::str_replace_all(case, "case", "Case"),
                case = stringr::str_replace_all(case, "opinion", "Opinion")) |> 
  dplyr::distinct(case, .keep_all = T) |> 
  dplyr::mutate(year = stringr::str_extract(case, "(?<=\\/)[:digit:]{2}|(?<=\\:)[:digit:]{4}"),
                year = ifelse(stringr::str_sub(year, 1, 1) > 3, 
                              paste("19", year, sep = ""),
                              paste("20", year, sep = ""))) |> 
  dplyr::arrange(year, case) |> 
  dplyr::select(-year)

list_legis <- docx_raw |>
  tibble::as_tibble() |> 
  dplyr::bind_rows(footnotes) |> 
  dplyr::mutate(text = stringr::str_squish(text)) |> 
  dplyr::filter(stringr::str_detect(text, "([Dd]irective|[Dd]ecision|[Rr]egulation|[Rr]ecommendation) (\\((EU|EC|EEC)\\))? ?[:digit:]+")) |> 
  dplyr::transmute(case = stringr::str_extract_all(text, "([Dd]irective|[Dd]ecision|[Rr]egulation|[Rr]ecommendation) .{5,30}"),
                   page = "zz") |> 
  tidyr::unnest(case) |> 
  dplyr::mutate(case = stringr::str_replace_all(case, "directive", "Directive"),
                case = stringr::str_replace_all(case, "recommendation", "Recommendation"),
                case = stringr::str_replace_all(case, "decision", "Decision"),
                case = stringr::str_replace_all(case, "regulation", "Regulation")) |> 
  dplyr::distinct(case, .keep_all = T) |> 
  dplyr::arrange(case) |> 
  dplyr::rename(legislation = case)

save(list_cases, list_legis, file = "data/list_cases_legis.RData")
