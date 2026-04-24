# data --------------------------------------------------------------------

load(here::here("data/acts_data_rich.RData"))
load(here::here("data/proposal_lbs.RData"))

proposals <- proposal_lbs |>
  filter(str_detect(proposal, "PC|DC"))

# download functions ------------------------------------------------------

try_GET <- function(x, headers, ...) {
  tryCatch(
    httr::GET(url = x,
              headers),
    error = function(e) conditionMessage(e),
    warning = function(w) conditionMessage(w)
  )
}

download_multidocs <- function(url, filepath, language = "en", format = "pdf"){

  if (format == "pdf"){

    ext = ".pdf"
    mode = "wb"
    accepted_formats = 'application/pdf, application/pdf;type=pdf1x, application/pdf;type=pdfa1a, application/pdf;type=pdfx, application/pdf;type=pdfa1b'

  }

  else if (format == "html"){

    ext = ".html"
    mode = "w"
    accepted_formats = 'text/html, text/html;type=simplified, text/plain, application/xhtml+xml, application/xhtml+xml;type=simplified'

  }

  response <- try_GET(url,
                      headers = httr::add_headers('Accept-Language' = language,
                                                  'Content-Language' = language,
                                                  'Accept' = accepted_formats)
                      )

  if (httr::status_code(response)==200){

    download.file(url = response$url, destfile = filepath, mode = mode, quiet = TRUE)

  }

  else if (format == "pdf" & httr::status_code(response)==300){

    links <- response |>
      httr::content(as = "text") |>
      xml2::read_html() |>
      rvest::html_node("body") |>
      rvest::html_nodes("a") |>
      rvest::html_attrs() |>
      unlist()

    # enforce DOC_1, DOC_2, ... ordering
    if (all(stringr::str_detect(links, "DOC_[:digit:]"))){
      links <- links[order(as.integer(stringr::str_extract(links, "(?<=DOC_)[:digit:]+")))]
    }

    for (q in 1:length(links)){

      response <- try_GET(links[q],
                          headers = httr::add_headers('Accept-Language' = language,
                                                      'Content-Language' = language,
                                                      'Accept' = accepted_formats)
      )

      if (httr::status_code(response)==200){

        download.file(response$url,
                      paste("tempxx8923zz",q,ext,sep=""),
                      quiet = TRUE,
                      mode = mode)

      } else {print("No document.")}

    }

    pdftools::pdf_combine(input = list.files(here::here(), pattern="tempxx8923zz", full.names=TRUE),
                          output = filepath)

    file.remove(list.files(here::here(), pattern="tempxx8923zz"))

  }

  else if (format == "html" & httr::status_code(response)==300){

    url = paste(
      str_c("https://eur-lex.europa.eu/legal-content/",str_to_upper(language),"/TXT/HTML/?uri=CELEX:"),
      stringr::str_extract(url,"[:digit:]{4}.*") |>
        stringr::str_replace_all("%28","\\(") |>
        stringr::str_replace_all("%29","\\)") |>
        stringr::str_replace_all("%2F","\\/"),
      sep = ""
    )

    download.file(url,
                  filepath, quiet = TRUE)

  }

  else {print("No document.")}

}

download_multidocs_safe <- possibly(download_multidocs,
                                    otherwise = "error")

# set download variables --------------------------------------------------

url_html = "https://eur-lex.europa.eu/legal-content/EN/TXT/HTML/?uri=CELEX:"
url_pdf = "https://eur-lex.europa.eu/legal-content/EN/TXT/PDF/?uri=CELEX:"
url_eurlex = "http://publications.europa.eu/resource/celex/"

folder_fulltext <- paste(here::here(), "/data/text/fulltext", sep = "")
folder_title <- paste(here::here(), "/data/text/title", sep = "")
folder_preamble <- paste(here::here(), "/data/text/preamble", sep = "")

# create urls and file paths ----------------------------------------------

celexs <- sort(
  unique(
    c(acts_data_rich$celex[!is.na(acts_data_rich$celex)],
      unlist(stringr::str_split(acts_data_rich$proposals[!is.na(acts_data_rich$proposals)],"~~~")),
      proposals$proposal
      )
    )
  )

# sanitize filenames
files <- stringr::str_replace_all(celexs, "\\<|\\>|\\:|\\\"|\\/|\\\\|\\||\\?|\\*", "~")

celex_files <- tibble::tibble(celex = celexs, file = files) |>
  dplyr::arrange(dplyr::desc(celex))

# url/file tuple helpers --------------------------------------------------

convert_urls_files <- function(celex_files, text_type = "fulltext", format = "html", language = "EN"){

  urls_paths <- celex_files |>
    dplyr::mutate(
      text_type = text_type,
      format = format,
      language = language,
      filename = paste(file,"_",language,".",format, sep = "")
    ) |>
    dplyr::mutate(
      url = paste(url_html, celex, sep = ""),
      url = stringr::str_replace(url, "HTML", stringr::str_to_upper(format)),
      url = stringr::str_replace(url, "EN", language)
    )

  return(urls_paths)

}

update_downloaded <- function(folder_fulltext, celex_files){

  downloaded_l <- stringr::str_split(list.files(folder_fulltext), "_|\\.")
  downloaded_tbl <- dplyr::tibble(file = unlist(purrr::map(downloaded_l, 1)),
                                  language = unlist(purrr::map(downloaded_l, 2)),
                                  format = unlist(purrr::map(downloaded_l, 3))) |>
    tidyr::pivot_wider(id_cols = file,
                       names_from = "format",
                       values_from = "language")

  celex_files_downloads <- dplyr::left_join(celex_files, downloaded_tbl)

  return(celex_files_downloads)
}

# download texts in English -----------------------------------------------

celex_files_downloads <- update_downloaded(folder_fulltext, celex_files)

missing_htmls <- dplyr::filter(celex_files_downloads, is.na(html))
missing_pdfs <- dplyr::filter(celex_files_downloads, is.na(pdf))

urls_paths <- missing_htmls |>
  dplyr::mutate(url = paste(url_eurlex,
                            stringr::str_replace_all(celex, "\\(","%28") |>
                              stringr::str_replace_all("\\)","%29") |>
                              stringr::str_replace_all("\\/","%2F"),
                            sep = ""),
                filepath = paste(folder_fulltext, "/", file, "_EN", ".html", sep = ""))

purrr::walk2(
  urls_paths$url,
  urls_paths$filepath,
  ~download_multidocs_safe(.x, .y, language = "en", format = "html")
)

urls_paths <- missing_pdfs |>
  dplyr::mutate(url = paste(url_eurlex,
                            stringr::str_replace_all(celex, "\\(","%28") |>
                              stringr::str_replace_all("\\)","%29") |>
                              stringr::str_replace_all("\\/","%2F"),
                            sep = ""),
                filepath = paste(folder_fulltext, "/", file, "_EN", ".pdf", sep = ""))

purrr::walk2(
  urls_paths$url,
  urls_paths$filepath,
  ~download_multidocs_safe(.x, .y, language = "en", format = "pdf")
)

# fallback: FR for missing ------------------------------------------------

celex_files_downloads <- update_downloaded(folder_fulltext, celex_files)

missing_htmls <- dplyr::filter(celex_files_downloads, is.na(html))
missing_pdfs <- dplyr::filter(celex_files_downloads, is.na(pdf))

urls_paths <- missing_htmls |>
  dplyr::mutate(url = paste(url_eurlex,
                            stringr::str_replace_all(celex, "\\(","%28") |>
                              stringr::str_replace_all("\\)","%29") |>
                              stringr::str_replace_all("\\/","%2F"),
                            sep = ""),
                filepath = paste(folder_fulltext, "/", file, "_FR", ".html", sep = ""))

purrr::walk2(
  urls_paths$url,
  urls_paths$filepath,
  ~download_multidocs_safe(.x, .y, language = "fr", format = "html")
)

urls_paths <- missing_pdfs |>
  dplyr::mutate(url = paste(url_eurlex,
                            stringr::str_replace_all(celex, "\\(","%28") |>
                              stringr::str_replace_all("\\)","%29") |>
                              stringr::str_replace_all("\\/","%2F"),
                            sep = ""),
                filepath = paste(folder_fulltext, "/", file, "_FR", ".pdf", sep = ""))

purrr::walk2(
  urls_paths$url,
  urls_paths$filepath,
  ~download_multidocs_safe(.x, .y, language = "fr", format = "pdf")
)
