# seed --------------------------------------------------------------------

set.seed(65234)

# packages ----------------------------------------------------------------

library(tidyverse)
library(gt)
library(kableExtra)
library(ggside)
library(ggrepel)
library(gtsummary)
library(patchwork)

# options -----------------------------------------------------------------

options(tibble.print_min = 10,
        tibble.print_max = 10)

# knitr -------------------------------------------------------------------

knitr::opts_knit$set(root.dir = rprojroot::find_rstudio_root_file())

knitr::opts_chunk$set(fig.width = 9,
                      fig.height = 5,
                      fig.align = "center")

# current info ------------------------------------------------------------

now_date <- str_remove(format(Sys.Date(), "%d %B %Y"), "^0")
now_year <- as.integer(str_extract(now_date, "[:digit:]{4}"))

# format numbers for printing ---------------------------------------------

format_nums_df <- function(df, decimals = 2, perc = FALSE){

  if (perc == FALSE){

    out <- df |>
      mutate(across(.cols = where(is.numeric),
                    .fns = ~str_squish(formatC(., decimals, format = "f"))))

  }

  else if (perc == TRUE){

    out <- df |>
      mutate(across(.cols = where(is.numeric),
                    .fns = ~str_c(str_squish(formatC(.*100, decimals, format = "f")), " %")))

  }

  return(out)

}

# data --------------------------------------------------------------------

key_dates <- readxl::read_excel(here::here("data/manual/key-events-dates.xlsx")) |>
  mutate(year_event_rounded = lubridate::year(lubridate::round_date(as.Date(date_event), unit = "year")),
         .before = 2)

n_corrections <- readxl::read_excel(here::here("data/manual/missing-acts-data.xlsx"))

treaty_arts <- readxl::read_excel(here::here("data/manual/treaties-arts.xlsx")) |>
  mutate(across(everything(), ~na_if(str_squish(as.character(.)), "NA")))

# ggplot theme ------------------------------------------------------------

theme_custom <- function(size = 11) {
  theme <- theme_minimal(base_size = size)
  theme <- theme %+replace% theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(linewidth = 0.5, color = "black", lineend = "round"),
    plot.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(t = 20, r = 20, b = 20, l = 20),
    plot.title = element_text(color = "black", size = size, hjust = 0.5, margin = margin(t = 0, r = 0, b = 18, l = 0)),
    plot.subtitle = element_text(color = "black", size = size, hjust = 0.5, margin = margin(t = 0, r = 0, b = 18, l = 0)),
    axis.title.y = element_text(color = "black", margin = margin(t = 0, r = 15, b = 0, l = 0), angle = 90),
    axis.title.x = element_text(color = "black", margin = margin(t = 15, r = 0, b = 0, l = 0), angle = 0),
    axis.text.x = element_text(color = "black", margin = margin(t = 5, r = 0, b = 0, l = 0)),
    axis.text.y = element_text(color = "black", margin = margin(t = 0, r = 5, b = 0, l = 0), hjust = 1),
    axis.ticks = element_line(linewidth = 0.5, color = "black", lineend = "round"),
    axis.ticks.length = unit(6, "pt"),
    strip.background = element_rect(fill = "white", color = NA),
    legend.text = element_text(size = 8)
  )
  
  return(theme)
  
}

# treaty lines annotation -------------------------------------------------

annotate_treaties <- function(xaxis = c("date","year"), xadjust = 1.2,
                              lty = 2, color = "grey10",
                              y = Inf, hjust = 0, size = 3.3, angle = -90){
  
  if (xaxis == "date"){
    
    x = as.Date(key_dates$date_event[key_dates$event_type=='major eu treaty force'])
    xadjust = xadjust * 365
      
  }
  
  else if (xaxis == "year"){
  
    x = key_dates$year_event_rounded[key_dates$event_type=='major eu treaty force']
    
  }
  
  list(
    
    geom_vline(show.legend = FALSE,
               xintercept = x,
               lty = lty,
               color = color),
    ggplot2::annotate(geom = "text",
             x = x+xadjust,
             y = y,
             size = size,
             color = color,
             angle = angle,
             hjust = hjust,
             label = key_dates$plot_label[key_dates$event_type=='major eu treaty force'])
      
    )
  
}

annotate_vertical <- function(time = NA, label = NA,
                              xaxis = c("date","year"), xadjust = 1.2,
                              lty = 2, color = "grey10",
                              y = Inf, hjust = 0, size = 3.3, angle = -90){
  
  if (xaxis == "date"){
    
    x = as.Date(time)
    xadjust = xadjust * 365
    
  }
  
  else if (xaxis == "year"){
    
    x = time
    
  }
  
  list(
    
    geom_vline(show.legend = FALSE,
               xintercept = x,
               lty = lty,
               color = color),
    ggplot2::annotate(geom = "text",
             x = x+xadjust,
             y = y,
             size = size,
             color = color,
             angle = angle,
             hjust = hjust,
             label = label)
    
  )
  
}

# celex labeller ----------------------------------------------------------

celex_treaty_labeller <- function(celex, article = ""){

  suffix = ""
  has_suffix = FALSE

  # only EU Treaties, no protocols
  if (!str_detect(celex, "^1")|str_detect(celex, "\\/")){
    return(celex)
  }

  if (str_detect(celex, "-.")){
    has_suffix = TRUE
    suffix = str_extract(celex, "(?<=-).*")
    celex = str_remove(celex, "-.*")
  }

  label_treaty <- case_when(

    str_detect(celex, "1201[:digit:]E|12008E") ~ "TFEU",
    str_detect(celex, "1201[:digit:]M|12008M") ~ "TEU",
    str_detect(celex, "12006E|12002E") ~ "TEC",
    str_detect(celex, "12006M|12002M") ~ "TEU",
    str_detect(celex, "11997E") ~ "TEC",
    str_detect(celex, "11997M") ~ "TEU",
    str_detect(celex, "11992E") ~ "TEEC",
    str_detect(celex, "11992M") ~ "TEU",
    str_detect(celex, "11957E") ~ "TEEC",
    str_detect(celex, "11957A|1201[:digit:]A") ~ "Euratom",
    str_detect(celex, "11951K") ~ "TECSC",
    T ~ celex

  )

  label_number <- as.integer(str_extract(celex, "(?<=[:upper:])[:digit:]+"))

  label_suffix <- str_to_lower(str_remove(unlist(str_split(suffix, pattern = "PT|TIRE|P|L|S|F")),"\\)"))
  label_suffix <- label_suffix[label_suffix!=""]
  label_suffix <- paste0(str_c("(",label_suffix,")"), collapse = "")

  if (has_suffix == TRUE){
    out <- paste(label_number, label_suffix, " ", label_treaty, sep = "")
  } else {
    out <- paste(label_number, " ", label_treaty, sep = "")
  }

  out <- paste(article, out, sep = "")

  return(out)

}

# strip suffix ------------------------------------------------------------

strip_suffix <- function(celex){
  stripped <- str_remove_all(celex, "-.*")
  return(stripped)
}

# procedure coding ordered ------------------------------------------------

proc_rank_theory <- tribble(
  ~procedure, ~proc_rank_com, ~proc_rank_ep, ~proc_rank_council,
  "none-vote", 1, 8, 5,
  "none-unanimity", 6, 9, 1,
  "codecision-vote", 5, 1, 9,
  "codecision-unanimity", 9, 3, 4,
  "cooperation-vote", 4, 2, 7,
  "consult-vote", 2, 6, 6,
  "consult-unanimity", 7, 7, 2,
  "consent-vote", 3, 4, 8,
  "consent-unanimity", 8, 5, 3,
)
