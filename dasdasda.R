# Instalacja niezbędnych narzędzi
install.packages(c("devtools", "usethis", "roxygen2", "tidyverse", "forecast", "prophet", "zoo"))

# Tworzenie nowego pakietu (RStudio automatycznie otworzy nowy projekt)
usethis::create_package("C:/Users/kubap/OneDrive/Pulpit/Studia/R Projekt/salesForecaster")

# WYKONAJ W KONSOLI NOWO OTWARTEGO PROJEKTU "salesForecaster":
usethis::use_mit_license()
usethis::use_package("tidyverse")
usethis::use_package("lubridate")
usethis::use_package("forecast")
usethis::use_package("prophet")
usethis::use_package("zoo")
usethis::use_package("ggplot2")

#' Wczytywanie danych sprzedażowych z automatycznym mapowaniem typów
#'
#' @param path Ścieżka do pliku CSV (np. train.csv, stores.csv, holidays_events.csv).
#' @return Obiekt klasy tibble ze skorygowanymi typami danych.
#' @export
#' @importFrom readr read_csv
#' @importFrom dplyr mutate
#' @importFrom lubridate as_date
load_sales_data <- function(path) {
  if (!file.exists(path)) stop(paste("Plik nie istnieje pod ścieżką:", path))
  
  df <- readr::read_csv(path, show_col_types = FALSE)
  
  # Konwersja daty jeśli kolumna występuje w pliku
  if ("date" %in% colnames(df)) {
    df <- df %>% dplyr::mutate(date = lubridate::as_date(date))
  }
  return(df)
}

#' Walidacja jakości szeregu czasowego sprzedaży
#'
#' @param data Ramka danych zawierająca kolumny: date, store_nbr, sales.
#' @return Lista zawierająca szczegółowy raport z walidacji oraz flagę is_valid.
#' @export
#' @importFrom dplyr filter
validate_sales_ts <- function(data) {
  req_cols <- c("date", "store_nbr", "sales")
  missing_cols <- setdiff(req_cols, colnames(data))
  if (length(missing_cols) > 0) {
    stop(paste("Brakujące kluczowe kolumny szeregu czasowego:", paste(missing_cols, collapse = ", ")))
  }
  
  report <- list()
  report$missing_dates <- sum(is.na(data$date))
  report$missing_sales <- sum(is.na(data$sales))
  report$duplicated_ts <- sum(duplicated(data[, c("date", "store_nbr", "item_category")]), na.rm = TRUE)
  report$negative_sales <- sum(data$sales < 0, na.rm = TRUE)
  
  # Badanie ciągłości i częstotliwości na reprezentatywnej próbie (sklep nr 1)
  sample_dates <- data %>% 
    dplyr::filter(store_nbr == unique(data$store_nbr)[1]) %>% 
    pull(date) %>% unique() %>% sort()
  
  if (length(sample_dates) > 1) {
    diffs <- diff(sample_dates)
    report$inconsistent_frequency <- length(unique(diffs)) > 1
  } else {
    report$inconsistent_frequency <- FALSE
  }
  
  report$is_valid <- (report$missing_dates == 0 && report$missing_sales == 0 && 
                        report$negative_sales == 0 && !report$inconsistent_frequency)
  
  return(report)
}

#' Zaawansowane czyszczenie, interpolacja i wzbogacanie danych kalendarzowych
#'
#' @param data Główny zbiór uczący (train).
#' @param holidays_data Opcjonalny zbiór ze świętami (holidays_events.csv).
#' @param fill_method Metoda uzupełniania braków: "zero" lub "interpolate" (akceptuje NA).
#' @param aggregate_by Okres agregacji: "day", "week", "month".
#' @return Oczyszczona i zunifikowana struktura szeregu czasowego.
#' @export
#' @importFrom dplyr group_by summarise mutate arrange left_join select
#' @importFrom lubridate floor_date
#' @importFrom zoo na.approx
clean_sales_ts <- function(data, holidays_data = NULL, fill_method = "interpolate", aggregate_by = "day") {
  
  # Usunięcie duplikatów poprzez uśrednienie wpisów dla tej samej kombinacji kluczy
  group_cols <- intersect(colnames(data), c("date", "store_nbr", "family", "onpromotion"))
  cleaned <- data %>%
    dplyr::group_by(across(all_of(group_cols))) %>%
    dplyr::summarise(sales = mean(sales, na.rm = TRUE), .groups = "drop")
  
  # Obsługa wartości ujemnych
  cleaned <- cleaned %>% dplyr::mutate(sales = ifelse(sales < 0, 0, sales))
  
  # Obsługa brakujących wartości (NA)
  if (any(is.na(cleaned$sales))) {
    if (fill_method == "zero") {
      cleaned$sales[is.na(cleaned$sales)] <- 0
    } else if (fill_method == "interpolate") {
      cleaned$sales <- zoo::na.approx(cleaned$sales, na.rm = FALSE)
      cleaned$sales[is.na(cleaned$sales)] <- 0 # Zabezpieczenie brzegów szeregu
    }
  }
  
  # Integracja bazy świąt z uwzględnieniem flagi "transferred"
  if (!is.null(holidays_data)) {
    valid_holidays <- holidays_data %>% 
      dplyr::filter(transferred == FALSE) %>%
      dplyr::select(date, holiday_type = type) %>%
      distinct(date, .keep_all = TRUE)
    
    cleaned <- cleaned %>% 
      dplyr::left_join(valid_holidays, by = "date") %>%
      dplyr::mutate(is_holiday = ifelse(!is.na(holiday_type), 1, 0))
  } else {
    cleaned$is_holiday <- 0
  }
  
  # Opcjonalna agregacja czasowa
  if (aggregate_by != "day") {
    agg_cols <- intersect(colnames(cleaned), c("date", "store_nbr", "is_holiday"))
    cleaned <- cleaned %>%
      dplyr::mutate(date = lubridate::floor_date(date, unit = aggregate_by)) %>%
      dplyr::group_by(date, store_nbr) %>%
      dplyr::summarise(
        onpromotion = if("onpromotion" %in% colnames(cleaned)) sum(onpromotion, na.rm = TRUE) else 0,
        is_holiday = max(is_holiday, na.rm = TRUE),
        sales = sum(sales, na.rm = TRUE),
        .groups = "drop"
      )
  }
  
  return(cleaned %>% dplyr::arrange(store_nbr, date))
}

#' Kalkulator zaawansowanych biznesowych wskaźników efektywności (KPI)
#'
#' @param data Ramka danych po procesie czyszczenia.
#' @return Obiekt tibble rozszerzony o wyliczone miary statystyczno-rynkowe.
#' @export
#' @importFrom dplyr mutate arrange
#' @importFrom zoo rollmean rollapply
#' @importFrom stats sd
compute_sales_metrics <- function(data) {
  res <- data %>% dplyr::arrange(date)
  
  res <- res %>%
    dplyr::mutate(
      cum_sales = cumsum(sales),
      ma_7 = zoo::rollmean(sales, k = 7, fill = NA, align = "right"),
      ma_30 = zoo::rollmean(sales, k = 30, fill = NA, align = "right"),
      volatility_7 = zoo::rollapply(sales, width = 7, FUN = stats::sd, fill = NA, align = "right")
    )
  
  # Wskaźnik zwrotu z promocji (Promo Intensity Index)
  if ("onpromotion" %in% colnames(res)) {
    res <- res %>% dplyr::mutate(
      promo_share = onpromotion / (sales + 1)
    )
  }
  
  return(res)
}

#' Wizualizacja trendów sprzedaży i miar wygładzonych
#'
#' @param data Tabela z wyliczonymi metrykami.
#' @param title Tytuł generowanego wykresu.
#' @return Wykres klasy ggplot2.
#' @export
#' @import ggplot2
plot_sales_trends <- function(data, title = "Analiza Szeregów Czasowych Sprzedaży") {
  p <- ggplot2::ggplot(data, ggplot2::aes(x = date)) +
    ggplot2::geom_line(ggplot2::aes(y = sales, color = "Sprzedaż bieżąca"), alpha = 0.35) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = title, x = "Oś czasu", y = "Wartość obrotu", color = "Wskaźniki") +
    ggplot2::theme(legend.position = "bottom")
  
  if ("ma_7" %in% colnames(data)) {
    p <- p + ggplot2::geom_line(ggplot2::aes(y = ma_7, color = "Średnia ruchoma (7 dni)"), size = 0.9)
  }
  if ("ma_30" %in% colnames(data)) {
    p <- p + ggplot2::geom_line(ggplot2::aes(y = ma_30, color = "Trend średniookresowy (30 dni)"), size = 1.1)
  }
  
  return(p)
}

#' Funkcja Wyższego Rzędu do Cross-Sekcyjnej Analizy Segmentowej
#'
#' @param data Główna tabela transakcyjna.
#' @param stores_meta Tabela metadanych sklepów (stores.csv).
#' @param target_city Kryterium filtrowania po mieście (opcjonalnie).
#' @param target_type Kryterium filtrowania po typie strukturalnym (opcjonalnie).
#' @return Lista zawierająca kompletną tabelę wynikową oraz dedykowany wykres.
#' @export
#' @importFrom dplyr inner_join filter group_by summarise
sales_ts_logic <- function(data, stores_meta, target_city = NULL, target_type = NULL) {
  
  merged <- data %>% dplyr::inner_join(stores_meta, by = "store_nbr")
  
  if (!is.null(target_city)) merged <- merged %>% dplyr::filter(city == target_city)
  if (!is.null(target_type)) merged <- merged %>% dplyr::filter(type == target_type)
  
  # Agregacja do poziomu globalnego dla wybranego przekroju rynkowego
  grouped_df <- merged %>%
    dplyr::group_by(date) %>%
    dplyr::summarise(
      sales = sum(sales, na.rm = TRUE),
      onpromotion = if("onpromotion" %in% colnames(merged)) sum(onpromotion, na.rm = TRUE) else 0,
      .groups = "drop"
    )
  
  metrics_df <- compute_sales_metrics(grouped_df)
  chart <- plot_sales_trends(metrics_df, title = paste("Segment operacyjny - Miasto:", target_city, "| Typ:", target_type))
  
  return(list(metrics = metrics_df, plot = chart))
}

#' Kompaktowy Raport Biznesowo-Menedżerski (KPI Executive Summary)
#'
#' @param data Dane sprzedażowe.
#' @param stores_meta Tabela sklepów.
#' @return Lista kluczowych agregatów i spostrzeżeń biznesowych.
#' @export
#' @importFrom dplyr inner_join group_by summarise arrange desc pull filter
create_management_summary <- function(data, stores_meta) {
  full_df <- data %>% dplyr::inner_join(stores_meta, by = "store_nbr")
  
  ranking <- full_df %>%
    dplyr::group_by(store_nbr, city) %>%
    dplyr::summarise(total_revenue = sum(sales), .groups = "drop") %>%
    dplyr::arrange(dplyr::desc(total_revenue))
  
  max_d <- max(full_df$date, na.rm = TRUE)
  
  # Dynamika sprzedaży w ujęciu ostatnich 30 dni (MoM)
  rev_current_month <- full_df %>% dplyr::filter(date > (max_d - 30)) %>% dplyr::summarise(s = sum(sales)) %>% dplyr::pull(s)
  rev_past_month <- full_df %>% dplyr::filter(date <= (max_d - 30) & date > (max_d - 60)) %>% dplyr::summarise(s = sum(sales)) %>% dplyr::pull(s)
  
  mom_index <- ((rev_current_month - rev_past_month) / (rev_past_month + 1)) * 100
  
  summary_stats <- list(
    top_performer = ranking[1, ],
    under_performer = ranking[nrow(ranking), ],
    mom_growth_pct = mom_index,
    avg_daily_revenue_m1 = rev_current_month / 30
  )
  
  return(summary_stats)
}

#' Prognozowanie Hybrydowe przy użyciu silników ARIMA i Prophet
#'
#' @param data Szereg czasowy dedykowany dla jednego obiektu (date, sales).
#' @param horizon Okres prognozy wyrażony w dniach.
#' @return Tabela poruszająca prognozy punktowe obu estymatorów.
#' @export
#' @importFrom forecast auto.arima forecast
#' @importFrom prophet prophet make_future_dataframe
#' @importFrom stats ts
#' @importFrom tibble tibble
create_prognosis <- function(data, horizon = 30) {
  # Ekstrakcja wektora i detekcja sezonowości tygodniowej (częstotliwość = 7)
  timeseries_vector <- stats::ts(data$sales, frequency = 7)
  arima_fit <- forecast::auto.arima(timeseries_vector)
  arima_pred <- forecast::forecast(arima_fit, h = horizon)
  
  # Dostosowanie struktury danych pod wymagania biblioteki Prophet
  prophet_input <- data %>% dplyr::select(ds = date, y = sales)
  prophet_fit <- prophet::prophet(prophet_input, yearly.seasonality = TRUE, weekly.seasonality = TRUE, daily.seasonality = FALSE)
  future_dates_df <- prophet::make_future_dataframe(prophet_fit, periods = horizon)
  prophet_pred <- predict(prophet_fit, future_dates_df)
  
  timeline <- seq(max(data$date) + 1, by = "day", length.out = horizon)
  
  output_forecast <- tibble::tibble(
    date = timeline,
    arima_projection = as.numeric(arima_pred$mean),
    prophet_projection = tail(prophet_pred$yhat, horizon)
  )
  
  return(output_forecast)
}
usethis::create_package("C:/Users/kubap/OneDrive/Pulpit/Studia/R Projekt/salesForecaster", open = FALSE)
setwd("C:/Users/kubap/OneDrive/Pulpit/Studia/R Projekt/salesForecaster")
# 1. Generowanie dokumentacji i pliku NAMESPACE (Bardzo ważne!)
devtools::document()

# 2. Załadowanie funkcji pakietu do pamięci sesji R
devtools::load_all()
library(tidyverse)
library(lubridate)

# Definicja ścieżek bazowych wskazanych przez użytkownika
base_path <- "C:/Users/kubap/OneDrive/Pulpit/Studia/R Projekt"
stores_path <- file.path(base_path, "stores.csv")
holidays_path <- file.path(base_path, "holidays_events.csv")

# 1. Tworzenie syntetycznego zbioru train.csv odzwierciedlającego strukturę Kaggle
set.seed(123)
timeline_days <- seq(as.Date("2015-01-01"), as.Date("2017-08-15"), by = "day")
mock_train <- expand.grid(date = timeline_days, store_nbr = 1:5) %>%
  as_tibble() %>%
  mutate(
    sales = rnorm(n(), mean = 800, sd = 150) + as.integer(date) %% 7 * 80,
    onpromotion = rpois(n(), lambda = 4)
  )
train_path <- file.path(base_path, "train.csv")
write_csv(mock_train, train_path)

# 2. Wczytanie danych przez dedykowany moduł pakietu
train_data <- load_sales_data(train_path)
stores_meta <- load_sales_data(stores_path)
holidays_meta <- load_sales_data(holidays_path)

# 3. Walidacja jakościowa (Poziom 1)
#' Walidacja jakości szeregu czasowego sprzedaży
#'
#' @param data Ramka danych zawierająca kolumny: date, store_nbr, sales.
#' @return Lista zawierająca szczegółowy raport z walidacji oraz flagę is_valid.
#' @export
#' @importFrom dplyr filter pull
validate_sales_ts <- function(data) {
  req_cols <- c("date", "store_nbr", "sales")
  missing_cols <- setdiff(req_cols, colnames(data))
  if (length(missing_cols) > 0) {
    stop(paste("Brakujące kluczowe kolumny szeregu czasowego:", paste(missing_cols, collapse = ", ")))
  }
  
  report <- list()
  report$missing_dates <- sum(is.na(data$date))
  report$missing_sales <- sum(is.na(data$sales))
  
  # Dynamiczne dopasowanie kolumny kategorii (family dla Kaggle)
  dup_cols <- c("date", "store_nbr")
  if ("family" %in% colnames(data)) dup_cols <- c(dup_cols, "family")
  
  report$duplicated_ts <- sum(duplicated(data[, dup_cols]), na.rm = TRUE)
  report$negative_sales <- sum(data$sales < 0, na.rm = TRUE)
  
  # Badanie ciągłości i częstotliwości na reprezentatywnej próbie (sklep nr 1)
  unique_stores <- unique(data$store_nbr)
  sample_dates <- data %>% 
    dplyr::filter(store_nbr == unique_stores[1]) %>% 
    dplyr::pull(date) %>% unique() %>% sort()
  
  if (length(sample_dates) > 1) {
    diffs <- diff(sample_dates)
    report$inconsistent_frequency <- length(unique(diffs)) > 1
  } else {
    report$inconsistent_frequency <- FALSE
  }
  
  report$is_valid <- (report$missing_dates == 0 && report$missing_sales == 0 && 
                        report$negative_sales == 0 && !report$inconsistent_frequency)
  
  return(report)
}

# Zainstaluj mały pakiet pomocniczy, jeśli go nie masz
if (!requireNamespace("usethis", quietly = TRUE)) install.packages("usethis")
usethis::use_git_config(user.name = "Pierzyna12", user.email = "jakub.pierzynowski2000@gmail.com")
usethis::use_git()
# Po restarcie sesji RStudio wpisz:
gitcreds::gitcreds_set()
usethis::use_github()

title: "Zintegrowany System Prognozowania Sprzedaży Detalicznej"
subtitle: "Projekt Zaliczeniowy - Poziom 3 (Zaawansowany)"
author: "Jakub P."
date: "`r Sys.Date()`"
output: html_document
---
  
  ```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE)
library(salesForecaster)
library(tidyverse)

base_path <- "C:/Users/kubap/OneDrive/Pulpit/Studia/R Projekt"
train_df <- load_sales_data(file.path(base_path, "train.csv"))
stores_df <- load_sales_data(file.path(base_path, "stores.csv"))
holidays_df <- load_sales_data(file.path(base_path, "holidays_events.csv"))

cleaned <- clean_sales_ts(train_df, holidays_data = holidays_df)