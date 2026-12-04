# R/regmon_core.R
# Gemeinsame Kernfunktionen für RegMon (RSS-Abruf, Historie, Pending-Export, HTML-Report)

suppressPackageStartupMessages({
  library(httr)
  library(dplyr)
  library(lubridate)
  library(xml2)
  library(jsonlite)
  library(stringr)
})

# Hilfsfunktion: HTML-Tags aus Texten entfernen und Whitespace normalisieren
clean_text_field <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  # Entferne HTML-Tags falls vorhanden
  x <- gsub("<[^>]+>", " ", x)
  # Ersetze häufige HTML-Entities (inkl. deutsche Umlaute)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- gsub("&amp;", "&", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&#228;|&auml;", "ä", x)
  x <- gsub("&#246;|&ouml;", "ö", x)
  x <- gsub("&#252;|&uuml;", "ü", x)
  x <- gsub("&#196;|&Auml;", "Ä", x)
  x <- gsub("&#214;|&Ouml;", "Ö", x)
  x <- gsub("&#220;|&Uuml;", "Ü", x)
  x <- gsub("&#223;|&szlig;", "ß", x)
  str_squish(x)
}

# Hilfsfunktion: UTF-8 sauber als Textdatei schreiben (vermeidet Windows-Encoding-Probleme)
write_utf8_file <- function(text, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(enc2utf8(text), path, useBytes = TRUE)
}

# Hilfsfunktion: Datumsstrings aus RSS 2.0, RSS 1.0 (dc:date) und Atom robust als Date parsen
parse_feed_date_vec <- function(dates_raw) {
  x <- trimws(as.character(dates_raw))
  x[is.na(x) | x == ""] <- NA_character_
  out <- rep(as.Date(NA), length(x))

  # 1) ISO-8601 (z. B. 2026-12-03 oder 2026-12-03T13:04:00+01:00)
  iso_idx <- !is.na(x) & grepl("^\\d{4}-\\d{2}-\\d{2}", x)
  if (any(iso_idx)) {
    out[iso_idx] <- suppressWarnings(as.Date(substr(x[iso_idx], 1, 10)))
  }

  # 2) RFC-2822 / übrige Formate (z. B. "Thu, 03 Dec 2026 13:04:00 +0100")
  rem_idx <- !is.na(x) & is.na(out)
  if (any(rem_idx)) {
    cleaned <- gsub("^[A-Za-z]+,\\s*", "", x[rem_idx])
    cleaned <- gsub("\\s+([+-]\\d{4}|[A-Za-z]{2,5})$", "", cleaned)
    parsed <- suppressWarnings(lubridate::parse_date_time(
      cleaned,
      orders = c("d b Y H M S", "d b Y H M", "d b Y", "Ymd HMS", "Ymd", "dmy"),
      locale = "C",
      quiet = TRUE
    ))
    out[rem_idx] <- as.Date(parsed)
  }

  out
}

# Hilfsfunktion: XML-Bytes (RSS 2.0, RSS 1.0 / RDF, Atom) direkt per xml2 parsen
parse_xml_bytes_to_df <- function(raw_bytes, source_name) {
  doc <- xml2::read_xml(raw_bytes)
  items <- xml2::xml_find_all(doc, "//*[local-name()='item']")
  is_atom <- FALSE
  if (length(items) == 0) {
    items <- xml2::xml_find_all(doc, "//*[local-name()='entry']")
    is_atom <- length(items) > 0
  }
  if (length(items) == 0) {
    return(data.frame(
      item_title = character(),
      item_link = character(),
      item_description = character(),
      item_pub_date = as.Date(character()),
      source = character(),
      stringsAsFactors = FALSE
    ))
  }

  extract_child_text <- function(node, xpath_expr) {
    n <- xml2::xml_find_first(node, xpath_expr)
    if (inherits(n, "xml_missing")) NA_character_ else xml2::xml_text(n)
  }

  titles <- vapply(items, extract_child_text, character(1), xpath_expr = "./*[local-name()='title']")

  links <- vapply(items, function(node) {
    if (is_atom) {
      n_alt <- xml2::xml_find_first(node, "./*[local-name()='link' and (@rel='alternate' or not(@rel))]")
      if (!inherits(n_alt, "xml_missing")) {
        href <- xml2::xml_attr(n_alt, "href")
        if (!is.na(href) && nzchar(trimws(href))) return(trimws(href))
      }
    }
    n <- xml2::xml_find_first(node, "./*[local-name()='link']")
    if (inherits(n, "xml_missing")) return(NA_character_)
    txt <- trimws(xml2::xml_text(n))
    if (nzchar(txt)) txt else trimws(as.character(xml2::xml_attr(n, "href")))
  }, character(1))

  descs <- vapply(
    items,
    extract_child_text,
    character(1),
    xpath_expr = "./*[local-name()='description' or local-name()='summary' or local-name()='content']"
  )

  dates_raw <- vapply(
    items,
    extract_child_text,
    character(1),
    xpath_expr = ".//*[local-name()='pubDate' or local-name()='date' or local-name()='occurrenceDate' or local-name()='published' or local-name()='updated']"
  )
  parsed_dates <- parse_feed_date_vec(dates_raw)

  # Fallback für ESMA: <time datetime="YYYY-MM-DD..."> innerhalb der HTML-Description
  missing_idx <- is.na(parsed_dates) & !is.na(descs)
  if (any(missing_idx)) {
    dt_match <- stringr::str_match(descs[missing_idx], 'datetime="(\\d{4}-\\d{2}-\\d{2})')[, 2]
    parsed_dates[missing_idx] <- suppressWarnings(as.Date(dt_match))
  }

  cleaned_title <- clean_text_field(titles)
  cleaned_desc  <- clean_text_field(descs)

  tibble::tibble(
    item_title = cleaned_title,
    item_link = trimws(as.character(links)),
    item_description = if_else(cleaned_desc == "", cleaned_title, cleaned_desc),
    item_pub_date = parsed_dates,
    source = source_name
  ) %>%
    filter(!is.na(item_title) & item_title != "" & !is.na(item_link) & item_link != "" & !is.na(item_pub_date))
}

# Schritt 1: Alle konfigurierten RSS-Feeds mit großzügigem Timeout (30s) & Retries abrufen
fetch_rss_feeds <- function(rss_feeds_with_sources) {
  all_new_feed_items <- data.frame(
    item_title = character(),
    item_link = character(),
    item_description = character(),
    item_pub_date = as.Date(character()),
    source = character(),
    stringsAsFactors = FALSE
  )

  feeds_total <- length(rss_feeds_with_sources)
  feeds_ok <- 0L
  failed_feeds <- character()

  message("Starte den Abruf von ", feeds_total, " RSS-Feeds...")

  for (feed_info in rss_feeds_with_sources) {
    url <- feed_info$url
    source_name <- feed_info$source

    message(paste0("Rufe Feed ab: ", source_name, " (", url, ")"))
    feed_succeeded <- FALSE
    feed_err_msg <- ""

    for (attempt in 1:2) {
      if (attempt > 1) Sys.sleep(2)

      attempt_res <- tryCatch({
        resp <- httr::GET(
          url,
          httr::user_agent("Mozilla/5.0 (compatible; RegMon/1.0)"),
          httr::config(connecttimeout = 25, ipresolve = 1L),
          httr::timeout(45)
        )
        sc <- httr::status_code(resp)
        if (sc >= 400) {
          stop(paste0("HTTP Status ", sc))
        }
        raw_bytes <- httr::content(resp, "raw")
        if (length(raw_bytes) == 0) {
          stop("Leere Antwort vom Server")
        }
        current_feed_items <- parse_xml_bytes_to_df(raw_bytes, source_name)
        list(ok = TRUE, items = current_feed_items, err = "")
      }, error = function(e) {
        list(ok = FALSE, items = NULL, err = conditionMessage(e))
      })

      if (isTRUE(attempt_res$ok)) {
        if (nrow(attempt_res$items) > 0) {
          all_new_feed_items <- bind_rows(all_new_feed_items, attempt_res$items)
        } else {
          message(paste0("Feed '", source_name, "' (", url, ") enthält keine verwertbaren Einträge."))
        }
        feed_succeeded <- TRUE
        break
      } else {
        feed_err_msg <- attempt_res$err
      }
    }

    if (feed_succeeded) {
      feeds_ok <- feeds_ok + 1L
    } else {
      message(paste0("Fehler beim Abruf von Feed '", source_name, "' (", url, "): ", feed_err_msg))
      failed_feeds <- c(failed_feeds, paste0(source_name, ": ", substr(clean_text_field(feed_err_msg), 1, 140)))
    }
  }

  message(paste0("Anzahl der insgesamt abgerufenen RSS-Einträge: ", nrow(all_new_feed_items),
                 " (", feeds_ok, "/", feeds_total, " Feeds OK)"))
  list(
    items = all_new_feed_items,
    health = list(
      feeds_total = feeds_total,
      feeds_ok = feeds_ok,
      failed_feeds = failed_feeds
    )
  )
}

# Schritt 2: Historie laden, mit neuen Feed-Daten mergen und deduplizieren
load_and_merge_history <- function(historic_file, new_items) {
  if (file.exists(historic_file)) {
    df_historic <- read.csv(historic_file, fileEncoding = "UTF-8", sep = ";", stringsAsFactors = FALSE)
    df_historic$item_pub_date <- suppressWarnings(
      as.Date(df_historic$item_pub_date, tryFormats = c("%Y-%m-%d", "%d.%m.%Y", "%m/%d/%Y"))
    )
    message(paste0("Historische Daten aus '", historic_file, "' geladen: ", nrow(df_historic), " Einträge."))
  } else {
    df_historic <- data.frame(
      item_title = character(),
      item_link = character(),
      item_description = character(),
      item_pub_date = as.Date(character()),
      llm_label = character(),
      llm_prio = character(),
      llm_begruendung = character(),
      source = character(),
      stringsAsFactors = FALSE
    )
    message(paste0("Historische Datei '", historic_file, "' nicht gefunden. Erstelle neue Historie."))
  }

  if (!"source" %in% names(df_historic)) df_historic$source <- "Unknown"
  if (!"llm_label" %in% names(df_historic)) df_historic$llm_label <- NA_character_
  if (!"llm_prio" %in% names(df_historic)) df_historic$llm_prio <- NA_character_
  if (!"llm_begruendung" %in% names(df_historic)) df_historic$llm_begruendung <- NA_character_

  # Bestehende valide Zeilen behalten, leere/NA-Link-Müllzeilen entfernen
  df_historic <- df_historic %>%
    filter(!is.na(item_link) & item_link != "")

  combined_df <- bind_rows(df_historic, new_items) %>%
    distinct(item_link, .keep_all = TRUE)

  save_history_csv(combined_df, historic_file)
  combined_df
}

# Historie sauber speichern
save_history_csv <- function(df, historic_file) {
  if (!"llm_prio" %in% names(df)) df$llm_prio <- NA_character_
  df_out <- df %>%
    mutate(item_pub_date = as.character(item_pub_date)) %>%
    arrange(desc(item_pub_date), item_title) %>%
    select(item_title, item_link, item_description, item_pub_date, llm_label, llm_prio, llm_begruendung, source)

  write.csv2(df_out, file = historic_file, row.names = FALSE, fileEncoding = "UTF-8")
  message(paste0("Historie mit ", nrow(df_out), " Einträgen in '", historic_file, "' gespeichert."))
}

# Hilfsfunktion: Unbewertete / fehlerhafte Einträge der letzten `lookback_days` Tage ermitteln
get_pending_items_df <- function(df, lookback_days = 0) {
  today <- Sys.Date()
  cutoff_date <- today - lookback_days

  df %>%
    filter(!is.na(item_pub_date) & item_pub_date >= cutoff_date & item_pub_date <= today) %>%
    mutate(norm_label = tolower(trimws(coalesce(as.character(llm_label), "")))) %>%
    filter(!(norm_label %in% c("ja", "nein"))) %>%
    arrange(desc(item_pub_date), source, item_title) %>%
    transmute(
      item_link = as.character(item_link),
      item_title = as.character(item_title),
      item_description = as.character(item_description),
      item_pub_date = as.character(item_pub_date),
      source = as.character(source),
      previous_label = as.character(llm_label)
    )
}

# Schritt 3: Unbewertete / fehlerhafte Einträge der letzten `lookback_days` Tage für Antigravity exportieren
export_pending_items <- function(df, pending_json_path, thematic_focus, lookback_days = 0) {
  today <- Sys.Date()
  cutoff_date <- today - lookback_days
  pending <- get_pending_items_df(df, lookback_days = lookback_days)

  payload <- list(
    generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    today = as.character(today),
    cutoff_date = as.character(cutoff_date),
    lookback_days = lookback_days,
    thematic_focus = thematic_focus,
    count = nrow(pending),
    items = pending
  )

  json_text <- jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE)
  write_utf8_file(json_text, pending_json_path)
  if (lookback_days == 0) {
    message(paste0(
      "Tagesaktuelles Fenster (", today, "): ",
      nrow(pending), " zu bewertende Einträge nach '", pending_json_path, "' exportiert."
    ))
  } else {
    message(paste0(
      "Nachholfenster (", cutoff_date, " bis ", today, "): ",
      nrow(pending), " zu bewertende Einträge nach '", pending_json_path, "' exportiert."
    ))
  }
  nrow(pending)
}

# Hilfsfunktion: Bewertungs-DataFrame in Historie einpflegen
apply_evaluations_to_df <- function(df, eval_data) {
  if (!"llm_prio" %in% names(df)) df$llm_prio <- NA_character_
  evaluated_links <- character()
  if (is.data.frame(eval_data) && nrow(eval_data) > 0) {
    has_prio <- "llm_prio" %in% names(eval_data)
    for (i in seq_len(nrow(eval_data))) {
      lnk <- as.character(eval_data$item_link[i])
      lbl <- tolower(trimws(as.character(eval_data$llm_label[i])))
      rsn <- trimws(as.character(eval_data$llm_begruendung[i]))
      prio <- if (has_prio) trimws(as.character(eval_data$llm_prio[i])) else NA_character_
      if (is.na(prio) || !nzchar(prio)) prio <- NA_character_
      idx <- which(df$item_link == lnk)
      if (length(idx) >= 1) {
        df$llm_label[idx] <- lbl
        df$llm_prio[idx] <- prio
        df$llm_begruendung[idx] <- rsn
        evaluated_links <- c(evaluated_links, lnk)
      }
    }
  }
  list(df = df, evaluated_links = unique(evaluated_links))
}

# Schritt 4: Bewertungen aus JSON in die CSV-Historie zurückschreiben
merge_evaluations_and_save <- function(historic_file, evaluated_json_path) {
  df <- read.csv(historic_file, fileEncoding = "UTF-8", sep = ";", stringsAsFactors = FALSE)
  df$item_pub_date <- suppressWarnings(
    as.Date(df$item_pub_date, tryFormats = c("%Y-%m-%d", "%d.%m.%Y", "%m/%d/%Y"))
  )

  evaluated_links <- character()

  if (file.exists(evaluated_json_path)) {
    eval_data <- jsonlite::fromJSON(evaluated_json_path, simplifyDataFrame = TRUE)
    if (is.data.frame(eval_data) && nrow(eval_data) > 0) {
      res <- apply_evaluations_to_df(df, eval_data)
      df <- res$df
      evaluated_links <- res$evaluated_links
      save_history_csv(df, historic_file)
      message(paste0(length(evaluated_links), " Bewertungen aus '", evaluated_json_path, "' in Historie übernommen."))
    } else {
      message("Keine neuen Bewertungen in '", evaluated_json_path, "' gefunden.")
    }
  } else {
    message("Datei '", evaluated_json_path, "' nicht vorhanden – überspringe Merge.")
  }

  list(df = df, evaluated_links = evaluated_links)
}

# Schritt 5: HTML-Report + Metadaten-JSON für den Versand generieren
generate_html_report <- function(df, evaluated_links, output_html_path, output_meta_path,
                                 report_title, report_focus_label, lookback_days = 1,
                                 recipients = "", health = NULL) {
  today <- Sys.Date()
  cutoff_date <- today - lookback_days
  if (!"llm_prio" %in% names(df)) df$llm_prio <- NA_character_

  # Berichtsumfang:
  # Alle relevanten ("ja") aus diesem Lauf + heute, sortiert nach Priorität (Hoch vor Mittel)
  relevant_df <- df %>%
    mutate(
      norm_label = tolower(trimws(coalesce(as.character(llm_label), ""))),
      prio_rank = case_when(
        tolower(trimws(coalesce(as.character(llm_prio), ""))) == "hoch" ~ 1L,
        tolower(trimws(coalesce(as.character(llm_prio), ""))) == "mittel" ~ 2L,
        TRUE ~ 3L
      )
    ) %>%
    filter(norm_label == "ja") %>%
    filter(
      (item_link %in% evaluated_links) |
        (!is.na(item_pub_date) & item_pub_date == today)
    ) %>%
    arrange(prio_rank, desc(item_pub_date), source, item_title)

  evaluated_in_run_count <- length(evaluated_links)
  relevant_count <- nrow(relevant_df)
  date_str <- format(today, "%d.%m.%Y")

  intro_line <- if (lookback_days == 0) {
    paste0("Tagesaktuelles Regulatorik-Update für den <strong>", date_str, "</strong>.")
  } else if (lookback_days == 1) {
    paste0("Tagesaktuelles Regulatorik-Update für den <strong>", date_str, "</strong> (inkl. Nachmeldungen seit gestern).")
  } else {
    paste0("Regulatorik-Update vom <strong>", date_str, "</strong> (Prüfungsfenster: letzte ", lookback_days, " Tage ab ", format(cutoff_date, "%d.%m.%Y"), ").")
  }

  # Health-Status aufbereiten
  failed_feeds <- if (!is.null(health$failed_feeds)) health$failed_feeds else character()
  api_errors <- if (!is.null(health$api_errors)) health$api_errors else character()
  feeds_ok <- if (!is.null(health$feeds_ok)) health$feeds_ok else NA_integer_
  feeds_total <- if (!is.null(health$feeds_total)) health$feeds_total else NA_integer_

  warning_box <- ""
  if (length(failed_feeds) > 0 || length(api_errors) > 0) {
    warn_items <- ""
    if (length(failed_feeds) > 0) {
      warn_items <- paste0(warn_items, "<li><strong>Feed-Fehler (", length(failed_feeds), "):</strong> ",
                           paste(failed_feeds, collapse = "; "), "</li>")
    }
    if (length(api_errors) > 0) {
      warn_items <- paste0(warn_items, "<li><strong>KI-API-Fehler (", length(api_errors), "):</strong> ",
                           paste(api_errors, collapse = "; "), "</li>")
    }
    warning_box <- paste0(
      '<div style="background-color: #fff3cd; border: 1px solid #ffc107; padding: 12px; margin: 15px 0; border-radius: 5px; font-size: 13px; color: #664d03;">
  <strong>⚠️ SYSTEM-WARNUNG:</strong> Bei diesem Lauf sind Fehler aufgetreten:
  <ul style="margin: 6px 0 0 18px; padding: 0;">', warn_items, '</ul>
</div>'
    )
  }

  model_used <- if (!is.null(health$model_used) && nzchar(health$model_used)) paste0(" | Modell: ", health$model_used) else ""
  status_summary <- if (!is.na(feeds_ok) && !is.na(feeds_total)) {
    paste0("Systemstatus: ", feeds_ok, "/", feeds_total, " Feeds OK | ", length(api_errors), " API-Fehler", model_used)
  } else {
    paste0("Systemstatus: ", length(api_errors), " API-Fehler", model_used)
  }

  preheader_text <- '<div style="display:none;font-size:1px;color:#ffffff;line-height:1px;max-height:0px;max-width:0px;opacity:0;overflow:hidden;mso-hide:all;">Ihr Regulatorik-Update: KI-gestützte Nachrichten von RegMon.</div>'

  header_section <- paste0(
    preheader_text,
    '<div style="font-family: \'Trebuchet MS\', Arial, sans-serif; font-size: 14px; max-width: 640px; margin: 0 auto; padding: 20px; background-color: #ffffff; color: #222222;">
  <h1 style="color: #2c3e50; font-size: 22px; text-align: center; margin-bottom: 20px;">', report_title, '</h1>
  <div style="background-color: #e3f2fd; border: 1px solid #2196f3; padding: 12px; margin: 15px 0; border-radius: 5px; font-size: 13px;">
    <strong>🤖 KI-HINWEIS:</strong> Die folgenden Bewertungen basieren auf einer automatisierten KI-Vorprüfung. Die Einordnungen dienen ausschließlich als vorbereitende Hilfestellung; die finale Relevanz-Entscheidung und Ableitung von Maßnahmen verbleiben beim Leser.
  </div>
  <p style="font-size: 14px; line-height: 1.5; margin: 12px 0;">', intro_line, '</p>
  <p style="font-size: 14px; line-height: 1.5; margin: 8px 0;"><strong>Fokus:</strong> ', report_focus_label, '</p>
  <p style="font-size: 14px; line-height: 1.5; margin: 8px 0;"><strong>Neu bewertete Einträge in diesem Lauf:</strong> ', evaluated_in_run_count, ' &nbsp;|&nbsp; <strong>Relevante Treffer:</strong> ', relevant_count, '</p>
  <hr style="border: 1px solid #ddd; margin: 22px 0;">'
  )

  if (relevant_count > 0) {
    news_items <- ""
    for (i in seq_len(relevant_count)) {
      pub_fmt <- format(as.Date(relevant_df$item_pub_date[i]), "%d.%m.%Y")
      prio_norm <- tolower(trimws(coalesce(as.character(relevant_df$llm_prio[i]), "")))
      status_badge <- if (prio_norm == "hoch") {
        "🔴 <strong>RELEVANT (Priorität: HOCH)</strong>"
      } else if (prio_norm == "mittel") {
        "🟡 <strong>RELEVANT (Priorität: MITTEL)</strong>"
      } else {
        "✅ <strong>RELEVANT</strong>"
      }
      border_col <- if (prio_norm == "hoch") "#dc3545" else "#007bff"

      news_items <- paste0(
        news_items,
        '<div style="background-color: #f8f9fa; border-left: 4px solid ', border_col, '; padding: 14px; margin: 14px 0; border-radius: 5px;">
  <h3 style="color: #2c3e50; font-size: 16px; margin: 0 0 8px 0; line-height: 1.35;">', i, '. ', relevant_df$item_title[i], '</h3>
  <p style="font-size: 13px; margin: 5px 0;"><strong>Status:</strong> ', status_badge, '</p>
  <p style="font-size: 13px; margin: 5px 0;"><strong>Datum:</strong> ', pub_fmt, ' &nbsp;|&nbsp; <strong>Quelle:</strong> ', relevant_df$source[i], '</p>
  <p style="font-size: 13px; margin: 5px 0;"><strong>Link:</strong> <a href="', relevant_df$item_link[i], '" style="color: #007bff; text-decoration: none;">Zum Artikel</a></p>
  <p style="font-size: 13px; margin: 5px 0;"><strong>KI-Bewertung:</strong> ', relevant_df$llm_begruendung[i], '</p>
</div>'
      )
    }
    news_section <- paste0(
      '<h2 style="color: #2c3e50; font-size: 18px; margin: 20px 0 12px 0;">Relevante regulatorische Einträge</h2>',
      news_items
    )
  } else {
    news_section <- '
<h2 style="color: #2c3e50; font-size: 18px; margin: 20px 0 12px 0;">Relevante regulatorische Einträge</h2>
<p style="font-size: 14px; line-height: 1.5; font-style: italic; color: #555555;">In diesem Lauf wurden keine relevanten Einträge für den definierten Themenfokus gefunden.</p>'
  }

  footer_section <- paste0(
    '
  ', warning_box, '
  <hr style="border: 1px solid #ddd; margin: 22px 0;">
  <p style="font-size: 11px; color: #666666; text-align: center; line-height: 1.4; margin: 8px 0;">
    ', status_summary, '<br>
    <em>Automatisch generiert vom persönlichen RegMon-Service (R + Gemini / GitHub Actions).</em>
  </p>
</div>'
  )

  complete_html <- paste0(header_section, news_section, footer_section)
  write_utf8_file(complete_html, output_html_path)

  subject <- paste0("RegMon IT-Compliance Update - ", date_str, " (", relevant_count, " Treffer)")
  meta <- list(
    date = as.character(today),
    subject = subject,
    recipients = recipients,
    evaluated_count = evaluated_in_run_count,
    relevant_count = relevant_count,
    html_path = output_html_path
  )
  write_utf8_file(jsonlite::toJSON(meta, auto_unbox = TRUE, pretty = TRUE), output_meta_path)
  message(paste0("HTML-Bericht ('", output_html_path, "') und Metadaten ('", output_meta_path, "') erstellt."))
  meta$html_body <- complete_html
  meta
}

# Hilfsfunktion: Aktuell verfügbare Gemini-Flash-Modelle dynamisch über ListModels ermitteln
discover_gemini_flash_models <- function(api_key) {
  tryCatch({
    resp <- httr::GET(
      url = "https://generativelanguage.googleapis.com/v1beta/models",
      httr::add_headers("x-goog-api-key" = trimws(api_key)),
      httr::timeout(20)
    )
    if (httr::status_code(resp) != 200) return(character())
    parsed <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)
    if (is.null(parsed$models) || length(parsed$models) == 0) return(character())

    candidates <- character()
    for (m in parsed$models) {
      methods <- unlist(m$supportedGenerationMethods)
      m_name <- sub("^models/", "", as.character(m$name))
      if ("generateContent" %in% methods &&
          grepl("flash", m_name, ignore.case = TRUE) &&
          !grepl("embedding|tts|image|audio|vision|robotics|exp", m_name, ignore.case = TRUE)) {
        candidates <- c(candidates, m_name)
      }
    }
    if (length(candidates) == 0) return(character())

    lite_models <- rev(sort(candidates[grepl("lite", candidates, ignore.case = TRUE)]))
    stable_flash <- rev(sort(candidates[!grepl("lite|preview", candidates, ignore.case = TRUE)]))
    unique(c(lite_models, stable_flash, candidates))
  }, error = function(e) {
    character()
  })
}

# Einzelnen Gemini generateContent Request mit Retry (Timeout / 429 / 5xx) ausführen
call_gemini_generate_content <- function(model_id, req_body, api_key, max_attempts = 2L) {
  api_url <- paste0(
    "https://generativelanguage.googleapis.com/v1beta/models/",
    model_id, ":generateContent"
  )
  resp <- NULL
  net_err <- ""
  for (attempt in seq_len(max_attempts)) {
    net_err <- ""
    resp <- tryCatch(
      httr::POST(
        url = api_url,
        httr::add_headers(
          "x-goog-api-key" = trimws(api_key),
          "Content-Type" = "application/json"
        ),
        body = jsonlite::toJSON(req_body, auto_unbox = TRUE),
        encode = "raw",
        httr::timeout(90)
      ),
      error = function(e) {
        net_err <<- conditionMessage(e)
        warning(paste0("Gemini Netzwerkfehler (Versuch ", attempt, "): ", net_err))
        NULL
      }
    )

    if (is.null(resp)) {
      if (attempt < max_attempts) {
        message(paste0("Gemini Timeout/Netzwerkfehler (", model_id, ") – warte 5s vor Retry..."))
        Sys.sleep(5)
        next
      }
      break
    }

    sc <- httr::status_code(resp)
    if (sc %in% c(429, 500, 502, 503, 504) && attempt < max_attempts) {
      wait_s <- attempt * 5
      message(paste0("Gemini HTTP ", sc, " (", model_id, ") – warte ", wait_s, "s vor Retry..."))
      Sys.sleep(wait_s)
      next
    }
    break
  }
  list(resp = resp, net_err = net_err)
}

# Schritt 6: Batch-Bewertung über Google Gemini API (Free Tier freundlich, inkl. Prio, Dubletten-Check & Modell-Fallback)
evaluate_items_gemini_batch <- function(pending_df, thematic_focus, api_key,
                                        model_id = "gemini-flash-lite-latest",
                                        fallback_models = c("gemini-3.1-flash-lite-preview", "gemini-flash-latest"),
                                        batch_size = 15) {
  n <- nrow(pending_df)
  if (n == 0) {
    return(list(
      results = data.frame(
        item_link = character(),
        llm_label = character(),
        llm_prio = character(),
        llm_begruendung = character(),
        stringsAsFactors = FALSE
      ),
      api_errors = character(),
      model_used = ""
    ))
  }

  if (is.null(api_key) || trimws(api_key) == "") {
    warning("GEMINI_API_KEY fehlt – Einträge werden nicht bewertet.")
    return(list(
      results = data.frame(
        item_link = pending_df$item_link,
        llm_label = rep("Fehler: API-Key fehlt", n),
        llm_prio = rep(NA_character_, n),
        llm_begruendung = rep("GEMINI_API_KEY nicht gesetzt", n),
        stringsAsFactors = FALSE
      ),
      api_errors = "GEMINI_API_KEY fehlt",
      model_used = ""
    ))
  }

  results_list <- vector("list", n)
  api_errors <- character()
  active_model <- model_id
  model_used <- ""
  batch_starts <- seq(1, n, by = batch_size)

  for (b_start in batch_starts) {
    b_end <- min(b_start + batch_size - 1, n)
    idx_range <- b_start:b_end

    batch_input <- lapply(seq_along(idx_range), function(k) {
      row_i <- idx_range[k]
      list(
        id = k,
        source = as.character(pending_df$source[row_i]),
        title = as.character(pending_df$item_title[row_i]),
        description = substr(as.character(pending_df$item_description[row_i]), 1, 1200)
      )
    })

    prompt_text <- paste0(
      "Du bist ein Regulatorik-Analyst für Finanzdienstleister.\n",
      "Themenfokus: ", thematic_focus, "\n\n",
      "Bewerte jeden der folgenden Einträge streng anhand des Themenfokus.\n",
      "Regeln:\n",
      "1. label: \"ja\" wenn relevant, sonst \"nein\".\n",
      "2. prio: Bei \"ja\" genau \"Hoch\" (dringend/direkte neue Vorgabe/kritische Lage) oder \"Mittel\" (relevant, aber weniger akut); bei \"nein\" leer \"\". Keine Themen-Tags ausgeben.\n",
      "3. Inhaltliche Dubletten im selben Batch (z. B. selbe Meldung von BSI und BMI oder deutsche + englische Version der Bundesbank): Nur den primären bzw. deutschsprachigen Eintrag als \"ja\" werten, die Dublette als \"nein\" mit Begründung \"Inhaltliche Dublette zu einem anderen Eintrag im selben Lauf.\".\n",
      "4. begruendung: max. 30 Wörter auf Deutsch.\n\n",
      "Antworte AUSSCHLIESSLICH mit einem JSON-Array im exakten Format:\n",
      "[{\"id\": 1, \"label\": \"ja\" oder \"nein\", \"prio\": \"Hoch\" oder \"Mittel\" oder \"\", \"begruendung\": \"...\"}]\n",
      "Jede übergebene id muss genau einmal vorkommen.\n\n",
      "Einträge:\n",
      jsonlite::toJSON(batch_input, auto_unbox = TRUE)
    )

    req_body <- list(
      contents = list(list(parts = list(list(text = prompt_text)))),
      generationConfig = list(
        temperature = 0.1,
        responseMimeType = "application/json"
      )
    )

    candidate_models <- unique(c(active_model, fallback_models))
    resp <- NULL
    net_err <- ""
    used_for_batch <- active_model
    should_fallback <- FALSE

    for (m_try in candidate_models) {
      call_res <- call_gemini_generate_content(m_try, req_body, api_key)
      resp <- call_res$resp
      net_err <- call_res$net_err
      used_for_batch <- m_try

      sc_try <- if (is.null(resp)) NA_integer_ else httr::status_code(resp)
      should_fallback <- is.null(resp) || (sc_try %in% c(404, 429, 500, 502, 503, 504))
      if (should_fallback) {
        message(paste0(
          "Gemini Modell '", m_try, "' fehlgeschlagen (",
          if (is.na(sc_try)) "Timeout/Netzwerk" else paste0("HTTP ", sc_try),
          ") – prüfe nächstes Fallback-Modell..."
        ))
        next
      }
      break
    }

    # Falls alle vorkonfigurierten Modelle fehlgeschlagen sind: ListModels automatisch abfragen
    if (should_fallback) {
      discovered_models <- setdiff(discover_gemini_flash_models(api_key), candidate_models)
      if (length(discovered_models) > 0) {
        for (m_disc in head(discovered_models, 2L)) {
          message(paste0("Auto-Discovery testet Gemini-Modell '", m_disc, "'..."))
          call_res <- call_gemini_generate_content(m_disc, req_body, api_key)
          resp <- call_res$resp
          net_err <- call_res$net_err
          used_for_batch <- m_disc
          sc_try <- if (is.null(resp)) NA_integer_ else httr::status_code(resp)
          should_fallback <- is.null(resp) || (sc_try %in% c(404, 429, 500, 502, 503, 504))
          if (!should_fallback) break
        }
      }
    }

    batch_labels <- rep("Fehler: API", length(idx_range))
    batch_prios <- rep(NA_character_, length(idx_range))
    batch_reasons <- rep("Unbekannter Fehler", length(idx_range))

    if (is.null(resp)) {
      batch_reasons <- rep("Netzwerk- oder Timeout-Fehler", length(idx_range))
      api_errors <- c(api_errors, paste0("Netzwerkfehler (", used_for_batch, "): ", substr(clean_text_field(net_err), 1, 120)))
    } else if (httr::status_code(resp) == 200) {
      active_model <- used_for_batch
      model_used <- used_for_batch
      message(paste0("Gemini Batch erfolgreich bewertet mit Modell '", used_for_batch, "'."))

      raw_txt <- httr::content(resp, "text", encoding = "UTF-8")
      parsed_resp <- tryCatch(jsonlite::fromJSON(raw_txt, simplifyVector = FALSE), error = function(e) NULL)
      model_txt <- tryCatch(parsed_resp$candidates[[1]]$content$parts[[1]]$text, error = function(e) NULL)

      if (!is.null(model_txt) && nzchar(model_txt)) {
        clean_json <- gsub("^\\s*```(?:json)?\\s*|\\s*```\\s*$", "", model_txt)
        parsed_items <- tryCatch(jsonlite::fromJSON(clean_json, simplifyDataFrame = TRUE), error = function(e) NULL)
        if (is.data.frame(parsed_items) && nrow(parsed_items) > 0 && "id" %in% names(parsed_items)) {
          has_prio <- "prio" %in% names(parsed_items)
          for (r_i in seq_len(nrow(parsed_items))) {
            k_id <- suppressWarnings(as.integer(parsed_items$id[r_i]))
            if (!is.na(k_id) && k_id >= 1 && k_id <= length(idx_range)) {
              lbl_val <- tolower(trimws(as.character(parsed_items$label[r_i])))
              if (!(lbl_val %in% c("ja", "nein"))) lbl_val <- "unbekannt"
              prio_val <- if (has_prio) trimws(as.character(parsed_items$prio[r_i])) else ""
              if (lbl_val == "ja") {
                if (tolower(prio_val) == "hoch") prio_val <- "Hoch" else prio_val <- "Mittel"
              } else {
                prio_val <- NA_character_
              }
              rsn_val <- trimws(as.character(parsed_items$begruendung[r_i]))
              if (is.na(rsn_val) || !nzchar(rsn_val)) rsn_val <- "Keine Begründung"
              batch_labels[k_id] <- lbl_val
              batch_prios[k_id] <- prio_val
              batch_reasons[k_id] <- rsn_val
            }
          }
        } else {
          batch_labels <- rep("Fehler: Parsing", length(idx_range))
          batch_reasons <- rep("Gemini-JSON konnte nicht geparst werden", length(idx_range))
          api_errors <- c(api_errors, "Gemini-JSON Parsing fehlgeschlagen")
        }
      } else {
        batch_labels <- rep("Fehler: API", length(idx_range))
        batch_reasons <- rep("Leere Gemini-Antwort", length(idx_range))
        api_errors <- c(api_errors, "Leere Gemini-Antwort")
      }
    } else {
      sc <- httr::status_code(resp)
      err_txt <- substr(httr::content(resp, "text", encoding = "UTF-8"), 1, 600)
      warning(paste0("Gemini API Fehler (", sc, ", Modell '", used_for_batch, "'): ", err_txt))
      api_errors <- c(api_errors, paste0("Gemini HTTP ", sc, " (", used_for_batch, ")"))
      if (sc == 429) {
        batch_labels <- rep("Fehler: Rate Limit", length(idx_range))
        batch_reasons <- rep("Gemini Rate Limit erreicht (429)", length(idx_range))
      } else {
        batch_labels <- rep("Fehler: API", length(idx_range))
        batch_reasons <- rep(paste0("Gemini HTTP ", sc), length(idx_range))
      }
    }

    for (k in seq_along(idx_range)) {
      row_i <- idx_range[k]
      results_list[[row_i]] <- data.frame(
        item_link = pending_df$item_link[row_i],
        llm_label = batch_labels[k],
        llm_prio = batch_prios[k],
        llm_begruendung = batch_reasons[k],
        stringsAsFactors = FALSE
      )
    }

    if (b_end < n) Sys.sleep(2)
  }

  list(results = bind_rows(results_list), api_errors = unique(api_errors), model_used = model_used)
}

# Schritt 7: E-Mail-Versand über Brevo API (inkl. Retry-Logik)
send_brevo_email <- function(html_body, subject, from_email, to_email_string,
                             brevo_api_key, sender_name = "RegMon Service") {
  if (is.null(brevo_api_key) || !nzchar(trimws(brevo_api_key)) ||
      is.null(from_email) || !nzchar(trimws(from_email)) ||
      is.null(to_email_string) || !nzchar(trimws(to_email_string))) {
    warning("Brevo-Konfiguration unvollständig – E-Mail-Versand übersprungen.")
    return(list(success = FALSE, status_code = NA, error = "Fehlende Brevo-Zugangsdaten"))
  }

  to_emails <- stringr::str_split(to_email_string, ",\\s*")[[1]]
  to_list <- lapply(to_emails[nzchar(trimws(to_emails))], function(email) list(email = trimws(email)))

  email_data <- list(
    sender = list(name = sender_name, email = trimws(from_email)),
    to = to_list,
    subject = subject,
    htmlContent = html_body
  )

  for (attempt in 1:3) {
    if (attempt > 1) {
      message(paste0("Brevo Retry ", attempt, "/3 nach 10 Sekunden..."))
      Sys.sleep(10)
    }

    res <- tryCatch({
      response <- httr::POST(
        url = "https://api.brevo.com/v3/smtp/email",
        httr::add_headers(
          "api-key" = trimws(brevo_api_key),
          "Content-Type" = "application/json"
        ),
        body = jsonlite::toJSON(email_data, auto_unbox = TRUE),
        encode = "raw",
        httr::timeout(30)
      )
      sc <- httr::status_code(response)
      if (sc %in% c(200, 201)) {
        resp_body <- httr::content(response, "text", encoding = "UTF-8")
        message("Brevo API: SUCCESS (Status ", sc, ") ", substr(clean_text_field(resp_body), 1, 200))
        list(success = TRUE, status_code = sc)
      } else {
        err_msg <- httr::content(response, "text", encoding = "UTF-8")
        message(paste0("Brevo API: FAILED mit Status ", sc, ": ", err_msg))
        list(success = FALSE, status_code = sc, error = err_msg)
      }
    }, error = function(e) {
      message("Brevo API Fehler: ", e$message)
      list(success = FALSE, status_code = NA, error = e$message)
    })

    if (isTRUE(res$success)) return(res)
  }

  list(success = FALSE, status_code = NA, error = "Brevo-Versand nach 3 Versuchen fehlgeschlagen")
}
