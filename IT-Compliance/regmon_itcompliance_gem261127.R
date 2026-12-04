# IT-Compliance/regmon_itcompliance_gem261127.R
# Einstiegspunkt für das IT-Compliance-Monitoring (Cloud via GitHub Actions oder lokal/RStudio)
# Modi:
#   Rscript IT-Compliance/regmon_itcompliance_gem261127.R run     -> Vollständiger Lauf (Feeds, Gemini Batch, CSV, Brevo E-Mail)
#   Rscript IT-Compliance/regmon_itcompliance_gem261127.R fetch   -> Feeds laden, Historie aktualisieren, pending_items_gem261127.json schreiben
#   Rscript IT-Compliance/regmon_itcompliance_gem261127.R report  -> evaluated_items_gem261127.json einpflegen, latest_report_gem261127.html erzeugen

# Sicherstellen, dass relative Pfade unabhängig vom aktuellen Working Directory funktionieren
full_args <- commandArgs(trailingOnly = FALSE)
file_arg <- full_args[grepl("^--file=", full_args)]
if (length(file_arg) > 0) {
  script_dir <- dirname(normalizePath(sub("^--file=", "", file_arg[1]), mustWork = FALSE))
  repo_root <- normalizePath(file.path(script_dir, ".."), mustWork = FALSE)
  if (file.exists(file.path(repo_root, "R", "regmon_core_gem261127.R"))) {
    setwd(repo_root)
  }
} else if (!file.exists("R/regmon_core_gem261127.R") && file.exists("../R/regmon_core_gem261127.R")) {
  setwd("..")
}

source("R/regmon_core_gem261127.R", encoding = "UTF-8")

# ---- Konfiguration IT-Compliance ----
historic_file       <- "regulatory_news_history_itcompliance_gem261127.csv"
pending_json_path   <- "IT-Compliance/pending_items_gem261127.json"
evaluated_json_path <- "IT-Compliance/evaluated_items_gem261127.json"
output_html_path    <- "IT-Compliance/latest_report_gem261127.html"
output_meta_path    <- "IT-Compliance/latest_report_meta_gem261127.json"

env_model <- trimws(Sys.getenv("GEMINI_MODEL_ID", unset = ""))
gemini_model_id <- if (nzchar(env_model)) env_model else "gemini-flash-lite-latest"
gemini_fallback_models <- c("gemini-3.1-flash-lite-preview", "gemini-flash-latest")

env_lookback <- suppressWarnings(as.integer(Sys.getenv("REGMON_LOOKBACK_DAYS", unset = "")))
lookback_days <- if (!is.na(env_lookback) && env_lookback >= 0) env_lookback else 1

env_recipients <- trimws(Sys.getenv("EMAIL_RECIPIENTS_IT", unset = ""))
email_recipients <- if (nzchar(env_recipients)) env_recipients else "recipient@example.com"

report_title       <- "RegMon: Regulatorik-Update (IT-Compliance)"
report_focus_label <- "IT-Compliance für Finanzdienstleister mit Schwerpunkt auf DORA und NIS2."

thematic_focus <- paste0(
  "Regulatorische Entwicklungen und neue Vorgaben in den Bereichen Informationssicherheit und IT-Security, ",
  "insbesondere Cybersicherheit, Datenintegrität und Business Continuity Management, die für Finanzdienstleister ",
  "(primär Banken) relevant sind. Der Fokus liegt auf der Bewertung der Auswirkungen dieser Regelwerke ",
  "(wie DORA und dem zukünftigen NIS2-Gesetz) auf Compliance, Risikomanagement, IT-Governance und die operative ",
  "Umsetzung bei unseren Kunden. Ziel ist es, Beratungsbedarfe und Handlungsempfehlungen für unsere Finanzkunden ",
  "zu identifizieren. Warnmeldungen der BaFin sind dabei nur interessant, wenn tatsächlich ein Gesetzesvorhaben ",
  "oder eine Regulatorik direkt damit verknüpft ist."
)

# 17 geprüfte, funktionierende RSS-Feeds (inkl. neuer BaFin-URL)
rss_feeds_with_sources <- list(
  list(url = "https://www.eba.europa.eu/news-press/news/rss.xml", source = "EBA"),
  list(url = "https://www.bundesbank.de/service/rss/de/633290/feed.rss", source = "Bundesbank"),
  list(url = "https://www.bundesbank.de/service/rss/de/633278/feed.rss", source = "Bundesbank"),
  list(url = "https://www.bundesbank.de/service/rss/de/800838/feed.rss", source = "Bundesbank"),
  list(url = "https://www.bundesbank.de/service/rss/de/633286/feed.rss", source = "Bundesbank"),
  list(url = "https://www.bundesbank.de/service/rss/de/633302/feed.rss", source = "Bundesbank"),
  list(url = "https://www.bafin.de/DE/service/rss/_function/rssnewsfeed.xml?nn=150166", source = "BaFin"),
  list(url = "https://www.bankingsupervision.europa.eu/rss/press.html", source = "ECB"),
  list(url = "https://www.bankingsupervision.europa.eu/rss/pub.html", source = "ECB"),
  list(url = "https://www.bankingsupervision.europa.eu/rss/speeches.html", source = "ECB"),
  list(url = "https://www.esma.europa.eu/rss.xml", source = "ESMA"),
  list(url = "https://www.bis.org/doclist/all_pressrels.rss", source = "BIS"),
  list(url = "https://www.bmi.bund.de/DE/service/rss-newsfeed/function/rssnewsfeed-neue-inhalte.xml", source = "BMI"),
  list(url = "https://www.bmjv.de/SiteGlobals/Functions/RSSNewsfeed/DE/RSSNewsfeed/RSSNewsfeedGesetzgebungsverfahren.xml", source = "BMJV"),
  list(url = "https://www.bmjv.de/SiteGlobals/Functions/RSSNewsfeed/DE/RSSNewsfeed/RSSNewsfeedPressemitteilungen.xml", source = "BMJV"),
  list(url = "https://www.bundeswirtschaftsministerium.de/SiteGlobals/BMWI/Functions/RSSFeed/DE/RSSFeed-DigitaleWelt.xml", source = "BMWE"),
  list(url = "https://www.bsi.bund.de/SiteGlobals/Functions/RSSFeed/RSSNewsfeed/RSSNewsfeed_Presse_Veranstaltungen.xml", source = "BSI")
)

# ---- CLI-Ausführung ----
args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1) tolower(args[1]) else "run"

if (mode == "run") {
  fetch_res <- fetch_rss_feeds(rss_feeds_with_sources)
  df <- load_and_merge_history(historic_file, fetch_res$items)
  pending_df <- get_pending_items_df(df, lookback_days = lookback_days)
  message(paste0("Zu bewertende Einträge (Lookback=", lookback_days, " Tag(e)): ", nrow(pending_df)))

  evaluated_links <- character()
  api_errors <- character()
  model_used <- ""
  if (nrow(pending_df) > 0) {
    eval_res <- evaluate_items_gemini_batch(
      pending_df = pending_df,
      thematic_focus = thematic_focus,
      api_key = Sys.getenv("GEMINI_API_KEY", unset = ""),
      model_id = gemini_model_id,
      fallback_models = gemini_fallback_models
    )
    api_errors <- eval_res$api_errors
    model_used <- eval_res$model_used
    res <- apply_evaluations_to_df(df, eval_res$results)
    df <- res$df
    evaluated_links <- res$evaluated_links
    save_history_csv(df, historic_file)
  }

  health_info <- list(
    feeds_total = fetch_res$health$feeds_total,
    feeds_ok = fetch_res$health$feeds_ok,
    failed_feeds = fetch_res$health$failed_feeds,
    api_errors = api_errors,
    model_used = model_used
  )

  meta <- generate_html_report(
    df = df,
    evaluated_links = evaluated_links,
    output_html_path = output_html_path,
    output_meta_path = output_meta_path,
    report_title = report_title,
    report_focus_label = report_focus_label,
    lookback_days = lookback_days,
    recipients = email_recipients,
    health = health_info
  )

  # E-Mail immer versenden (auch bei 0 relevanten Treffern)
  brevo_res <- send_brevo_email(
    html_body = meta$html_body,
    subject = meta$subject,
    from_email = Sys.getenv("EMAIL_ADDRESS", unset = ""),
    to_email_string = email_recipients,
    brevo_api_key = Sys.getenv("BREVO_API_KEY", unset = "")
  )

  message(paste0(
    "RUN_DONE evaluated=", meta$evaluated_count,
    " relevant=", meta$relevant_count,
    " email_sent=", isTRUE(brevo_res$success)
  ))
} else if (mode == "fetch") {
  # Veraltete Bewertungen vom vorherigen Lauf entfernen, damit report immer sauber bleibt
  if (file.exists(evaluated_json_path)) unlink(evaluated_json_path)
  fetch_res <- fetch_rss_feeds(rss_feeds_with_sources)
  df <- load_and_merge_history(historic_file, fetch_res$items)
  pending_count <- export_pending_items(df, pending_json_path, thematic_focus, lookback_days = lookback_days)
  message(paste0("FETCH_DONE pending=", pending_count))
} else if (mode == "report") {
  res <- merge_evaluations_and_save(historic_file, evaluated_json_path)
  meta <- generate_html_report(
    df = res$df,
    evaluated_links = res$evaluated_links,
    output_html_path = output_html_path,
    output_meta_path = output_meta_path,
    report_title = report_title,
    report_focus_label = report_focus_label,
    lookback_days = lookback_days,
    recipients = email_recipients
  )
  message(paste0("REPORT_DONE evaluated=", meta$evaluated_count, " relevant=", meta$relevant_count))
} else {
  stop(paste0("Unbekannter Modus '", mode, "'. Erlaubt sind: run, fetch, report"))
}
