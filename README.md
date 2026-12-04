# RegMon – Regulatorischer KI-Monitor

RegMon automatisiert und optimiert die Überwachung neuer Regulatorik- und Compliance-Meldungen mithilfe von KI-gestützten Relevanzbewertungen. Das Tool wurde entwickelt, um Fachexperten und Entscheidungsträger in der Finanzdienstleistungsbranche (z. B. im Risikomanagement und in der IT-Compliance mit Schwerpunkt DORA & NIS2) täglich mit kuratierten, priorisierten Updates zu versorgen.

<p align="center">
  <img src="assets/regmon-email-preview.png" alt="Beispiel einer RegMon E-Mail-Ausgabe (IT-Compliance)" width="640" />
</p>

### Kernfunktionen
* **Quellenabruf (17 Feeds):** Ruft täglich regulatorische RSS-/Atom-Feeds u. a. von BaFin, Bundesbank, BSI, EBA, EZB (Banking Supervision), ESMA, BIS, BMI, BMJV und BMWE ab – robust gegen Timeouts und Formatunterschiede.
* **KI-Klassifizierung & Priorisierung:** Bewertet neue Meldungen im Batch auf Relevanz (`ja` / `nein`), vergibt Prioritäten (`Hoch` / `Mittel`), erkennt inhaltliche Dubletten im selben Lauf und liefert eine prägnante deutsche Begründung.
* **Resiliente Modell-Steuerung:** Nutzt die Google Gemini API inkl. automatischer Fallback-Kette und dynamischer Modell-Erkennung (`ListModels`) bei Überlastung oder Modellwechseln.
* **HTML-Newsletter & System-Health:** Erstellt einen strukturierten HTML-E-Mail-Bericht inkl. KI-Hinweis, Statusübersicht (`Feeds OK`, `API-Fehler`) und unaufdringlicher Warnbox im Footer.
* **Vollautomatischer Betrieb:** Läuft täglich als Morgen-Briefing via GitHub Actions (zusätzlich manuell mit flexiblem Rückblick-Fenster `lookback_days` auslösbar) und pflegt eine deduplizierte CSV-Historie.
* **Flexibler Themenfokus:** Die fachliche Ausrichtung (z. B. IT-Compliance, ESG, Aufsichtsrecht) lässt sich über eine zentrale Prompt-Beschreibung und Feed-Liste schnell anpassen.

### Verwendete Technologien
* **R** (`httr`, `xml2`, `dplyr`, `lubridate`, `jsonlite`, `stringr`, `readr`): Feed-Abruf, Parsing, Historienverwaltung und HTML-Generierung
* **Google Gemini API:** Batch-Klassifizierung, Priorisierung und Kurzbegründung inkl. Multi-Modell-Fallback
* **Brevo API:** Zuverlässiger transaktionaler E-Mail-Versand mit Retry-Logik
* **GitHub Actions:** Zeitgesteuerte Ausführung (`schedule` & `workflow_dispatch`) und persistente Historie

### Projektstruktur
* `R/regmon_core_gem261127.R` – Wiederverwendbare Kernlogik (RSS/Atom-Parser, Historien-Merge, Gemini-Batching, HTML-Report, Brevo-Versand)
* `IT-Compliance/regmon_itcompliance_gem261127.R` – Fachkonfiguration (Themenfokus DORA/NIS2, 17 Feed-URLs, CLI-Einstiegspunkt)
* `.github/workflows/regmon-daily_itcompliance_gem261127.yml` – Automatisierter GitHub-Actions-Workflow (benötigte Secrets: `GEMINI_API_KEY`, `BREVO_API_KEY`, `EMAIL_ADDRESS`, `EMAIL_RECIPIENTS_IT`)

---

# English Version

## RegMon – AI-Powered Regulatory Monitor

RegMon automates and streamlines the monitoring of regulatory and compliance news using LLM-based relevance evaluations. Designed for domain experts and decision-makers in financial services (e.g., risk management and IT compliance with a focus on DORA and NIS2), it delivers curated, prioritized daily briefings straight to the inbox.

### Core Features
* **Multi-Source Feed Ingestion (17 Feeds):** Fetches daily regulatory RSS/Atom feeds from authorities including BaFin, Deutsche Bundesbank, BSI, EBA, ECB Banking Supervision, ESMA, BIS, BMI, BMJV, and BMWE using a resilient `httr`/`xml2` parser.
* **AI Classification & Prioritization:** Evaluates newly published items in batches (`yes` / `no`), assigns priority levels (`High` / `Medium`), deduplicates overlapping announcements within a run, and generates concise justifications.
* **Resilient Model Routing:** Connects to the Google Gemini API with automatic retry handling, multi-model fallback, and dynamic `ListModels` discovery to handle rate limits, overload, or model deprecations gracefully.
* **HTML Digest & Health Monitoring:** Generates a clean HTML email report complete with an AI disclaimer, feed/API health summary, and a footer warning box if any source timed out.
* **Fully Automated Pipeline:** Runs daily via GitHub Actions (plus manual `workflow_dispatch` with configurable `lookback_days`) and maintains a deduplicated CSV history.
* **Easy Domain Adaptation:** The monitoring scope (e.g., IT compliance, ESG, prudential regulation) can be reconfigured quickly via the thematic focus prompt and feed list.

### Technologies Used
* **R** (`httr`, `xml2`, `dplyr`, `lubridate`, `jsonlite`, `stringr`, `readr`): Feed retrieval, XML parsing, history management, and HTML report generation
* **Google Gemini API:** Batch relevance classification, prioritization, and concise summaries with automatic model fallback
* **Brevo API:** Transactional HTML email delivery with retry handling
* **GitHub Actions:** Scheduled daily execution and automated history persistence
