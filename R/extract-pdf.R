#' Analysiert eine PDF-Datei auf Merkmale eines wissenschaftlichen Artikels
#'
#' Liest eine PDF-Datei ein, prüft anhand von Heuristik (DOI, typische Abschnitte),
#' ob es sich um einen wissenschaftlichen Artikel handelt, und extrahiert
#' Metadaten sowie Kernsektionen (Abstract, Discussion, Conclusions).
#'
#' @param pdf_path \code{character}. Der Dateipfad zur zu analysierenden PDF-Datei.
#'
#' @details
#' Die Identifikation als wissenschaftlicher Artikel erfolgt über folgende Heuristik:
#' \enumerate{
#'   \item Vorhandensein einer gültigen DOI (in den PDF-Metadaten oder im Text).
#'   \item Gleichzeitiges Vorhandensein eines Abstracts (oder einer Zusammenfassung)
#'         sowie einer Einleitung (Introduction) oder eines Literaturverzeichnisses (References).
#' }
#' Abschnitte wie Abstract, Discussion und Conclusions werden über reguläre
#' Ausdrücke extrahiert. Sollte eine Sektion nicht gefunden werden, liefert
#' die Funktion für das entsprechende Feld einen leeren Zeichenstring (\code{""}) zurück.
#'
#' @return Eine benannte Liste (\code{list}) mit folgenden Elementen:
#' \item{file_name}{\code{character}. Der reine Dateiname ohne Verzeichnispfad.}
#' \item{is_article}{\code{logical}. \code{TRUE}, wenn das Dokument als wissenschaftlicher Artikel klassifiziert wurde.}
#' \item{doi}{\code{character}. Die extrahierte DOI oder \code{""}, falls keine gefunden wurde.}
#' \item{abstract}{\code{character}. Der extrahierte Abstract-Text oder \code{""}.}
#' \item{discussion}{\code{character}. Der extrahierte Diskussionsteil oder \code{""}.}
#' \item{conclusions}{\code{character}. Das extrahierte Fazit / die Schlussfolgerung oder \code{""}.}
#' \item{metadata}{Eine Liste mit Metadaten aus dem PDF-Header (\code{title}, \code{author}, \code{pages}, \code{created}).}
#' \item{full_text}{\code{character}. Der vollständige, seitenweise zusammengefügte Text der PDF-Datei.}
#'
#' @importFrom pdftools pdf_info pdf_text
#' @importFrom stringr str_extract str_remove str_detect str_match str_squish str_split
#' @importFrom dplyr coalesce
#' @importFrom rlang %||%
#' @importFrom magrittr %>%
#' @importFrom utils head
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' #library(pdftools)
#' #library(stringr)
#' #library(dplyr)
#'
#' # Einzelne PDF analysieren
#' res <- analyze_pdf_article("pfad/zur/studie.pdf")
#'
#' if (res$is_article) {
#'   cat("DOI gefunden:", res$doi, "\n")
#'   cat("Abstract:", res$abstract, "\n")
#' }
#' }

analyze_pdf_article <- function(pdf_path,
                                use.llm = FALSE,
                                model = "default",
                                ...) {
  rslt<- NULL
  # --- 1. Datei laden & Metadaten extrahieren ---
  if (!file.exists(pdf_path)) {
    stop("Die angegebene Datei existiert nicht.")
  }

  info <- pdf_info(pdf_path)
  pages_text <- pdf_text(pdf_path)

  full_text <- paste(pages_text, collapse = "\n")
  first_pages <- paste(pages_text[1:min(2, length(pages_text))], collapse = "\n")

  # --- 2. DOI-Extraktion ---
  doi_pattern <- "10\\.\\d{4,9}/[-._;()/:A-Za-z0-9]+"

  meta_string <- paste(unlist(info$keys), collapse = " ")
  doi_meta <- str_extract(meta_string, doi_pattern)

  doi_text <- str_extract(first_pages, doi_pattern)
  if (is.na(doi_text)) {
    doi_text <- str_extract(full_text, doi_pattern)
  }

  doi <- coalesce(doi_meta, doi_text)
  if (!is.na(doi)) {
    doi <- str_remove(doi, "[\\.,;\\)]+$")
  }

  # --- 3. Identifikation als wissenschaftlicher Artikel ---
  has_doi      <- !is.na(doi)
  has_abstract <- str_detect(first_pages, "(?i)\\b(abstract|zusammenfassung)\\b")
  has_intro    <- str_detect(full_text, "(?i)\\b(introduction|einleitung)\\b")
  has_refs     <- str_detect(full_text, "(?i)\\b(references|literaturverzeichnis|bibliography)\\b")

  is_article <- has_doi || (has_abstract && (has_intro || has_refs))

  # --- 4. Hilfsfunktion zur Sektionsextraktion ---
  extract_section <- function(text, start_regex, end_regex) {
    pattern <- paste0("(?i)", start_regex, "([\\s\\S]*?)", "(?=", end_regex, ")")
    match <- str_match(text, pattern)

    if (!is.na(match[1, 2])) {
      cleaned <- str_squish(match[1, 2])
      if (nchar(cleaned) > 0) return(cleaned)
    }
    return("")
  }

  # --- 5. Extraktion: Abstract, Discussion & Conclusions ---
  abstract_text   <- ""
  discussion_text <- ""
  conclusion_text <- ""

  if (is_article) {

    # a) Abstract
    if (has_abstract) {
      abstract_pattern <- paste0(
        "(?i)\\b(?:abstract|zusammenfassung)\\b[:\\.\\s\\n]*",
        "([\\s\\S]*?)",
        "(?=\\n\\s*(?:1\\.?\\s*Introduction|Introduction|1\\.?\\s*Einleitung|Einleitung|",
        "Keywords|Key\\s*words|Schlüsselwörter|Background|\\n\\n[A-Z0-9]))"
      )
      match_abs <- str_match(first_pages, abstract_pattern)

      if (!is.na(match_abs[1, 2])) {
        abstract_text <- str_squish(match_abs[1, 2])
      } else {
        # Fallback: Ersten ~200 Wörter nach dem Begriff
        split_text <- str_split(first_pages, "(?i)\\b(?:abstract|zusammenfassung)\\b", n = 2)[[1]]
        if (length(split_text) > 1) {
          abstract_text <- split_text[2] %>%
            str_squish() %>%
            str_split("\\s+") %>%
            .[[1]] %>%
            head(200) %>%
            paste(collapse = " ")
        }
      }
    }

    # b) Discussion / Diskussion (auch "Results and Discussion")
    disc_start <- "(?:\\n|^)\\s*(?:\\d+\\.?\\s*)?(?:results\\s+and\\s+discussion|discussion|diskussion)\\b[:\\.\\s\\n]*"
    disc_end   <- "(?:\\n\\s*(?:(?:\\d+\\.?\\s*)?(?:conclusions?|conclusion|schlussfolgerung|fazit|acknowledg?ments?|danksagung|references|literaturverzeichnis|bibliography|methods|materials\\s+and\\s+methods))|\\Z)"

    discussion_text <- extract_section(full_text, disc_start, disc_end)

    # c) Conclusion / Conclusions / Fazit / Schlussfolgerung
    conc_start <- "(?:\\n|^)\\s*(?:\\d+\\.?\\s*)?(?:conclusions?|conclusion|schlussfolgerung|fazit)\\b[:\\.|\\s\\n]*"
    conc_end   <- "(?:\\n\\s*(?:(?:\\d+\\.?\\s*)?(?:acknowledg?ments?|danksagung|references|literaturverzeichnis|bibliography|declarations|competing\\s+interests|conflict\\s+of\\s+interest|supplementary))|\\Z)"

    conclusion_text <- extract_section(full_text, conc_start, conc_end)
  }






  # --- 6. RÜCKGABE ---
 rslt <-  list(
    file_name   = basename(pdf_path),
    is_article  = is_article,
    doi         = if (is.na(doi)) "" else doi,
    abstract    = abstract_text,
    discussion  = discussion_text,
    conclusions = conclusion_text,

    metadata    = list(
      title    = info$keys$Title %||% "",
      author   = info$keys$Author %||% "",
      pages    = info$pages,
      created  = info$created
    )

  )

 if (use.llm) {
   rslt$excerpt <- llm_excerpt(rslt, model = model)
 }
 rslt
}





#' Excerpt with LLm
#'
#' @param text Text
#' @param system_prompt  Exampel: system_prompt = "You are a biostatistical editor. Summarize the provided abstract concisely.
#' Output ONLY the summary.",
#' @param bullet_points default Text 1
#' @param model "llama3.2",
#' @param echo,api_args,seed,temperature  to ellmer::chat_ollama
#' @param ... to ellmer::chat_ollama
#'
#' @returns character
#' @export
#' @importFrom ellmer chat_ollama models_ollama
#'
#' @examples
#' \dontrun{
#' #library(pdftools)
#' #library(stringr)
#' #library(dplyr)
#' #require(ellmer)
#'
#' file <- "nutrients-13-02776.pdf"
#'
#' ellmer::models_ollama()
#' wirnitzer   <- analyze_pdf_article(file, use.llm=TRUE, model= "llama3.2")
#'  add_reference(wirnitzer$doi, bib_file = "bibliography-2.bib")
#'  cat(wirnitzer$excerpt)
#' }
llm_excerpt<- function(text,
                       system_prompt = NULL,
                       bullet_points = TRUE,
                       model = "llama3.2",
                       echo	="none",
                       seed = 0815,
                       temperature = 0.1,
                       #
                       #
                       # Steuert die Zufälligkeit/Kreativität der Wortwahl
                       api_args = list(# keep_alive = 0, Entlädt das Modell sofort nach der Antwort aus dem VRAM
                                       temperature    = temperature,    #   temperature    = 0 Strenge Faktengetreuheit ohne Zufall
                                       seed           = seed,   # Exakte Reproduzierbarkeit der Ausführung
                                       num_ctx        = 8192,   # Erweitertes Kontextfenster für lange Texte
                                       num_predict    = 250,    # Begrenzung der Antwortlänge (ca. 180-200 Wörter)
                                       repeat_penalty = 1.15    # Leichte Strafe für Wortwiederholungen
                                       ) ,
                       ...
){

system_prompt_str1  <-
"Role: You are a scientific editor specializing in concise study synthesis.

Task: Summarize the provided scientific abstract using this exact structure:
- Objective: Core question/goal (1 sentence)
- Key Findings: Main results (max 2 bullet points)
- Conclusion: Main takeaway (1 sentence)

Rules & Style:
- Output ONLY the structured summary.
- NEVER include conversational introductions or intros like 'Here is a summary'.
- Use plain, direct language with short sentences and zero filler words.
- Match the language of the input text."



system_prompt_str2 <-
"Role: You are a scientific editor.

Task: Summarize the provided abstract in 3-4 short, plain-language sentences covering: 1) Purpose, 2) Main finding, 3) Practical implication.

Rules:
- Output ONLY the summary text. Absolutely no conversational intro or outro.
- Max 80 words total.
- Keep sentences short and direct.
- Preserve key numbers or statistical findings.
"

if (is.null(prompt)) {
  if (bullet.points) {
    system_prompt <- system_prompt_str1
  }
  else{
    system_prompt <- system_prompt_str2
  }
}
my_models <- ellmer::models_ollama()

if (!(model %in% my_models$id)) {
  my_models <- my_models[order(my_models$size, decreasing = FALSE), ]
  model  <- my_models$id[1]
}

cat("\nIm using LLM-Model: ", model, "\n", "It will take some time ...")
start_time <- Sys.time()

chat_1 <-
  ellmer::chat_ollama(
    model = model,
    system_prompt = system_prompt,
    echo = echo,
    # Entlädt das Modell sofort nach der Antwort aus dem VRAM
    api_args = api_args,
    ...
  )

if (text$is_article) {
  antwort <- chat_1$chat(text$abstract)
  antwort <- paste0(
    "\nDOI:",  text$doi,
    "\n",  text$metadata$title,
    "\n\n",  antwort,
    " [Text generation is performed by: ", model, "]\n"
  )

} else {
  antwort <- chat_1$chat(text)

}

end_time <- Sys.time()

end_time - start_time
cat("- Ok I'm finished.", round(as.numeric(end_time - start_time), 2), "sec\n\n")
antwort

}

 # ellmer::models_ollama()
 #
 # file <- "C:/Users/wpete/luckycloud/1_Projekte/002-NURMI/NURMI-3/Docs/nutrients-13-02776.pdf"
 #
 #
 # # Wirnitzer2021 <- analyze_pdf_article(file, use.llm = TRUE,, model = "qwen2.5:3b")
 #   Wirnitzer2021 <- analyze_pdf_article(file, use.llm = TRUE,, model = "llama3.2")
 # # Wirnitzer2021 <- analyze_pdf_article(file, use.llm = TRUE,, model = "llama3.1:8b")
 #
 #
 #
 # #add_reference(Wirnitzer2021$doi, bib_file = "bibliography-2.bib")
 #  cat(Wirnitzer2021$excerpt)




