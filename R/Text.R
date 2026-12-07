#' Text Ausgabe
#'
#' Ausgabe von \code{Text()} und Ueberschriften. \code{Head} ist dabei eine
#' Kopie von \code{Text} mit
#' dem Parameter \code{style = 2}
#' @param x Objekt dataframe, liste, vector
#' @param ... one or more R objects, to be converted to character vectors.
#' @param style 0 = p oder normaler Text 2 = h2 also Ueberschrift bei
#' Consolen-Ausgabe
#' @param char ist nicht zu Verwenden Text Trennzeichen bei Consolen-Ausgabe
#' @param output Abrage nach dem Ausgabeformat  which_output()
#' @return Vector
#' @name Text
#' @export
#' @examples
#'
#' \dontrun{
#' #library(stp25)
#' #Projekt("html")
#' Head("Ueberschrift") ## HR=2
#'
#' Text("hallo", "ich bin ein Test")
#' ###plot(sin, -pi, 2*pi,main="Sinus")
#' ###HTMLplot( Caption="Look at this curve!")
#' #End()
#' }
Text <- function(x, ...) {
  UseMethod("Text")
}


#' @rdname Text
#'
#' @export
Text.default<- function(x, ...){
  print(class(x))
}


#' @rdname Text
#'
#' @export
#'
#' @examples
#' # Text_md Konvertierung zu HTML (als String)
#' input <- "
#' Nachfolgend sind die Freitextantworten den Modulen aus der Tabelle zugeordnet und in **positive Aspekte**, **Kritikpunkte** und **Schlüsselbegriffe** verdichtet. Die Analyse basiert auf den vorliegenden Freitextkommentaren.
#'
#' ## 1. Skills-Training (Notfallsonographiekurs)
#'
#' ### Positive Kommentare
#' * Hoher Praxisbezug.
#' * Sono-Theoriekurs wird ausdrücklich gelobt.
#' * Wunsch nach Ausbau statt Reduktion.
#'
#'
#' | a | b | c |
#' |---|---|---|
#' |  1|  2|  3|
#' |  4|  5|  6|
#' |  7|  8|  9|
#'
#' "
#'
#' Text_md(input)
#'
Text_md <- function(x, ...) {
UseMethod("Text_md")
}


#' @rdname Text
#'
#' @export
Text_md.default<- function(x, ...){
  print(class(x))
}

#' @rdname Text
#'
#' @export
Text_md.character <- function(x,
                    output = which_output()) {
  if (output == "html") {
    HTML_DIF(markdown::mark_html(text = x, template = FALSE))
  }
  else if (output == "markdown" | output == "markdown_html") {
    #  not tested
    markdown::mark_html(text = x, template = FALSE)
  }
  else if (output == "save_as_md") {
    cat("\n\n",
        x,
        "\n\n",
        file = HTMLGetFile(),
        sep = "",
        append = TRUE)
  }
  else{
    cat("\n\n", x, "\n\n", sep = "")
  }
}
#' @rdname Text
#'
#' @export
Text_md.data.frame <- function(x,
                      caption = NULL,
                      note = NULL,
                     # frmt_factor = "**",
                     # frmt_header = "**",
                     # prfx_in = "↳ ",
                     # add_info = FALSE,
                     # echo =TRUE,
                      ...) {
  if (is.null(caption)) caption <- attr(x, "caption")
  if (is.null(note))    note    <- attr(x, "note")
  cap_text <- paste(c(caption, note), collapse = " ")

  tbl <- paste(
    knitr::kable(x, format = "pipe", align = "l", ...),
    collapse = "\n")

  if (nchar(cap_text) > 0) {
    tbl <- paste(tbl, paste0("\n\n: ", cap_text), sep = "")
  }

  Text_md.character(tbl)
}





#' @rdname Text
#'
#' @export
Text.character <- function(...,
                 style = 0,
                 char = "-",
                 output = which_output()) {

  # report_html <- function(msg) {
  #   if (is.null(msg))
  #     msg <- ""
  #   if (is.vector(msg)) {
  #     msg <- unlist(msg)  #-Zeilenumbrueche
  #     msg <- gsub("\\n", "<BR>", msg)
  #   } else
  #     stop("msg must be of type vector")
  #   if (style == 0 | style == "p") {
  #     HTML_P(msg)
  #   }
  #   else{
  #     HTML_default(paste("\n <h", style, "> ", msg, "</h", style, ">\n", sep = ""))
  #     }
  # }

  report_txt <- function(msg = NULL) {
    if (is.null(msg))
      msg <- ""
    if (is.vector(msg)) {
      msg <- unlist(msg)
      msg <- strsplit(msg, "\\n")  #-Zeilenumbr?che
      msg <- unlist(msg)
    } else {
      stop("msg must be of type vector")
    }

    char <- substr(char, 1, 1)
    underlined <- function(arg) {
      c(arg, paste(rep(char, max(nchar(
        msg
      ))), collapse = ""))
    }
    border <- function(arg) {
      n <- length(msg)
      ml <- max(nchar(msg))
      space <- paste(rep(" ", ml), collapse = "")
      line <- paste(rep(char, ml + 4), collapse = "")
      msg <-
        paste(msg, substr(rep(space, n), rep(1, n), ml - nchar(msg)), sep = "")
      c(line, paste(char, msg, char), line)
    }
    sfun <- list(underlined = underlined, border = border)


    if (is.numeric(style) &&
        length(style) == 1 && any(style == 1:length(sfun)))
      msg <-
      sfun[[style]](msg)
    else if (is.character(style) &&
             length(style) == 1 && !is.null(sfun[[style]]))
      msg <- sfun[[style]](msg)
    m <- matrix(msg, ncol = 1)
    colnames(m) <- ""
    rownames(m) <- rep("", length(msg))



    print.noquote(m)
  }

  msg <- paste0(...)

  if( length(msg) != 1L) {
      if(length(msg) == 0L ) return()
      else msg <- paste(msg, collapse = ";\n")
  }

  if(grepl("\n#' ", msg))  msg <- gsub("\n#' ", " ", msg)



  if (output == "html") {
    Text_md(msg, output = output)
   # report_html(msg)
  }
  else if (output == "markdown" | output == "markdown_html") {
    Text_md(msg, output = output)

    # if (style > 0) {
    #   cat("\n") # Wegen spin
    #   cat(paste(rep("#", style), collapse = ""), msg)
    #   cat("\n")
    # } else {
    #   cat("\n")
    #   cat(msg)
    #   cat("\n")
    # }
  }
  else if (output == "save_as_md") {

    style <-ifelse(style == 0, "",
            ifelse( style== 1, "# ",
            ifelse( style== 2, "## ",
            ifelse( style== 3, "### ",
            ifelse( style== 4, "### ",
            ifelse( style== 5, "#### ",""))))))

    cat("\n\n",style, msg,"\n\n",
        file = HTMLGetFile(),
        sep = "",
        append = TRUE)
  }
  else{
    report_txt(msg)
  }
}






toTitleCase2 <- function(text, language = get_opt("language")) {
  if( is.null(language) ){
    return(tools::toTitleCase(text))
  }
  else if (language != "de") {
    return(tools::toTitleCase(text))
  }

  # Deutsche Funktionswörter (Artikel, Präpositionen, Konjunktionen) für Kleinschreibung
  lpat <- "^(aber|als|am|an|auf|aus|bei|bis|da|dass|dem|den|der|des|durch|ein|eine|einem|einen|einer|eines|für|gegen|im|in|mit|nach|oder|ohne|pro|seit|sondern|über|um|und|unter|vom|von|vor|während|wie|zu|zum|zur)$"

  # Wörter/Abkürzungen, die ihre Groß-/Kleinschreibung beibehalten sollen
  alone <- c("2D", "3D", "API", "CPU", "HTML", "PDF", "R", "SQL", "URL", "XML", "BGB", "StGB")
  either <- c("alle", "auch", "auf", "aus", "bei", "bis", "dass", "dies", "etwa", "fast", "ganz", "mehr", "nur", "schon", "sehr", "viel", "von", "wenn", "wie", "wir", "zwar")

  titleCase1_de <- function(x) {
    do1 <- function(x) {
      x1 <- substr(x, 1L, 1L)
      if (nchar(x) >= 3L && x1 %in% c("'", "\""))
        paste0(x1, toupper(substr(x, 2L, 2L)), tolower(substring(x, 3L)))
      else paste0(toupper(x1), tolower(substring(x, 2L)))
    }

    if (is.na(x))
      return(NA_character_)

    # Zugriff auf die interne C-Funktion von tools
    xx <- .Call(tools:::C_splitString, x, " -/\"()\n\t,")

    alone_words <- xx %in% c(alone, either)
    alone_words <- alone_words | grepl("^'.*'$", xx)
    havecaps <- grepl("^[[:alpha:]].*[[:upper:]]+", xx)
    l <- grepl(lpat, xx, ignore.case = TRUE)
    l[1L] <- FALSE # Das erste Wort wird nie erzwungen kleingeschrieben

    ind <- grep("[-:]$", xx)
    ind <- ind[ind + 2L <= length(l)]
    ind <- ind[(xx[ind + 1L] == " ") & grepl("^['[:alnum:]]", xx[ind + 2L])]
    ind <- ind[!(xx[ind] == "-" & grepl(lpat, xx[ind + 2L]))]
    l[ind + 2L] <- FALSE

    ind <- which(xx == "\"")
    ind <- ind[ind + 1L <= length(l)]
    l[ind + 1L] <- FALSE

    xx[l] <- tolower(xx[l])
    keep <- havecaps | l | (nchar(xx) == 1L) | alone_words
    xx[!keep] <- vapply(xx[!keep], do1, "<chr>")

    paste(xx, collapse = "")
  }

  if (typeof(text) != "character")
    stop("'text' must be a character vector")

  vapply(text, titleCase1_de, "<chr>", USE.NAMES = FALSE)
}


#' @rdname Text
#' @export
Head <- function(...,
                 style=3,
                 output = which_output()) {
 msg <- paste(...)
 if(style<3) msg <- toTitleCase2(msg)
  if (output == "html") {
    HTML_default(paste("\n <h", style, "> ", msg, "</h", style, ">\n", sep = ""))
  }
  else {
    style <- ifelse(style == 0, "",
             ifelse( style== 1, "# ",
             ifelse( style== 2, "## ",
             ifelse( style== 3, "### ",
             ifelse( style== 4, "### ",
             ifelse( style== 5, "#### ",""))))))
    cat("\n\n", style, msg,"\n\n")
    #if (output == "markdown" | output == "markdown_html") {
  }
    #  not tested
    #  markdown::mark_html(text = x, template = FALSE)
    #  Text(..., style = style, char = char)
}

#' @rdname Text
#' @export
Head1<- function( ... ){
  Head(..., style = 1)
}

#' @rdname Text
#' @export
Head2<- function( ... ){
#  pagebreak()
  Head(..., style = 2)
}

#' @rdname Text
#' @export
Head3<- function( ... ){
  Head(..., style = 3)
}

#' @rdname Text
#' @export
Head4<- function( ... ){
  Head(..., style = 4)
}

#' @rdname Text
#' @export
Head5<- function( ... ){
  Head(..., style = 5)
}

#' @rdname Text
#' @description  Anmerkung() ist ein blauer Text.
#' @param prafix Anmerkung
#' @param include.comment logical.
#' @export
Anmerkung <-
  function(...,
           prafix = "Anmerkung: ",
           include.comment = if (is.null(get_opt("include.comment")))
             TRUE
           else
             get_opt("include.comment")) {
    if (include.comment) {
      HTML_BR(
        paste0(
          '<p style="color: #0000FF">', prafix, ' ', paste0(...),"</p>"
        )
      )
    }
  }

#' @rdname Text
#' @param msg,name Name des kunden oder Nachricht
#' @description  Kunde() ist ein rot-brauner Text.
#' @export
#' @importFrom stringr str_split
Kunde <-
  function(x = "",
           msg = NULL,
           name = NULL,
           include.comment = if (is.null(get_opt("include.comment")))
             TRUE
           else
             get_opt("include.comment")) {
    if (include.comment) {
      if (is.null(name)) {
        name <- stringr::str_split(getwd(), "/"  , simplify = TRUE)
        name <- strtrim(gsub("[^::A-Z::]", "", name[length(name)]), 2)
      }

      if (is.null(msg))
        HTML_default(paste('<p style="color:#800000"> <b>', name, ': </b> ', x, '</p>'))
      else
        HTML_default(paste(
          '<p style="color:#800000"> <b>',
          name,
          x,
          ': </b>',
          msg,
          '</p>'
        ))
    }
  }

#' @rdname Text
#' @param ... namen der Librarys
#' @param .bibstyle an format
#' @param output html oder text
#' @return character
#' @export
#' @importFrom utils citation
#'
#' @examples
#' \dontrun{
#' citation_library(base,Hmisc,car,lattice)
#' }
citation_library <- function(...,
                             style = "text",
                             .bibstyle = NULL,
                             output="text") {
  libs <-
    sapply(lazyeval::lazy_dots(...), function(x)
      as.character(x[1]))

  res <-  format(citation(), style, .bibstyle)

  for (lib in libs) {
    x <- citation(lib)
    y <- format(x, style, .bibstyle)
    #  res <- append(res,  "\n  ")
    res <- append(res, y)
  }

  if(output=="text")
    gsub("[<>]", "", paste(res, collapse = "\n\n"))
  else if(output=="html")
    paste("<p>",
          paste( gsub("[<>]", "",res) , collapse = "</p> <p>"),
          "</p>")
  else res

}


#' @rdname Text
#' @description Zitat() ist eine Text  vom Type <blockquote>
#' @export
Zitat <- function(...)
  Text('<blockquote>', ..., "</blockquote>")


#' @rdname Text
#' @description Arbeitszeit() Tabelle zur Dokumentation der Arbeiszeit.
#' @param Lines in Arbeitszeit der Input-String
#' @param sep in Arbeitszeit das Input-String-Trennzeichen
#' @importFrom utils read.table
#' @export
Arbeitszeit <- function(Lines,
                        sep = "\\t",
                        ...) {
  zeit <- read.table(zz <- textConnection(gsub(sep, " ", Lines)),
                     header = TRUE)
  close(zz)

  names(zeit) <- c("Datum",  "Start",   "Ende",   "Task")
  zeit$strt <- strptime(zeit$Start, "%H:%M")
  zeit$end <- strptime(zeit$Ende, "%H:%M")
  zeit$Zeit_Stunden <-
    round(as.numeric(difftime(zeit$end, zeit$strt, units = "hours")), 2)
  zeit$Zeit_Summe <- cumsum(zeit$Zeit_Stunden)

  zeit$Pos <-  stringi::stri_extract_first_regex(zeit$Task, "[0-9]+")
  zeit$Task <- gsub("_", " ", zeit$Task)
  zeit$Task <- gsub("[0-9]+", "", zeit$Task)


  Output(zeit[, c("Datum",
                  "Start",
                  "Ende",
                  "Pos",
                  "Task",
                  "Zeit_Stunden",
                  "Zeit_Summe")], ...)
  invisible(zeit)
}


#' @rdname Text
#' @description Sonstige Texteingaben auszaehlen.
#' @export
#' @examples
#'
#' # Sonstige
#' DF <- data.frame(xa = 1:10 , b = letters[1:2], c = LETTERS[1:10]) |>
#'   stp25tools2::Label(a = "Aplha", b = "Barbar", c = "Ciklyn")
#' Sonstige(DF, b, c)
#'
Sonstige <- function(x, ..., prefix = "Sonstige:") {
  if (is.vector(x))
    sonst_tabel_text(x, prefix)
  else{
    X <- stp25tools2::prepare_data2(x, ...)
    for (i in seq_along(X$measure.vars)) {
      sonst_tabel_text(X$data[[i]], X$row_name[i])
    }
  }
}

sonst_tabel_text <- function(x, prefix) {
  tbl <- table(x)
  x <- names(tbl)
  n <- as.vector(tbl)
  if (any(n > 1)) {
    x <- paste0(x, "  [", n, "]")
  }
  Text(prefix,
       "\n",
       paste(
         "(",
         seq_along(x),
         ") ",
         x,
         sep = "",
         collapse = "\n"
       ))
}
