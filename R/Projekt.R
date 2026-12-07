#' Projekt
#'
#' Ein R-File ruft die Interne Funktion Projekt_html() auf und ein Rmd-File Rmd_Start().
#'
#' Start eines neuen Prpjekts
#'
#' @param myformat HTML, Spin, Knit, Rpres oder Text. Spin ist knitr wobei die Ausgabe der Tabellen mit html erfolgt
#' @param Projektname Bezeichnung des Projektes (gilt auch fuer die HTML Seite)
#' @param datum Datum zur Dokumentation
#' @param mywd character. Working Directory
#' @name  Projekt
#'
#' @return html-Pfad oder Projektname als Text
#' @export
#'
#' @examples
#'
#' \dontrun{
#'
#'
#' #' Ändern des Speicher-Orts für HTML
#'  set_opt(html_folder ="Temp-Ordner")
#'
#'  Projekt()
#'
#'  # Auswertung
#'
#'  End()
#'
#' }
Projekt <- function(myformat = "",
                    Projektname = "Demo",
                    datum = date(),
                    mywd = getwd()

                  ) {
  cat("Projekt: ", Projektname, "\nWd: ", mywd, "\n")
  set.seed(0815)
  path <- "test.R"
 # save_as_md <- FALSE

  if (!is.null(sys.calls()))
    path <- tolower(as.character(sys.call(1))[2])

  if (is.null(myformat)) {
    path <- "test.txt"
    myformat <- "text"
  } else{
    myformat <- tolower(myformat)
  }
# cat("\n which_output: ")
#   print(which_output())
#   cat("\n")

  is_r_file <- grepl("\\.r$", path, perl = TRUE, ignore.case = TRUE)
  is_not_knit <- which_output() %in% c("text",	"html")


 # cat("\n input:", is_r_file, is_not_knit, "\n" )

  if (is_r_file & is_not_knit) {
    if (myformat == "html") {
      HTML_Start(
        Projektname = Projektname,
        datum = datum,
        mywd = mywd
      )
    }
    else  if (grepl("\\.md", myformat)) {

      projekt_settings(withprompt="> ",
                       extension = "save_as_md",
                       file = myformat,
                       mywd = mywd
                       )

      cat("---
output:
  html_document: default
---\n\n", file = HTMLGetFile(), append = FALSE)



    }
    else  if (grepl("\\.qmd", myformat)) {

      projekt_settings(withprompt="> ",
                       extension = "save_as_md",
                       file = myformat,
                       mywd = mywd
      )

      cat("---
format: html
---\n\n", file = HTMLGetFile(), append = FALSE)



    }

    else{
        projekt_settings(withprompt="> ",  mywd = mywd)
    }

  }
  else   {
    Rmd_Start(
      myformat = if(myformat=="") which_output() else myformat,
      Projektname = Projektname,
      datum = datum,
      mywd = mywd
    )
  }

}


#' @rdname Projekt
#' @description Einstellungen fuer .Rmd files hier
#' werden keine Folder erstellt
Rmd_Start <- function (myformat,
                       Projektname,
                       datum,
                       mywd){
 # set_default_params(list(Tab_Index = 0, Abb_Index = 0))
  set_opt(output = myformat)
  # htmlTable::setHtmlTableTheme
  html_tbl_css()

  invisible(
    paste(
      Projektname,
      "\n Datum: ",
      datum,
      ", Software: ",
      R.version.string ,
      ", Link: www.R-project.org/\nFile: ",
      get_scriptpath()
    )
  )
}


#' @description HTML_Start ist ein e Kopie von  R2HTML
#' @noRd
HTML_Start <- function (Projektname = "Demo",
                        datum,
                        mywd) {

  output.dir = file.path(mywd, get_opt("html_folder"))

  if (Projektname == "Demo") {
    #setwd("C:/Users/wpete/Dropbox/3_Forschung/R-Project")

    demo_file <- path.expand("~/Spielwiese")
    if (!file.exists(demo_file)) {
      dir.create(
        demo_file,
        showWarnings = TRUE,
        recursive = FALSE,
        mode = "0777"
      )

    }
    setwd(demo_file)
    cat("\nDemo: ", demo_file, "\n")
  }
  #  path.expand("~")
  set_opt(output = "html")
  #-- Fehler Abfangen
  if (options()$prompt[1] == "HTML> ") {
    options(prompt = "> ")
    #  cat("\n Gab es vorhin einen Fehler?\n")
    cat("\n",
        crayon::bgMagenta('Gab es vorhin einen Fehler?'),
        "\n")
  }

  creat_folder(
    output.dir = output.dir,
    fig_folder = get_opt("fig_folder"),
    css.file = file.path(output.dir, "layout.css")
  )


  projekt_settings(
    withprompt = "HTML> ",
    extension = "html",
    file =
      file.path(output.dir, paste(
         cleansing_umlaute(Projektname),".html", sep = "")),
    mywd = mywd
  )
  # htmlTable::setHtmlTableTheme
  html_tbl_css()

  HTML_open(Projektname)

  HTML_P(Projektname)
  HTML_P(
    paste(
      "Datum: ",
      datum,
      ", Software: ",
      R.version.string,
      ", Link: www.R-project.org/"
    )
  )
  HTML_P(paste("File: ", paste0(
    gsub('C:/Users/wpete/Dropbox/', '../' ,  mywd),
    "/",
    get_scriptpath()
  )))
}


#' @rdname Projekt
#' @description  \subsection{End}{
#' Zuruecksetzen der Einstellungen und Aufruf des Browsers browser = getOption("browser")}
#'
#' Die Funktion geht nicht unter Linux/Apple
#'
#' install.packages("installr")  # Falls noch nicht installiert
#' installr::install.pandoc()
#'
#' @param browser Ie oder Chrome
#' @param output,file intern
#' @importFrom utils browseURL
#' @export
End <- function(browser = NA,
                output = options()$prompt[1] == "HTML> ",
                file = HTMLGetFile()) {
  if (output & !is.null(file)) {
    if (browser %in% c("firefox", "meleon"))
      file <-  paste0("file:///", file)

    browser <-
      switch(
        browser,
        meleon    = "C:/Program Files (x86)/K-Meleon/k-meleon.exe",
        chrome    = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
        firefox   = "C:/Program Files/Mozilla Firefox/firefox.exe",
        iexplore  = "C:/Program Files (x86)/Internet Explorer/iexplore.exe",
        word      = "C:/Program Files (x86)/Microsoft Office/Office14/WINWORD.EXE",
        getOption("browser")
      )


    HTML_close()
    browseURL(file, browser = browser)
  }
  projekt_settings()
  file
  #cat(format(Sys.time(), "%a %d %b %Y %H:%M:%S ") )
}


# End2 <-
#   function(browser = NA,
#            output = options()$prompt[1] == "HTML> ",
#            file = HTMLGetFile(),
#            output.dir = file.path(getwd(), get_opt("html_folder"))) {
#
#     if (output & !is.null(file)) {
#       if (browser %in% c("firefox", "meleon"))
#         file <-  paste0("file:///", file)
#
#       browser <-
#         switch(
#           browser,
#           meleon    = "C:/Program Files (x86)/K-Meleon/k-meleon.exe",
#           chrome    = "C:/Program Files (x86)/Google/Chrome/Application/chrome.exe",
#           firefox   = "C:/Program Files/Mozilla Firefox/firefox.exe",
#           iexplore  = "C:/Program Files (x86)/Internet Explorer/iexplore.exe",
#           word      = "C:/Program Files (x86)/Microsoft Office/Office14/WINWORD.EXE",
#           getOption("browser")
#         )
#
#
#       HTML_close()
#       browseURL(file, browser = browser)
#
#
#       file <- basename(file)
#       doc_file <-
#         paste0("../", gsub("\\.html", "(0).docx", file))
#       command <-
#         paste("pandoc" , file, "-o" , doc_file, "--standalone") #--resource-path=.
#
# cat("\nSet output dir to ", output.dir,"\n")
#       setwd(output.dir)
#       system(command)
#     }
#
#     projekt_settings()
#
#     cat("\nCommand:\n\n")
#     command
#   }


#' @rdname Projekt
#' @export
Stop <- function() {
  cat("\n",
      crayon::bgGreen('Alles OK!'),
      "\n")

  End()
  stop("Nein das ist kein Fehler!\n", call. = FALSE)
}


#'  get_scriptpath
#'
#'  Ausfuehrendes File finden
#' Quelle: https://stackoverflow.com/questions/18000708/find-location-of-current-r-file
#'
#' @noRd
get_scriptpath <- function() {
  # location of script can depend on how it was invoked:
  # source() and knit() put it in sys.calls()
  path <- NULL

  if (!is.null(sys.calls())) {
    # get name of script - hope this is consisitent!
    path <- as.character(sys.call(1))[2]

    # make sure we got a file that ends in .R, .Rmd or .Rnw
    #Achtung grep sit falssch!!!!

    if (grepl("..+\\.[R|Rmd|Rnw]",
              path,
              perl = TRUE,
              ignore.case = TRUE))  {
      path <- strsplit(path, "/")[[1]]

      return(path[length(path)])
    } else {
    #  message("Obtained value for path does not end with .R, .Rmd or .Rnw: ",
     #         path)
    }
  } else{
    # Rscript and R -f put it in commandArgs
    args <- commandArgs(trailingOnly = FALSE)
  }
  return(path)
}


#' Parameter fuer HTML
#'
#' @param withprompt,extension,file zu fixierende einstellungen
#' @noRd
projekt_settings <- function(withprompt = "> ",
                             extension = "txt",
                             file = NULL,
                             mywd = getwd()) {
  options(prompt = withprompt)
  set_opt(output = extension)

  assign("Tab_Index", 0, envir = .step25Env)
  assign("Abb_Index", 0, envir = .step25Env)
  #  assign("file.name.index", 0, envir = .step25Env)
  #  assign("old.par", par(no.readonly = TRUE), envir = .step25Env)
  assign(".HTML.file", file, .step25Env)
  assign(".Working.Directory", mywd, .step25Env)
}


#' Kopie von R2HTML::HTMLGetFile
#' @noRd
.step25Env <- new.env(parent = emptyenv())


#' Kopie von R2HTML::HTMLGetFile
#' @noRd
HTMLGetFile <- function (){
  if (exists(".HTML.file", .step25Env))
    get(".HTML.file", .step25Env)
  else
    NULL
}

#' @noRd
WorkingDirectory <- function (){
  if (exists(".Working.Directory", .step25Env))
    get(".Working.Directory", .step25Env)
  else
    NULL
}



#' Folder erstellen
#' @noRd
creat_folder <- function(output.dir,
                         fig_folder,
                         css.file = NULL) {
  if (!dir.exists(output.dir)) {
    dir.create(
      output.dir,
      showWarnings = TRUE,
      recursive = FALSE,
      mode = "0777"
    )
    cat("output.dir: ", output.dir, "\n")
  }

  if (!dir.exists(fig_folder)) {
    dir.create(
      fig_folder,
      showWarnings = TRUE,
      recursive = FALSE,
      mode = "0777"
    )
    cat("fig_folder: ", fig_folder, "\n")
  }

  if (!is.null(css.file)) {
    if (!file.exists(css.file)) {
      cat(MyCss(), file = css.file)
      cat("css.file: ", css.file, "\n")
    }
  }
}





#' Ausgabe von Tabellen Formatieren
#' speichert in options("htmlTable.theme")
#'
#'  in html geht das mit den linien
#'  aber die lassen sich nicht ins Word Kopieren
#'   css.rgroup.sep = "border-top: 1px solid green;",
#' #'
#'
#' ### Parameterübersicht für `addHtmlTableStyle()`
#'
#'   | Parameter | Erklärung |
#'   | :--- | :--- |
#'   | `x` | Das Objekt (z. B. eine Matrix oder ein Dataframe), das später an `htmlTable()` übergeben werden soll. Die Stile werden diesem Objekt als Attribut hinzugefügt. |
#'   | `align` | Legt die Spaltenausrichtung fest. Standard ist `'c'` (zentriert). Gültige Zeichen sind `l` (links), `c` (zentriert) und `r` (rechts). Auch LaTeX-Tabellenformate wie `'c|c'` sind möglich. Soll die Zeilennamen-Ausrichtung gesetzt werden, muss der String `ncol(x) + 1` Zeichen lang sein. |
#'   | `align.header` | Bestimmt die Ausrichtung der Spaltenüberschriften. Standardmäßig zentriert (z. B. `'ccc'` für drei Spalten). |
#'   | `align.cgroup` | Die Ausrichtung (Justierung) für die Spaltengruppen-Überschriften (`cgroup`). |
#'   | `css.rgroup` | CSS für die Zeilengruppen (`rgroup`). Für jede Gruppe kann ein eigener Stil als Vektor angegeben werden. |
#'   | `css.rgroup.sep` | CSS für die Trennlinie zwischen verschiedenen Zeilengruppen. Die Linie wird auf das `TR`-Element der unteren Gruppe angewendet (z. B. `border-top` oder `padding-top`). |
#'   | `css.tspanner` | CSS für den Tabellen-Spanner (`tspanner`). |
#'   | `css.tspanner.sep` | CSS für die Trennlinie zwischen verschiedenen Tabellen-Spannern. |
#'   | `css.total` | CSS für die Zeile mit der Summe/Gesamt, falls eine solche aktiviert ist. |
#'   | `css.cell` | Der zentrale Parameter für Zellstile. Er erlaubt es, jeden möglichen CSS auf die Tabellenzellen anzuwenden. Er kann als Vektor (Stil pro Spalte) oder als Matrix (Stil pro Zelle) übergeben werden. Für Details siehe den Abschnitt unten. |
#'   | `css.cgroup` | CSS für die Spaltengruppen-Überschriften. Funktioniert analog zu `css.class`, jedoch speziell für `cgroup`-Formatierungen. |
#'   | `css.header` | CSS für den Tabellenkopf (Header), exklusive der `cgroup`e. |
#'   | `css.header.border_bottom` | CSS für die untere Grenzlinie des Headers (z. B. `border-bottom: 1px solid grey`). |
#'   | `css.class` | Weist der Tabelle eine HTML-CSS-Klasse zu. Dies ermöglicht es, Formatierungen über ein externes CSS-Stylesheet auf alle Instanzen dieser Klasse anzuwenden. Hinweis: Wird von Textverarbeitungsprogrammen oft ignoriert; hauptsächlich für Web-Präsentationen gedacht. |
#'   | `css.table` | Legt den CSS für das Tabellen-Element selbst fest (z. B. `width: 100%`). |
#'   | `pos.rowlabel` | Bestimmt die Position der Zeilenbeschriftung (`rowlabel`). Erlaubte Werte sind `"top"`, `"bottom"`, `"header"` oder eine Ganzzahl zwischen 1 und `nrow(cgroup) + 1`. `"bottom"` und `"header"` platzieren die Beschriftung auf Höhe des Headers. |
#'   | `pos.caption` | Setzt die Position der Tabellenbeschriftung (`caption`). Standard ist `"top"`; mit `"bottom"` wird die Beschriftung unter die Tabelle gesetzt. |
#'   | `col.rgroup` | Alternierende Farben (Zebra-Streifen) für jede Zeilengruppe. Ein oder zwei Farben werden empfohlen; sie werden bei Bedarf wiederholt. |
#'   | `col.columns` | Alternierende Farben für jede Spalte. |
#'   | `padding.rgroup` | Legt den Abstand (Padding) für Zeilengruppen fest. Standardmäßig werden zwei geschützte Leerzeichen (`&nbsp;&nbsp;`) verwendet, aber einige Fachzeitschriften wünschen eine fette Schrift ohne Einrückung der Unterelemente. |
#'   | `padding.tspanner` | Legt den Abstand für Tabellen-Spanner fest. Normalerweise haben diese kein Padding; die Angabe wird auf alle Elemente (inkl. `rgroup`) addiert, was eine dreistufige Hierarchie ermöglicht. |
#'   | `spacer.celltype` | Bestimmt den Zelltyp für den Abstand zwischen Kopfzeilen bei Verwendung von `cgroup`. Optionen: `"single_empty"` (Standard, verhindert Zusammenklappen), `"skip"` (lässt Header zusammenlaufen) oder `"double_cell"` (für eine zentrierte vertikale Grenze). |
#'   | `spacer.css.cgroup.bottom.border` | CSS für die untere Grenze der Abstandszellen bei `cgroup`-Headern. Aufgrund eines Browser-Bugs manchmal ignoriert; kann auf `1px solid white` gesetzt werden, um eine weiße Grenze zu erzwingen. |
#'   | `spacer.css` | Gemeinsame CSS-Einstellungen für alle Abstandszellen (`spacer`). |
#'   | `spacer.content` | Inhalt der Abstandszellen. Standardmäßig ein geschütztes Leerzeichen (`&nbsp;`), um ein Kollabieren der Zelle zu verhindern und die Kompatibilität beim Kopieren in Textverarbeitungsprogramme zu erhöhen. |
#'
#'
#'
#'   Der Parameter `css.cell` ist der vielseitigste, um das Aussehen einzelner Zellen zu steuern. Er akzeptiert jeden gültigen CSS-String und kann auf zwei Arten übergeben werden:
#'
#' - Als Vektor: Jedes Element des Vektors repräsentiert den Stil für eine ganze Spalte. Die Länge des Vektors entspricht der Anzahl der Spalten.
#' - Als Matrix: Die Matrix muss die gleichen Dimensionen wie die Eingabedaten `x` haben. Jedes Element der Matrix enthält dann den spezifischen Stil für die entsprechende Zelle.
#' - Erweiterte Matrix: Die Anzahl der Zeilen kann `nrow(x) + 1` sein, wobei die erste Zeile den Stil für den Header definiert. Die Anzahl der Spalten kann `ncol(x) + 1` sein, um auch die Zeilenbeschriftungen zu stylen.
#'
#'
#' #'
#'
#'
html_tbl_css <- function() {


  htmlTable::setHtmlTableTheme(
    css.rgroup = "font-weight: normal; margin: 0; padding: 0;",
    css.rgroup.sep = "",
    css.tspanner = "font-weight: 900; text-align: left;",
    css.tspanner.sep = "border-top: 1px solid #BEBEBE;",
    css.total = "border-top: 1px solid #BEBEBE; font-weight: 900;",
    css.cell = "margin: 0; padding: 0;",
    css.cgroup = "margin: 0; padding: 0; vertical-align: middle;",
    css.header = "margin: 0; padding: 0; font-weight: 900; vertical-align: middle;",
    css.header.border_bottom = "border-bottom: 1px solid black",
   # css.class = "gmisc_table",
    css.table = "margin-top: 1em; margin-bottom: 1em;",
    spacer.celltype = "double_cell",
    spacer.css.cgroup.bottom.border = "1px solid white",
    spacer.content = "",
    spacer.css = "width: 2px;",
    # Positions
    pos.rowlabel = "bottom",
    pos.caption = "top",
    align ="l"
  )
}
