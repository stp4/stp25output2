#' HTML Text Formatting Elements
#'
#' @param output titel Titel der Seite
#' @param encoding layout.css layout.css
#' @param encoding  encoding utf-8 alternative  encoding="ISO-8859-1"
#' @noRd
#'
HTML_open <- function(title="",
                      layout.css = "layout.css",
                      encoding = "UTF-8"){

# CSS entfernt
# <link rel="stylesheet" href="', layout.css,'" type="text/css">


  cat(
    paste0(
'<!DOCTYPE html>
<html>
<head>

  <meta charset="',
      encoding,
      '">
  <meta name="author" content="Wolfgang Peter">
  <meta name="viewport" content="width=device-width, initial-scale=1.0">

<title>',
      title,
      '</title>

</head>
<body>

'
    ),
    file = HTMLGetFile(),
    append = FALSE
  )

}

#' HTML-Fuss
#' @noRd
HTML_close <-
  function(d){
    cat(
      paste0('<p>',
             format(Sys.time(), "%a %d %b %Y %H:%M:%S "),
             '</p>\n</body>\n</html> '),
      file = HTMLGetFile(),
      append = TRUE
    )
  }


#' @noRd
HTML_default <- function(x, output =  which_output()) {

  if (output == "html") {
    cat("\n", x, "\n",
        file = HTMLGetFile(),
        sep = "",
        append = TRUE)
  }
  else{
    cat(x)
  }
}




#'  HTML_P <p> Paragraph
#' @noRd
HTML_P <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(paste0("\n<p>", x, "</p>\n"), output)
else
  HTML_default(x, output)
}


#'  HTML_I <i>	Defines italic text
#' @noRd
HTML_I <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(paste0("<i>", x, "</i>"), output)
else if (output == "markdown")
  HTML_default(paste0("_", x, "_"), output)
else
  HTML_default(x, output)}


#'  HTML_B <b>	Defines bold text
#' @noRd
HTML_B <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(paste0("<b>", x, "</b>"), output)
else if (output == "markdown")
  HTML_default(paste0("__", x, "__"), output)
else
  HTML_default(x, output)
}


#'  HTML_S <small>	Defines smaller text
#' @noRd
HTML_S <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(paste0("\n<small>", x, "</small>\n"), output)
else
  HTML_default(x, output)
}


#'  HTML_HR <hr> Lienie
#' @noRd
HTML_HR <- function (x, output = which_output()){
  if (output == "html")
    HTML_default("<hr>",  output)
else if (output == "markdown")
  HTML_default("***", output)
else
  HTML_default("--------------------", output)
}

#'  HTML_DIF <dif> Formatierungsbereich
#' @noRd
HTML_DIF <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(paste0("<dif>", x, "</dif>"), output)
else
  HTML_default(x, output)
}

#'  HTML_CENTER   zentrieren
#'
#'  align='center' entspricht nicht dem HTML-Standard aber beim Copy-Paste in Word ist das notwendig.
#'
#' @noRd
HTML_CENTER <- function (x, output = which_output()){
  if (output == "html")
    HTML_default(
      paste0(
        '\n<div style="text-align: center; margin: 20px 0;">\n',
        x,
        '\n</div>\n'
      ),
      output
    )
  else
    x

  # HTML_default(x, output)
}






#' @noRd
HTML_BR <- function (x = "&nbsp;", output = which_output()) {
  if (output == "html")
    HTML_default(
      paste0('\n<div style="margin: 20px 0;">\n', x, '\n</div>\n'),
                 output)
  else
    x
}
#' @noRd
HTML_NULL <- HTML_BR

#' @description HTML_Start ist ein e Kopie von  R2HTML
#' @noRd
HTML_Start <- function (Projektname = "Demo",
                        datum = date(),
                        fig_folder = get_opt("fig_folder"),
                        html_folder = get_opt("html_folder"),
                        withprompt = "HTML> ",
                        .extension = "html",
                        .myDir = getwd(),
                        .filename = cleansing_umlaute(Projektname),
                        .output.dir = file.path(.myDir, html_folder),
                        .HTML.file  = file.path(.output.dir,
                                                paste(.filename, ".", .extension,
                                                      sep = "")),
                        .css.file = file.path(.output.dir, "layout.css")){
  if (Projektname == "Demo")
    setwd("C:/Users/wpete/Dropbox/3_Forschung/R-Project")
  #  path.expand("~")
  set_opt(output = "html")
  #-- Fehler Abfangen
  if (options()$prompt[1] == withprompt) {
    options(prompt = "> ")
    return()
  }

  creat_folder(.output.dir, fig_folder, .css.file)
  projekt_settings(withprompt, .extension, .HTML.file)

  HTML_open(Projektname, .HTML.file)

  HTML_P(Projektname)
  HTML_P(paste("Datum: ",   datum,
               ", Software: ", R.version.string,
               ", Link: www.R-project.org/"))
  HTML_P(paste("File: ", paste0(
    gsub('C:/Users/wpete/', '../' ,  getwd()),  "/",  get_scriptpath())) )



}





#Copie von
#R2HTML::HTMLStop
#@noRd
#
# HTMLStop2 <- function ()
# {
#   invisible(removeTaskCallback("HTML"))
#   .HTMLTmpEnv <- get(".HTMLTmpEnv", envir = .HTMLEnv)
#   options(prompt = get("oldprompt", envir = .HTMLTmpEnv))
#   .tmp = get(".HTML.file", envir = .HTMLTmpEnv)
#   HTMLEndFile(file = get(".HTML.file", envir = .HTMLTmpEnv))
#   rm(".HTMLTmpEnv", envir = .HTMLEnv)
#   invisible(return(.tmp))
# }



# Stolen from https://github.com/psychbruce/bruceR/blob/main/R/bruceR_utils.R

#' Paste strings together.
#'
#' Paste strings together. A wrapper of \code{paste0()}.
#' Why \code{\%^\%}? Because typing \code{\%} and \code{^} is pretty easy by
#' pressing \strong{Shift + 5 + 6 + 5}.
#'
#' @param x,y Any objects, usually a numeric or character string or vector.
#'
#' @return A character string/vector of the pasted values.
#'
#' @examples
#' "He" %^% "llo"
#' "X" %^% 1:10
#' "Q" %^% 1:5 %^% letters[1:5]
#'

`%^%` = function(x, y) {
  paste0(x, y)
}



#' html-table
#'
#' Experimental
#'
#'
#' @param df data.frame
#'
#'
#' @importFrom stringr str_trim str_replace_all
#'
#' @examples
#'
#'  HTML_TABLE( data.frame(
#'     Item = c("A", "B", "Ö"),
#'     x_m = c(45.47, 256.14, 14.47),
#'     x_sd = c(1.43, 25.264, 5.423),
#'     y_m = c(35.42, 261.94, 24.43),
#'     y_sd = c(3.44, 25.25, 5.42)
#'
#' )
#'
HTML_TABLE <-  function(df, ...) {

  align.head <- c("left", rep("right", times=ncol(df)-1))
  align.text <- c("left", rep("right", times=ncol(df)-1))

  for(j in 1:ncol(df)) {

    df[[j]] <-  "\n<td align='" %^% align.text[j] %^% "'>" %^%
      str_trim(str_replace_all(df[[j]], "^\\s*-{1}", "\u2013")) %^% "</td>"
  }

  THEAD <- "<tr style='border-bottom: 1px solid black; border-top: 1px solid black;'>  " %^%
    paste("<th align='" %^% align.head %^% "'>" %^% names(df) %^% "</th>",
          collapse=" ") %^% " </tr>"

  TBODY <- ""
  if( nrow(df) > 1)
  TBODY <- "<tr> " %^%
    paste(apply(df[-nrow(df),], 1, function(...) paste(..., collapse=" ")),
          collapse=" </tr>\n<tr> ") %^% " </tr>"

  TBODY <- paste( TBODY ,
                  "<tr style='border-bottom: 1px solid black; '>",
                  paste(df[nrow(df),], collapse=" "), "</tr>")

  TBODY <- TBODY |>
    str_replace_all(">\\s*NA\\s*<", "><") |>
    str_replace_all("\\s+</td>", "</td>") |>
    str_replace_all("\\[\\s+", "[") |>
    str_replace_all("\\,\\s+", ", ") |>
    str_replace_all("<\\.001", "< .001")

  TABLE = paste0("
<table style='border-collapse: collapse; padding-left: .5em; padding-right: .2em;'>
<thead colspan='7'>
", THEAD, "
</thead>
<tbody>
", TBODY, "
</tbody>
</table>
")

  TABLE

}




