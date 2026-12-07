#' Ausgabe von HTML, Knit oder Text
#'
#' HTML :  htmlTable::htmlTable
#'
#' markdown: knitr::kable -> kableExtra::kable_styling
#'
#' Text: knitr::kable
#'
#' Word: knitr::kable(x, format = "pandoc")
#'
#' Output_word() flextable::flextable
#'
#'
#' @name Output
#' @param x Objekt liste oder Dataframe
#' @param output FALSE = NULL,
#' @param ... weitere Einstellungen
#' @return HTML oder Textausgabe
#' @export
#'
Output <- function(x, ...) {
  UseMethod("Output")
}

#' @rdname Output
#' @export
Output2 <- function(x,
                    ...,
                    note = NULL,
                    header = NULL,
                    output =  which_output()) {
  Output(
    x,
    caption = paste(...),
    note = note,
    header = header,
    output =  output
  )
}


#' @rdname Output
#' @export
#' @examples
#'
#'  Output("
#' | # | Modellname | Formel (R) | Grafik | Hypothesen |
#'   |---|-----------|-----------|--------|-----------|
#'   | **M-A** | Biomarker → MRS (univariat) | `d.MRS ~ d.cort` / `~ d.ammp8` / `~ d.pyri` | Scatterplot mit Regressionslinie, facettiert nach Biomarker | H1a, H1b, H1c |
#'   | **M-B** | Hormone → aMMP-8 | `d.ammp8 ~ d.fsh + d.estr` | Scatterplot-Matrix (ggpairs) | H1f |
#'   | **M-C** | Hormone → MRS-Subskalen | `d.MRS.vasomotorisch ~ d.fsh + d.estr` | Heatmap: Korrelation MRS-Subskalen × Hormonparameter | H1g |
#'   | **M-D** | Cortisol → aMMP-8 | `d.ammp8 ~ d.cort` | Scatterplot + Smooth | H1d |
#'   | **M-E** | aMMP-8 → Pyridinium | `d.pyri ~ d.ammp8` | Scatterplot + Smooth | H1e |
#'   | **M-F** | Kausale Kette (sequentiell) | Drei verkettete lm()-Schritte: Cortisol → aMMP-8 → Pyridinium → MRS | Pfaddiagramm (ggraph / semPlot) | H1a–H1e |
#'   | **M-G** | Treatment-Moderation | `d.MRS ~ d.ammp8 * treatment` | Grouped Scatterplot, getrennte Regressionslinien | Übergeordnete H1 |
#'   ")
#'
#'
#'   x<- c("Hallo", rep("", 10), "Welt!")
#'   Output(x)
#'
Output.character <-
  function(x, ...) {
   # cat("\nOutput.character\n")


    if (length(x) > 1) {
      # hier kommt ein Freitext
      lbl <-  attr(x, "label")
      if (is.null(lbl))
        lbl <- "Text"
      x <- c(lbl, x)
      pipes <- 10

    } else{
      # hier kommt eine Tabelle oder ein Text
      pipes <-
        sum(lengths(gregexpr("\\|", x)))
    }


    if (pipes < 4){
      Text(x)
      }
    else {
      x <- gsub("\n\\s*[-|\\s]+\n", "\n", x)
      x_1 <- gsub("[\n\t ]", "", x)
      start_end <-
        all(
          c(substr(x_1, 1, 1),
            substr(x_1, nchar(x_1), nchar(x_1))) == "|")

      x <-  readr::read_delim(
        file = I(x),
        delim = "|",
        trim_ws = TRUE,
        # strip.white = TRUE,
        # bereinigt Leerzeichen
        show_col_types = FALSE
      )

      if (start_end) {
        # |a|b|c|
        # |-|-|-|
        # |1|2|3|
        x <- x[-c(1, ncol(x))]
        x <-  x[-1, ]
      }
      # else {
          # a|b|c
          # 1|2|3
      # }

      Output(x, ...)

    }
  }



#' @rdname Output
#' @param x dataframe
#' @param caption,note  Ueberschrift Fussnote
#' @param output welcher output, text, html, markdown
#' @param header,col.names new name for the header row in the tables
#' @param select,col,row Selecting columns or rows
#' @param na.rm NA replace by ""
#' @param wrap wrap_result Insert line breaks in the tables set_opt(table = list(wrap = TRUE, wrap_result = TRUE))
#' @param sep_start,sep_close  Die Methowe wie der wrap erfolgt <br> oder <span style="display: block;">   </span>
#' @param booktabs,latex_options an kableExtra
#' @param linesep linesep = ""  linesep = c("", "", "\\midrule")
#' @param rgroup,n.rgroup an htmlTable rgroup = c("A", "B", "C")
#' n.rgroup wie oft kommt A b und C vor.
#' Die Position kann über   rgroup = c("A"=1, "B"=3, "C" =6 ) eingestellt werden
#' @param ... nicht benutzt
#'
#' @return input
#' @importFrom dplyr mutate across where
#' @importFrom tidyr replace_na
#' @export
#'
#' @examples
#'
#' df1 <- data.frame(
#' term = c("A", "B", "C", "D"),
#' n = c(23, 14, 56, 2),
#' m = c("4.7 (2.4)", "4.1 (2.3)", "8.9 (3.6)", NA)
#' )
#'
#'
#' df2 <- data.frame(
#'   term = c("A", "B", "C", "D"),
#'   G1_k_n = c(23, 14, 56, 2),
#'   G1_k_m = c("4.7 (2.4)", "4.1 (2.3)", "8.9 (3.6)", NA),
#'   G2_n = c(33, 35, 78, 21),
#'   G2_m = c("4.9 (2.7)", "4.7 (2.5)", "4.1 (5.6)", "4.2 (5.6)")
#'   )
#' #+ df-default ,  results='asis'
#' df1 |> Output()
#'
#' #+ df-false ,  results='asis'
#' df1 |> Output()
#'
#'
#' #+ df-html
#' df1 |> Output(output="html")
#'
#' #+ df-text ,  results='asis'
#' df1 |> Output(output="text")
#'
#' #+ df-word ,  results='asis'
#'  # df1 |> Output(output="word")
#'
#'
#' #+ df-mark
#' df1 |> Output(output="markdown")
#'
#' # df1 |>  Output(linesep = c("", "", "\\midrule"))
#'
Output.data.frame <-
  function(x,
           caption = NULL,
           note = NULL,
           col.names=NULL,
           select = col,
           col = NULL,
           row = NULL,
           wrap = get_opt("table", "wrap"),
           wrap_column = TRUE,
           wrap_result = get_opt("table", "wrap_result"),
           sep_start = "<br>",  # ' <span style="display: block;"> ',
           sep_close =  "",   # ' </span>',
           na.rm = TRUE,
           output =  which_output(),
           header = col.names,
           split_header = TRUE,
           latex_options = c("hold_position"),
           booktabs = TRUE,
           linesep = "",
           rgroup = attr(x, "rgroup", TRUE),
           n.rgroup = attr(x, "n.rgroup", TRUE),
           ...) {
    if (nrow(x) == 0){
      warnings("Achtung hier hast du mir einen lehren data.frame uebergeben??")
      return(NULL)
    }
    # Vorbereitung
    input_x <- x
    if(!is.null(select)) x <- x[select]
    if(!is.null(row)) x <- x[row,]

    if (is.null(wrap)) wrap <- FALSE
    if (is.null(wrap_result)) wrap_result <- FALSE

    if (is.logical(wrap_column))
      if (wrap_column) wrap_column <- 12

    if (na.rm)
      x <- mutate(x, across(where(is.character), ~ tidyr::replace_na(., "")))

    if (output == "docx") {
      # In spin-word geht Word.doc  nicht weil die Ausgabe nicht an knit_print weitergegeben wird.
      return(
        Output_word(x,
                    caption, note, output,
                    split_header, wrap, wrap_result)
      )
    }

    caption <- Caption(caption, attr(x, "caption"), N = attr(x, "N"))
    note <- Note(note, attr(x, "note"))
    # attr(x, "caption") <- caption
    # attr(x, "note") <- note

    # Tabellen-Kopf
    if (!is.null(header)) {
      if (ncol(x) > length(header)) {
        header <- append(header, names(x)[-seq_along(header)])
      } else if (ncol(x) < length(header)) {
        header <- header[seq_along(x)]
      }
    }
    tbl <- tbl_header(x, header, split_header)
    if (!is.null(rgroup)) {
      if (!is.null(names(rgroup))) {
        n.rgroup <- as.vector(rgroup)
        rgroup <- names(rgroup)
        if (n.rgroup[1L] != 1) {
          rgroup <- c("", rgroup)
          n.rgroup <- c(1, n.rgroup)
        }
        n.rgroup <-  c(diff(n.rgroup - 1))
      }
    }

    if (output == "text") {
      #caption <- Caption(caption, attr(x, "caption"))
      #note <- Note(note, attr(x, "note"))
      if (!is.null(tbl$header_above))
        names(x) <-
          ifelse(tbl$header_above2 == "",
                 tbl$header,
                 paste0(tbl$header_above2, "_", tbl$header))
      else{
        names(x) <- tbl$header
      }
      if(is.numeric(wrap)) {
        x[[1]] <-
          wrap_character(x[[1]],
                         width = wrap,
                         sep =  "\n")
      }

      cat("\n", caption, "\n")
      print(data.frame(x))
      if (is.character(note))
        cat("\n", note, "\n\n")
    }
    else if (output == "html" | output == "markdown_html") {

      if(is.numeric(wrap))
        x[[1]] <- wrap_span(x[[1]], wrap, sep_start, sep_close)

      # das macht noch pronbleme
      # if (wrap_result) x[-1] <- wrap_span_symol(x[-1], sep_start, sep_close)
      # wrap_column <- 15
      if (is.numeric(wrap_column))
        tbl$header <- wrap_span(tbl$header, wrap_column, sep_start, sep_close)
      tbl$cgroup <- wrap_span(tbl$cgroup, wrap_column, sep_start, sep_close)

      res <- htmlTable::htmlTable(
        x = insert_nbsp(x),
        header = tbl$header,
        rnames = FALSE,
        # rowlabel = NULL, caption = NULL, tfoot = NULL, label = NULL,
        rgroup = rgroup,
        n.rgroup = n.rgroup,
        cgroup  = tbl$cgroup,
        n.cgroup  = tbl$n.cgroup
        # tspanner = NULL, n.tspanner = NULL, total = NULL, ctable = TRUE,
        # compatibility = getOption("htmlTableCompat", "LibreOffice"),
        # cspan.rgroup = "all", escape.html = FALSE
      )


      # Copy-Paste problem mit Word kann nicht mit   htmlTable::setHtmlTableTheme behoben werden!
       res <- gsub("grey;", "black;", res)
      if (output == "html") {
        HTML_default(paste0(
          '<div style="margin: 20px 0;">\n<i>', caption, '</i>\n\n',
          res,
          '\n\n<i><small>', note, '</small></i>\n</div>\n\n' )
        )

      } else{
        # Markdown
        print(res)
      }
    }
    else if (output == "latex") {
      x <- cleanup_nbsp(x)

      if (is.null(tbl$header_above)) {
        print(kableExtra::kable_styling(
          knitr::kable(
            x,
            format = "latex",
            #  wegen kableExtra in stp25output ( Null ist aber die Default Einstellung)
            #  die Caption wird bei Null oberhalb der Tabelle angebracht bei
            #  Latex am Rand (Margin)
            row.names = FALSE,
            col.names = tbl$header,
            booktabs = booktabs,
            caption = caption,
            linesep = linesep
          ),
          latex_options = latex_options
        ))
      }
      else {
        print(
          kableExtra::add_header_above(
            kableExtra::kable_styling(
              knitr::kable(
                x,
                format = "latex",
                row.names = FALSE,
                col.names = tbl$header,
                booktabs = booktabs,
                caption = caption,
                linesep = linesep
              ),
              latex_options = latex_options
            ),
            tbl$header_above
          )
        )
      }

      if (is.character(note))
        Text(note)
    }
    else if (output == "save_as_md") {
      x <- cleanup_nbsp(x)
      p_table <-  knitr::kable(x, format = "pipe")
      cat(p_table,
          file = HTMLGetFile(),
          sep = "\n",
          append = TRUE)
      if (is.character(note) & note !=  "")
        cat("\n: ", caption,
            "\n",  note, "\n\n", file = HTMLGetFile(), sep ="", append = TRUE)
      else
        cat("\n: ", caption, "\n\n", file = HTMLGetFile(), sep ="", append = TRUE)
    }
    else{
      x <- cleanup_nbsp(x)

      if (!is.null(tbl$header_above))
        tbl$header <-
          ifelse(tbl$header_above2 == "",
                 tbl$header,
                 paste0(tbl$header_above2, " / ", tbl$header))

      print(
        knitr::kable(
          x,
          row.names = FALSE,
          col.names = tbl$header,
          booktabs = booktabs,
          caption = caption,
          format = output,
          linesep = linesep
        )
      )
      if (is.character(note))
        cat("\n", note, "\n\n")
    }

    invisible(input_x)
  }




Output_old_dataframe <-
  function(x,
           caption = NULL,
           note = NULL,
           col.names=NULL,

           select = col,
           col = NULL,
           row = NULL,
           wrap = get_opt("table", "wrap"),
           wrap_column = TRUE,
           wrap_result = get_opt("table", "wrap_result"),
           sep_start = "<br>",  # ' <span style="display: block;"> ',
           sep_close =  "",   # ' </span>',
           na.rm = TRUE,

           output =  which_output(),
           header = col.names,



           split_header = TRUE,
           css.table = 'padding-left: .5em; padding-right: .2em;',
           css.cell = 'padding-left: .5em; padding-right: .2em;',
           booktabs = TRUE,
           latex_options = c("hold_position"),
           linesep = "",
           align = "l",
           rgroup = attr(x, "rgroup", TRUE),
           n.rgroup =  attr(x, "n.rgroup", TRUE),
           ...) {
    if (nrow(x) == 0){
      warnings("Achtung hier hast du mir einen lehren data.frame uebergeben??")
      return(NULL)
      }
  # Vorbereitung
  input_x <- x
  if(!is.null(select)) x <- x[select]
  if(!is.null(row)) x <- x[row,]

  if (is.null(wrap)) wrap <- FALSE
  if (is.null(wrap_result)) wrap_result <- FALSE

  if (is.logical(wrap_column))
      if (wrap_column) wrap_column <- 12

  if (na.rm)
    x <- mutate(x, across(where(is.character), ~ tidyr::replace_na(., "")))

 if (output == "docx") {
      # In spin-word geht Word.doc  nicht weil die Ausgabe nicht an knit_print weitergegeben wird.
      return(
        Output_word(x,
                    caption, note, output,
                    split_header, wrap, wrap_result)
        )
    }

 caption <- Caption(caption, attr(x, "caption"), N = attr(x, "N"))
 note <- Note(note, attr(x, "note"))
# attr(x, "caption") <- caption
# attr(x, "note") <- note

 # Tabellen-Kopf
 if (!is.null(header)) {
   if (ncol(x) > length(header)) {
     header <- append(header, names(x)[-seq_along(header)])
   } else if (ncol(x) < length(header)) {
     header <- header[seq_along(x)]
   }
 }
 tbl <- tbl_header(x, header, split_header)
 if (!is.null(rgroup)) {
   if (!is.null(names(rgroup))) {
     n.rgroup <- as.vector(rgroup)
     rgroup <- names(rgroup)
     if (n.rgroup[1L] != 1) {
       rgroup <- c("", rgroup)
       n.rgroup <- c(1, n.rgroup)
     }
     n.rgroup <-  c(diff(n.rgroup - 1))
   }
 }

 if (output == "text") {
      #caption <- Caption(caption, attr(x, "caption"))
      #note <- Note(note, attr(x, "note"))
      if (!is.null(tbl$header_above))
        names(x) <-
        ifelse(tbl$header_above2 == "",
               tbl$header,
               paste0(tbl$header_above2, "_", tbl$header))
      else{
        names(x) <- tbl$header
      }
      if(is.numeric(wrap)) {
        x[[1]] <-
          wrap_character(x[[1]],
                                  width = wrap,
                                  sep =  "\n")
        }

      cat("\n", caption, "\n")
      print(data.frame(x))
      if (is.character(note))
        cat("\n", note, "\n\n")
    }
 else if (output == "html" | output == "markdown_html") {

  if(is.numeric(wrap))
    x[[1]] <- wrap_span(x[[1]], wrap, sep_start, sep_close)

 # das macht noch pronbleme
 # if (wrap_result)
 #   x[-1] <- wrap_span_symol(x[-1], sep_start, sep_close)


  if (is.null(tbl$header_above)) {
    if (is.numeric(wrap_column))
      tbl$header <- wrap_span(tbl$header, wrap_column, sep_start, sep_close)
    res <- htmlTable::htmlTable(
      insert_nbsp(x),
      #  caption = caption,
      header = tbl$header,
      rnames = FALSE,
      rgroup = rgroup,
      n.rgroup = n.rgroup,
      align = align,
      # tfoot = note,
      escape.html = FALSE,
      css.table = css.table,
      css.cell = css.table,
      ...
    )
  }
  else{
    if (is.numeric(wrap_column))
      tbl$cgroup <- wrap_span(tbl$cgroup, wrap_column, sep_start, sep_close)

    res <- htmlTable::htmlTable(
      insert_nbsp(x),
      #  caption = caption,
      header = tbl$header,
      rnames = FALSE,
      rgroup = rgroup,
      n.rgroup = n.rgroup,
      cgroup = tbl$cgroup,
      n.cgroup = tbl$n.cgroup,
      align = align,
      # tfoot = note,
      escape.html = FALSE,
      css.table = css.table,
      css.cell = css.table,
      ...
    )
  }
  # Copy-Paste problem mit Word
  res <- gsub("grey;", "black;", res)
  if (output == "html") {
        HTML_default(paste0(
          '<div style="margin: 20px 0;">\n<i>', caption, '</i>\n\n',
          res,
          '\n\n<i><small>', note, '</small></i>\n</div>\n\n' )
        )

      } else{
        # Markdown
        print(res)
      }
    }
 else if (output == "latex") {
      x <- cleanup_nbsp(x)

      if (is.null(tbl$header_above)) {
        print(kableExtra::kable_styling(
          knitr::kable(
            x,
            format = "latex",
            #  wegen kableExtra in stp25output ( Null ist aber die Default Einstellung)
            #  die Caption wird bei Null oberhalb der Tabelle angebracht bei
            #  Latex am Rand (Margin)
            row.names = FALSE,
            col.names = tbl$header,
            booktabs = booktabs,
            caption = caption,
            linesep = linesep
          ),
          latex_options = latex_options
        ))
      }
      else {
        print(
          kableExtra::add_header_above(
            kableExtra::kable_styling(
              knitr::kable(
                x,
                format = "latex",
                row.names = FALSE,
                col.names = tbl$header,
                booktabs = booktabs,
                caption = caption,
                linesep = linesep
              ),
              latex_options = latex_options
            ),
            tbl$header_above
          )
        )
      }

      if (is.character(note))
        Text(note)
    }
 else if (output == "save_as_md") {
       x <- cleanup_nbsp(x)
       p_table <-  knitr::kable(x, format = "pipe")
       cat(p_table,
           file = HTMLGetFile(),
           sep = "\n",
           append = TRUE)
       if (is.character(note) & note !=  "")
         cat("\n: ", caption,
             "\n",  note, "\n\n", file = HTMLGetFile(), sep ="", append = TRUE)
       else
         cat("\n: ", caption, "\n\n", file = HTMLGetFile(), sep ="", append = TRUE)
     }
 else{
      x <- cleanup_nbsp(x)

      if (!is.null(tbl$header_above))
        tbl$header <-
          ifelse(tbl$header_above2 == "",
                 tbl$header,
                 paste0(tbl$header_above2, " / ", tbl$header))

      print(
        knitr::kable(
          x,
          row.names = FALSE,
          col.names = tbl$header,
          booktabs = booktabs,
          caption = caption,
          format = output,
          linesep = linesep
        )
      )
      if (is.character(note))
        cat("\n", note, "\n\n")
    }

    invisible(input_x)
  }





#' @rdname Output
#' @description Output_split data.frame anhand einer Spalte in mehere Tabellen Aufspliten.
#'
#' by ist entweder Character oder Formula
#' @export
#'
Output_split <- function(x, by, caption = "", ...) {
  if (inherits(by, "formula"))
    by <- all.vars(by)
  f <- x[by]
  pos_by <- which(names(x) %in% by)
  x_list <- split(x[-pos_by], f)
  for (i in seq_along(x_list)) {
    Output(x_list[[i]], caption = paste(caption, names(x_list)[i]), ...)
  }

  invisible(x)
}


#' @rdname Output
#' @description Output.iste: einzeln in einen data.frame transformieren
#' Wenn in einer liste ein recrusive Liste kommt wird diese mit invisible
#' zurückgegeben (das sind oft Daten)
#' @export
#'
Output.list <- function(x,
                        caption = NULL,
                        note = NULL,
                        output =  which_output(),
                        ...) {
  if (!is.null(caption)) Head5(caption)
  if (!is.null(note)) Head5(note)

  if (output == "docx") {
    if (length(x) > 1)
      Text("Weitere Tabellen:", names(x)[-1])
    x <- x[[1]]
    return(Output_word(x, ...))
  }
  else {
    res <- list()
    rtrn <- NULL
    for (i in 1:length(x)) {
      if (inherits(x[[i]], "list")) {
        if (is.data.frame(x[[i]])) print(x[[i]])
        else rtrn <- x[[i]]

       #print(names()
       # warning("Recrusive Liste!")
      }
      if (is.data.frame(x[[i]]))
      res[[i]] <- Output(x[[i]], output = output, ...)
    }
    if(is.null(rtrn)) invisible(rtrn)
    else invisible(x)
  }
}


#' Header aufbereiten
#'
#' Interne Funktion
#' @param x data.frame
#' @param split_header  spllit header
#'
#' @return list(header,header_above,cgroup,n.cgroup,header_above2,)
#' @noRd
tbl_header <-
  function(x,
           header = NULL,
           split_header = TRUE,
           split_heder.chr = "_") {

    header <- if( is.null(header)) colnames(x)
    else if(length(header)==ncol(x) ) header
    else colnames(x)

    header_above <- NULL
    cgroup <- NULL
    n.cgroup <- NULL
    a1 <- a2 <- NULL

    if (split_header) {
      result_tbl_names <- stringr::str_split(header, split_heder.chr)
      ebenen <- max(lengths(result_tbl_names), na.rm = TRUE)

      if (ebenen == 3) {
        #Fehler mit Name_name_SD abfangen
        result_tbl_names <-
          stringr::str_split(header, split_heder.chr , 2)
        ebenen <- max(lengths(result_tbl_names), na.rm = TRUE)
      }

      if (ebenen == 2) {
        a1 <- sapply(result_tbl_names, "[", 1)
        a2 <- sapply(result_tbl_names, "[", 2)

        nas <- is.na(a2)
        a2[nas] <- a1[nas]
        a1[nas] <- ""
        header <- a2
        cgroup <-  rle(a1)$values
        n.cgroup <- rle(a1)$lengths
        header_above <- n.cgroup
        # add_header_above zero-length variable macht probleme daher
        names(header_above) <-
          ifelse(nchar(cgroup) == 0, " ", cgroup)
      }
    }

    list(
      header = header,
      header_above = header_above,
      cgroup = cgroup,
      n.cgroup = n.cgroup,
      header_above2 = a1
    )
  }


#' Leehrzeiche auffüllen
#'
#' Interne Funktion Html &nbsp; ergaenzen
#' @param x data.frame
#'
#' @return data.frame
#'
insert_nbsp <- function(x) {

  return(x)
  data.frame(plyr::llply(x, function(x) {
    if (is.character(x))
      gsub(" +", '&nbsp;', x)
    else
      x
  }))
}


#' nbsp entfernen
#'
#' Interne Funktion Html &nbsp; erntfernen
#' @param x data.frame
#'
#' @return data.frame
#' @noRd
cleanup_nbsp <- function(x) {
  data.frame(plyr::llply(x, function(strg) {
    if (is.character(strg) | is.factor(strg)) {
      strg <- gsub("&nbsp;", ' ', strg)
      strg[is.na(strg)] <- ""
      strg
    }
    else
      strg
  }))
}


#' @rdname Output
#' @export
#'
Output.default <- function(x, ...) {
  rslt <- stp25tools2::fix_to_df(x)

  print(rslt)
  if (is.data.frame(rslt))
    Output.data.frame(rslt, ...)
  else {
    warning("Unbekanter Objekt-Typ: ", class(x)[1])
    x
  }
}

#' @rdname Output
#' @export
wrap_span <- function(string, width = 25,
                      sep_start =  '<span style="display: block;">',
                      sep_close =  '</span>'){
  if(is.null(string)) return(NULL)
  do_strwrap <- function(txt, width, sep_start, sep_close) {
    txt_w <- strwrap(txt, width = width)

    if (length(txt_w) == 1)
      txt_w
    else if (length(txt_w) > 1)
      paste0(txt_w[1],
             paste0(
               paste0(sep_start, txt_w[-1], sep_close),
               collapse = "")
             )
  }
  mapply(do_strwrap,
         txt =string,
         MoreArgs =
           list(width=width,
                sep_start=sep_start,
                sep_close=sep_close),
    USE.NAMES = FALSE)
}

# &nbsp;


#' @rdname Output
#' @export
wrap_span_symol <- function(x,
                            sep_start =  '<span style="display: block;">',
                            sep_close =  '</span>',
                           # symbol11 = " \\(",
                          #  symbol12 = "\\)",
                           # symbol21 = " \\[",
                           # symbol22 = "\\]",
                            symbol3 = ", p") {

  str_wrap_sym <- function(y) {
    # k_rund <- grepl(symbol11, y)
    # if (any(k_rund)) {
    #   y[k_rund] <- gsub(symbol11, paste0(sep_start, "("), y[k_rund])
    #   y[k_rund] <- gsub(symbol12, paste0(")", sep_close), y[k_rund])
    # }
    #
    # k_eckig <- grepl(symbol21, y)
    # if (any(k_eckig)) {
    #   y[k_eckig] <- gsub(symbol21, paste0(sep_start, "["), y[k_eckig])
    #   y[k_eckig] <- gsub(symbol22, paste0("]", sep_close), y[k_eckig])
    # }
    p_value <- grepl(symbol3, y)
    if (any(p_value)) {
      y[p_value] <- gsub(symbol3[p_value], paste0(sep_start, "p"), y[p_value])
      y[p_value] <- paste0(y[p_value], sep_close)
    }

    y
  }

  if (is.data.frame(x))
    dplyr::mutate(x, dplyr::across(tidyselect::all_of(names(x)), .fns = str_wrap_sym))
  else
    str_wrap_sym(x)
}


wrap_character <- function(x,
                           width = 25,  sep =  "\n",
                         #  max.lines = NULL,
                          # max.lines.char = " ...",
                           ...) {
  # removes whitespace from start and end of string
  # x <- stringr::str_squish(x)

  # # Truncate a string to maximum width
  # if (!is.null(max.lines)) {
  #   x <- sapply(x, function(z) {
  #     stringr::str_trunc(z,
  #                        width =  max.lines,
  #                        side = "right",
  #                        ellipsis = max.lines.char)
  #   })
  # }

  # um die einrückung bei factoren zu erhalten
  sep <- unlist(
    lapply(x[[1]],
           function(i){
             if (substr(i, 1, 5) == "&nbsp")
               paste0(sep,"&nbsp; &nbsp; ")
             else
               sep
           }
    ))

  if (is.numeric(width)) {
    mapply(function(txt, s)
      paste(strwrap(txt, width = width), collapse = s),
      x, sep,
      USE.NAMES = FALSE)
  }
}


