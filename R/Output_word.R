#' Output nach docx
#'
#' Geht nur direkt  und arbeitet mit flextable
#'
#' asis_output() function only works in top-level R expressions
#'
#' Wine Alternative ist die  gt-Bibilothek
#'
#' @param x data.frame
#' @param caption,note,output,split_header,wrap,wrap_result Ueberschrift usw
#' @param ... not used
#'
#' @return flextable
#' @export
#'
#' @importFrom flextable flextable set_header_df merge_h merge_v theme_vanilla set_caption
#'
Output_flex <- function(x,
                        caption = NULL,
                        note = NULL,
                      #  output =  "docx",
                      #  split_header=TRUE,
                       # wrap = get_opt("table", "wrap"),
                      #  wrap_result = get_opt("table", "wrap_result"),
                        ...) {


  caption <- Caption(caption, attr(x, "caption"), N = attr(x, "N"))
  note <- Note(note, attr(x, "note"))


#Text( "Ich bin hier ", which_output() )


Text(caption, note )

 if( which_output() == "html"){

   x[[1]] <-  gsub('&nbsp; &nbsp;', '↳',  x[[1]])

   x |>
     flextable::flextable() |>
     flextable::separate_header() |>
     theme_booktabs( bold_header = TRUE) |>
     flextable::align(align = "center", part = "header") |>
     flextable::autofit() |>
     htmltools_value() |>
     HTML_DIF()

 }
  else{

     x |>
    flextable::flextable() |>
    flextable::separate_header() |>
    flextable::align(align = "center", part = "header") |>
    theme_booktabs( bold_header = TRUE) |>
    flextable::autofit()

  }





  # tbl <- tbl_header(x, split_header=split_header )
  # x <- cleanup_nbsp(x)
  #
  # if(!is.null(wrap)) {
  #   if( is.logical(wrap)) wrap <- 25
  #   x[[1]] <- wrap_character(x[[1]], width = wrap, sep =  "\n")
  # }
  # if (!is.null(wrap_result)) {
  #
  #   x[-1] <-
  #     stp25tools2::dapply2(x[-1], function(y) {
  #       y <- gsub(" \\(", "\n(", y)
  #       y <- gsub(", p", "\np", y)
  #       gsub( "[()]", "", y)
  #     })
  # }
  #
  #
  # if (is.null(tbl$header_above)) {
  #   cat("Variante 1")
  #
  #
  #   ft <- flextable::flextable(x)
  #   # ft <- set_header_labels(ft, Solar.R = "Solar R (lang)",
  #   #                         Temp = "Temperature (degrees F)", Wind = "Wind (mph)",
  #   #                         Ozone = "Ozone (ppb)" )
  # #  ft <- set_table_properties(ft, layout = "autofit", width = .8)
  #   ft <- flextable::theme_booktabs(ft)
  #   ft <- flextable::autofit(ft, add_w = 0, add_h = 0)
  # }
  # else {
  #   tbl$header_above2[1] <- tbl$header[1]
  #   typology <- data.frame(
  #     col_keys = names(x),
  #     what = tbl$header_above2,
  #     measure = tbl$header,
  #     stringsAsFactors = FALSE
  #   )
  #   ft <- flextable::flextable(x)
  #   ft <- flextable::set_header_df(ft, mapping = typology, key = "col_keys")
  #   ft <- flextable::merge_h(ft, part = "header")
  #   ft <- flextable::merge_v(ft, part = "header")
  #   ft <- flextable::theme_booktabs(ft)
  #   ft <- flextable::autofit(ft, add_w = 0, add_h = 0)
  #   ft <- flextable::align(ft, align="center", part = "header")
  # }


 # caption <-  paste(caption, note)
 # cat("*", caption, "*", sep = "")
 # # set_caption geht nicht
 # # ft <- flextable::set_caption(ft, caption = caption)
 #  ft
 #

}



