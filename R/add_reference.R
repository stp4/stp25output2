#' Add a reference to a BibTeX file and return its Quarto citation key
#'
#' @name add_reference
#' @param input Character. The DOI, ISBN, or full BibTeX entry string.
#' @param bib_file Character. Path to the BibTeX bibliography file.
#' @return Character. A Quarto citation string of the form "[@key]".
#' @export
#'
#' @examples
#'
#' library(RefManageR)
#' library(rcrossref)
#'
#' add_reference('10.1152/jappl.1991.70.2.683')
#' add_reference(citation("lattice"))
#' bibtex_from_isbn('978-0-387-75968-5')
#' add_reference('10.1152/jappl.1991.70.2.683', "Joy1991")
#'
add_reference <- function(input,
                          key = NULL,
                          bib_file = "bibliography.bib") {
  # DOI oder kompletter BibTeX?
  if( inherits(input, "citation")) {
    if( is.null( key))  key <- attributes(input )[[2]]
    bibtex_str <- toBibtex(input)
    bibtex_str <- gsub("@Book\\{,", paste0("@Book{", key, ", "), bibtex_str)
    bibtex_str <- paste(bibtex_str, collapse = "")
  }
  else if (startsWith(trimws(input), "@")) {
    bibtex_str <- input
  } else {
    bibtex_str <- tryCatch(
      rcrossref::cr_cn(input, format = "bibtex"),
      error = function(e)
        stop("Failed to retrieve DOI '", input, "': ", e$message)
    )
  }

  if (!nzchar(trimws(bibtex_str))) {
    stop("Empty BibTeX entry.")
  }

  e_key <- extract_key(bibtex_str, key)

  bibtex_str <- e_key$bib
  key <- e_key$key
  # 3. Check if the entry already exists in the bibliography file
  if (file.exists(bib_file)) {
    existing <- RefManageR::ReadBib(bib_file, check = FALSE)
    if (!(key %in% names(existing))) {
      cat(bibtex_str,
          file = bib_file,
          sep = "\n\n",
          append = TRUE)
    }
    #else{    cat("\n Existing Key:", key, "\n")}
  }
  else{
    cat("\nNew bibliography file:", bib_file, "\n")
      RSoftware <- toBibtex(citation())
      RSoftware <- gsub("@Manual\\{",   "@Manual{RSoftware", RSoftware)
    cat(RSoftware , bibtex_str,
        file = bib_file,
        sep = "\n\n",
        append = TRUE)

  }

  sprintf("[@%s]", key)
  # paste0("[@", key, "]")
}



extract_key <- function(x, key) {

  x <- trimws(x)
  m <- regexec("^@\\w+\\s*\\{\\s*([^,]+)", x, perl = TRUE)
  r <- regmatches(x, m)[[1]]

  if (length(r) < 2)
    stop("Invalid BibTeX entry.")

  if( is.null( key) )
    key <- r[2]

  cleankey <- gsub("_", "" , key)

  x <- gsub(r[2], cleankey ,x)

 list(key =cleankey, bib = x)
}



fetch_from_isbn <- function(isbn) {
  isbn_clean <- gsub("[^0-9Xx]", "", isbn)
  url <- paste0(
    "https://openlibrary.org/api/books?bibkeys=ISBN:", isbn_clean,
    "&jscmd=data&format=json"
  )
  resp <- httr::GET(url)
  httr::stop_for_status(resp, task = paste("look up ISBN", isbn))
  data <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"))
  print(names(data))
  #if(length(names(data)) == 0 ) return(NULL)
  data<- data[[1]]
  data$isbn_clean <- isbn_clean
  data
}

#' @rdname add_reference
bibtex_from_isbn <- function(isbn,
                             book) {

  book <-  fetch_from_isbn( isbn )
  if(is.null(book)) return(isbn)

  # if(length(book) == 0) return(isbn)
  authors <- book$authors$name
  #vapply(book$authors, `[[`,  "", "name")
  authors <- paste(authors, collapse = " and ")
  authors1 <-   strsplit(authors, " and ")[[1]][1] |> strsplit(" ")
  authors1 <- tolower(authors1[[1]][1])
  year <- sub(".*([12][0-9]{3}).*", "\\1", book$publish_date)
  key <- sprintf("%s%s",authors1,year)

  sprintf(
    '@book{%s,
  title     = {%s},
  author    = {%s},
  publisher = {%s},
  year      = {%s},
  isbn      = {%s}
}',
    key,
    book$title,
    authors,
    book$publishers$name,
    year,
    gsub("[^0-9Xx]", "", book$identifiers$isbn_13[[1]])
  )
}









