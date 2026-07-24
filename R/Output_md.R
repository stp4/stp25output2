#' Generate a Markdown Table with Special Formatting
#'
#' @param x data.frame or tibble. The first column contains the item labels.
#'          Row names must follow these patterns:
#'          - "*__f__H" : factor header → bold first column, other cells empty
#'          - "*__f__l" : factor level → indent with prfx_in
#'          - "h__*__h" : header → bold first column, other cells empty,
#'                         all following rows until the next header are indented
#' @param caption optional caption (if NULL, taken from attr(x, "caption"))
#' @param note optional note (if NULL, taken from attr(x, "note"))
#' @param frmt_factor formatting string for factor headers (default "**")
#' @param frmt_header formatting string for general headers (default "**")
#' @param prfx_in indentation prefix for factor levels and header children (default "↳ ")
#' @param ... additional arguments passed to knitr::kable
#'
#' @return character string containing the Markdown table and caption
#' @export
#'
#' @examples
#' \dontrun{
#' require(stp25tools2)
#'
#' set.seed(1)
#' n <- 100
#' DF <-
#'   data.frame(
#'     sex = gl(2, n / 2, labels = c("male", "female")),
#'     group = gl(2, n / 2, labels = c("Control", "Treat"))[sample.int(n)],
#'     age = round(runif(n, min = 18, max = 73)),
#'     bmi = round(runif(n, min = 18, max = 30), 1),
#'     bmi.t1 = rnorm(n),
#'     bmi.t2 = rnorm(n),
#'     glucose = round(runif(n, min = 60, max = 110), 1),
#'     harnstoff = round(runif(n, min = 2, max = 8), 2),
#'     crp = c(rep(TRUE, 10), rep(FALSE, n - 10))[sample.int(n)]
#'   ) |>
#'   transform(
#'     bmi.t1 = round(bmi + bmi.t1, 2),
#'     bmi.t2 = round(bmi + bmi.t2 + as.numeric(sex) - ifelse(bmi > 28, as.numeric(group) * 2, 0) + age / 20, 1 )
#'   ) |>
#'   Label(
#'     sex = "Geschlecht",
#'     group = "Behandlung",
#'     age = "Alter",
#'     bmi = "BMI (t0)",
#'     bmi.t1 = "BMI (t1)",
#'     bmi.t2 = "BMI (t2)",
#'     glucose = "Glucose",
#'     harnstoff = "Harnstoff",
#'     crp = "CRP <10mg/l"
#'   )
#'
#'
#'
#' ## -----------------------------------------------------------------------------
#' set_opt(
#'   mean = list(style = 4, plusmin_str = " ± "),
#'   median = list(digits = 0, style = 1),
#'   percent = list(style = 2, null_percent_sign = " . ")
#' )
#'
#' ## -----------------------------------------------------------------------------
#' rslt1 <- DF |>
#'   Tbll_desc(
#'     sex,
#'     group,
#'     age[median, 0],
#'     bmi[median, 2],
#'     "Labor",
#'     glucose[0],
#'     harnstoff[2],
#'     by = ~ group,
#'     include.total = TRUE,
#'     include.test = TRUE
#'   )
#'
#'
#' Output_md(rslt1)
#'
#'
#'
#' library(ellmer)
#' library(glue)
#'
#' markdown_table <- Output_md(rslt1)
#'
#' # Prompt-Vorlage definieren
#' prompt_template <- "
#' Role: You are an expert biostatistician writing a formal medical results section.
#'
#' Task: Summarize the group comparisons from the table below.
#'
#'
#' Constraints:
#' - Output language: German (formal, academic prose).
#' - Continuous flow text only. No bullet points, no markdown formatting inside the text.
#' - Do not repeat every single row; highlight key significant findings (p < 0.05) and relevant descriptive trends.
#'
#'
#' {markdown_table}
#'
#' "
#'
#' # Prompt für ellmer befüllen
#' final_prompt <- glue(prompt_template,
#'                      markdown_table = markdown_table)
#' final_prompt
#'
#'
#' # An das LLM senden
#' chat <- chat_ollama(model = "llama3.2")
#' ergebnis <- chat$chat(final_prompt)
#' #
#'
#' cat(ergebnis)
#'
#'
#' #'
#' }
Output_md <- function(x,
                      caption = NULL,
                      note = NULL,
                      frmt_factor = "**",
                      frmt_header = "**",
                      prfx_in = "↳ ",
                      add_info = TRUE,
                      ...) {
llm_prompt <- ""



  # ---- retrieve row names ----
  rn <- rownames(x)
  # ---- caption and note ----
  if (is.null(caption)) caption <- attr(x, "caption")
  if (is.null(note))    note    <- attr(x, "note")

  cap_text <- paste(c(caption, note), collapse = " ")
  # ---- copy data, blank other columns for header rows ----
  y <- x
  n_col <- ncol(y)

  #---- Tbll_desc --------------------------
  if (attr(x, "stp25") =="tbll_desc") {
    group_statistic <-  attr(x, "group_statistic")
    if (!is.null(group_statistic))
      group_statistic <- paste0("\n\nGroup statistic:\n * ", group_statistic, "\n\n")
    else
      group_statistic <- ""

    llm_prompt <-
      paste0(
        " * Indented lines marked with the '↳' character are subcategories (or dummy variables) of the main variable directly above them.\n",
         collect_tbll_desc_info(x),
         group_statistic
               )

    inside_header <- FALSE

    for (i in seq_len(nrow(y))) {
      type <- get_row_type(rn[i])
      text <- y[[1]][i]
      if (type == "header") {
        inside_header <- TRUE
        # bold first column, blank others
        y[[1]][i] <- paste0(frmt_header, text, frmt_header)
        for (j in 2:n_col) y[[j]][i] <- ""

      } else if (type == "factor_header") {
        # bold first column, blank others; indent if inside a header
        formatted <- paste0(frmt_factor, text, frmt_factor)
        if (inside_header) formatted <- paste0(prfx_in, formatted)
        y[[1]][i] <- formatted

      } else if (type == "factor_level") {
        # indent and trim leading spaces
        text_trim <- trimws(text, which = "left")
        y[[1]][i] <- paste0(prfx_in, text_trim)
        # other columns stay as they are
      } else { # normal row
        if (inside_header) {
          y[[1]][i] <- paste0(prfx_in, text)
        } else {
          y[[1]][i] <- text
        }
        # other columns unchanged
      }
    }



  }
  else if (attr(x, "stp25") == "tbll_regression") {
    llm_prompt <- " * Regression model parameters\n * Indented lines marked with the '↳' character are GOF."
    gofs <- grep("Goodnes of fit", y[[1]] )
    y[[1]][gofs] <- paste0(frmt_header,  y[[1]][gofs], frmt_header)
    gofs <- (gofs+1): nrow(y)
    y[[1]][gofs] <- paste0(prfx_in,  y[[1]][gofs])

    for(i in 2:n_col) {y[[i]] <- ifelse( is.na(y[[i]]), "", y[[i]])}
    model_info<- attr(y, "model_info")

    for(i in names(model_info)) {
      model_info_i <- unlist(model_info[[i]])
      llm_prompt <- paste0(llm_prompt, "\n\nModel Name: ", i, "\n",
                      paste0(
                        paste0("   ", names(model_info_i), ": ", model_info_i),
                        collapse = "\n"))



    }


  }

  # ---- generate markdown table ----
  # Use pipe table format, left-align all columns (can be changed via ...)

  tbl <- paste(knitr::kable(y, format = "pipe", align = "l", ...), collapse = "\n")
  # tbl <- paste(pander::pander(y, style = "grid" ), collapse = "\n")

  if (nchar(cap_text) > 0) {
    # add a caption line (common in markdown: "Table: ...")
    tbl <- paste(tbl, paste0("\n\n: ", cap_text), sep = "")
  }

  if(add_info) {

    tbl <-
      paste0(
      "Table Formatting & Structure Notes:\n",

      llm_prompt,
      "\n\n\nInput Table:\n\n\n",
      tbl)
  }

  # return as character string
  Text_md(tbl)

  invisible(tbl)
}



collect_tbll_desc_info <-
  function(x,
           caption = "Univariate Description Tabel",
           test_stat = attr(x, "note")) {
  test_stat_in <- NULL
  test_format <- ""
  used_tests<- NULL
  methodology_context <- ""
  if (test_stat != "") {
    dummy_dat <-
      data.frame(
        x = 1:12,
        y2 = factor(c("a", "a", "a", "a", "a", "a", "b", "b", "b", "b", "b", "b")),
        y3 = factor(c("a", "a", "a", "a", "c", "c", "c", "c", "b", "b", "b", "b")),
        group = factor(c("a", "a", "b", "b", "a", "a", "a", "b", "b", "b", "b", "a")),
        group2 = factor(c("a", "b", "a", "a", "a", "b", "a", "a", "b", "b", "b", "b"))
      )

    tx<- "n.a."
    if (grepl("(spearman2)", test_stat)) {
      used_tests<- c(used_tests, "spearman2")
      test_stat_in <- c(test_stat_in, "spearman2")
      tx <- stp25tools2:::spearmanTest2(x ~ +group, dummy_dat)
      test_format <- c(test_format, paste0("  - spearman2: ", tx))
    }
    if (grepl("(wilcox)", test_stat)) {
      used_tests<- c(used_tests, "wilcox")
      test_stat_in <- c(test_stat_in, "wilcox")
      tx <- stp25tools2:::WilkoxTest2(x ~ +y2, dummy_dat)
      test_format <- c(test_format, paste0("  - wilcox: ", tx))
    }
    if (grepl("(kruskal)", test_stat)) {
      used_tests<- c(used_tests, "kruskal")
      test_stat_in <- c(test_stat_in, "kruskal")
      tx <- stp25tools2:::KruskalTest2(x ~ +y3, dummy_dat)
      test_format <- c(test_format, paste0("  - kruskal: ", tx))
    }
    if (grepl("(ttest)", test_stat)) {
      used_tests<- c(used_tests, "ttest")
      test_stat_in <- c(test_stat_in, "ttest")
      tx <- stp25tools2:::TTest2(x ~ +y2, dummy_dat)
      test_format <- c(test_format, paste0("  - ttest: ", tx))
    }
    if (grepl("(aov)", test_stat)) {
      used_tests<- c(used_tests, "aov")
      test_stat_in <- c(test_stat_in, "aov")
      tx <- stp25tools2:::Aov2(x ~ +y3, dummy_dat)
      test_format <- c(test_format, paste0("  - aov: ", tx))
    }

    if (grepl("(chisq)", test_stat)) {
      used_tests<- c(used_tests, "chisq")
      test_stat_in <- c(test_stat_in, "chisq")
      tx <- stp25tools2:::chisqTest2(~y3+group, dummy_dat)
      test_format <- c(test_format, paste0("  - chisq: ", tx))
    }
    if (grepl("(fisher)", test_stat)) {
      used_tests<- c(used_tests, "fisher")
      test_stat_in <- c(test_stat_in, "fisher")
      tx <- stp25tools2:::fisherTest2(~y2+group2, dummy_dat)
      test_format <- c(test_format, paste0("  - fisher: ", tx))
    }
    if (grepl("(binomial)", test_stat)) {
      used_tests<- c(used_tests, "binomial")
      test_stat_in <- c(test_stat_in, "binomial")
      tx <- stp25tools2:::gml_binomial(~y2+group, dummy_dat)
      test_format <- c(test_format, paste0("  - binomial: ", tx))
    }
    if (grepl("(ordTest)", test_stat)) {
      used_tests<- c(used_tests, "ordTest")
      test_stat_in <- c(test_stat_in, "ordTest")
      tx <- stp25tools2:::ordTest(ch ~ age, data.frame(ch = cut(rnorm(n, 200, 25), 2), age = rnorm(n, 50, 10)))
      test_format <- c(test_format, paste0("  - ordTest: , tx"))
    }

    test_format <- paste(test_format, collapse = "\n")
    test_stat <-   paste0("\n  - inference statistics name: ",
                          get_opt("table", "measure.name.statistics"))


  }
  else{
    test_stat<- ""
  }


  if (length(used_tests) > 0) {
    methodology_context <-
      paste0("\n * Methodology context:\n",
             paste(llm_stat_templates[used_tests], collapse = "\n"))
  }

  paste0(" * Type: ",caption, #"\n",
        # " * Header:\n  - measure name: ", stp25tools2::get_opt("table", "measure.name.m"),
          test_stat,"\n",
         " * Format:\n",
         "  - median: ", stp25tools2:::calc_median(1:5), "\n",
         "  - mean: ", stp25tools2:::calc_mean(1:5),"\n",
         "  - percent: " ,as.character(stp25tools2:::calc_percent(gl(2, 8, labels = c("Control", "Treat")))[1]),
        test_format,
       methodology_context

  )
}

# Vorlagen-Sammlung für univariate statistische Testverfahren
llm_stat_templates <- list(

  # 1. Spearman2 (Hmisc)
  spearman2 = "  - spearman2: Group comparisons for continuous/ordinal variables were performed using the rank-based spearman2() procedure (Hmisc package). Test statistics are reported as F values derived from ranked data with associated p-values.",

  # 2. Wilcoxon / Mann-Whitney U Test
  wilcox = "  - wilcox: Two-group non-parametric comparisons for continuous variables were conducted using the two-sided Wilcoxon rank-sum test (stats::wilcox.test). Test statistics are reported as W values with associated p-values.",

  # 3. Kruskal-Wallis H-Test
  kruskal = "  - kruskal: Multi-group non-parametric comparisons were evaluated using the Kruskal-Wallis H-test (stats::kruskal.test). Test statistics are reported as H values with associated p-values..",

  # 4. Student's / Welch's T-Test
  ttest = "  - ttest: Two-group parametric comparisons for continuous variables were evaluated using two-sided t-tests (stats::t.test). Test statistics are reported as t(df) with corresponding p-values.",

  # 5. Type III ANOVA (car::Anova)
  aov = "  - aov: Parametric multi-group or multivariable comparisons were analyzed using Type III Analysis of Variance (car::Anova). Test statistics are reported as F(df_num, df_den) with associated p-values.",

  # 6. Pearson Chi-Squared Test
  chisq = "  - chisq: Categorical group comparisons were evaluated using Pearson's Chi-squared test without continuity correction (stats::chisq.test). Test statistics are reported as X2(df) with associated p-values.",

  # 7. Fisher's Exact Test
  fisher = "  - fisher: Categorical group comparisons with small expected cell counts were assessed using Fisher's exact test (stats::fisher.test). Results are reported as OR values with exact p-values with associated p-values..",

  # 8. Binomial Logistic Regression (GLM)
  binomial = "  - binomial: Univariable associations for binary outcomes were evaluated using binomial logistic regression (stats::glm). Test statistics are reported as  Likelihood Ratio Chi-squared values with associated p-values..",

  # 9. Ordinal Logistic Regression (rms::lrm)
  ordTest = "  - ordTest: Ordinal outcome comparisons were analyzed using proportional odds ordinal logistic regression (rms::lrm). Test statistics are reported as Likelihood Ratio Chi-squared values with associated p-values.."
)




# ---- helper to determine row type ----
get_row_type <- function(rn) {
  if (grepl("__f__H$", rn)) return("factor_header")
  if (grepl("__f__l$", rn)) return("factor_level")
  if (grepl("^h__.*__h$", rn)) return("header")
  return("normal")
}

# require(stp25output2)
# require(stp25tools2)
#
# #
# ols1 <- lm(case ~ age + parity, data = infert )             # Haupteffekte
# # ols2 <- lm(mpg ~ wt * hp, data = mtcars)               # + Interaktion wt:hp
# log1 <- glm(case ~ age + parity, data = infert,
#             family = binomial(link = "logit"))
# Tbll_regression(OLS=ols1, "GLM-logit" = log1) |> Output_md()



#Output_md(rslt1)

