
#' Create a Kobo Choice Reference
#'
#' Extracts select_one, select_multiple and optionally rank
#' questions and their corresponding choices from a Kobo XLSForm.
#'
#' @param kobo_path Path to the Kobo XLSForm Excel file.
#' @param language Language used to extract labels.
#' @param label_sep Separator used to combine multiple labels.
#' @param include_name Include choice names alongside labels.
#' @param include_rank Include rank questions.
#' @param output Output format: "wide" or "long".
#'
#' @return A data frame containing the question choices.
#'
#' @export


make_kobo_choice_reference <- function(kobo_path,
                                        language       = "English",
                                        label_sep      = " / ",
                                        include_name   = TRUE,
                                        include_rank   = FALSE,
                                        output         = c("wide", "long")) {

  output <- match.arg(output)

  survey  <- openxlsx::read.xlsx(kobo_path, sheet = "survey")
  choices <- openxlsx::read.xlsx(kobo_path, sheet = "choices")

  # ------------------------------------------------------------
  # Helpers
  # ------------------------------------------------------------

  # Find the label column(s) for each requested language.
  # Exact match "label::<lang>" first, then prefix match
  # (e.g. "English" -> "label::English (en)"). NULL -> plain "label".
  resolve_label_cols <- function(df, language, sheet_name) {

    if (is.null(language)) {
      if (!"label" %in% names(df)) {
        stop("Sheet '", sheet_name, "' has no 'label' column.")
      }
      return("label")
    }

    vapply(language, function(lang) {
      exact   <- paste0("label::", lang)
      partial <- grep(paste0("^label::", lang, "\\b"), names(df), value = TRUE)

      if (exact %in% names(df)) {
        exact
      } else if (length(partial) >= 1) {
        if (length(partial) > 1) {
          warning("Several '", sheet_name, "' columns match language '", lang,
                  "'; using '", partial[1], "'.")
        }
        partial[1]
      } else {
        stop("Language '", lang, "' not found in sheet '", sheet_name,
             "'. Available: ",
             paste(grep("^label", names(df), value = TRUE), collapse = ", "))
      }
    }, character(1))
  }

  # Combine several label columns into one string, skipping NA/empty
  combine_labels <- function(df, cols, sep) {
    if (length(cols) == 1) {
      out <- trimws(as.character(df[[cols]]))
      out[!nzchar(out)] <- NA_character_
      return(out)
    }
    m <- as.matrix(df[, cols, drop = FALSE])
    apply(m, 1, function(r) {
      r <- trimws(r[!is.na(r)])
      r <- r[nzchar(r)]
      if (length(r) == 0) NA_character_ else paste(r, collapse = sep)
    })
  }

  # ------------------------------------------------------------
  # Check columns
  # ------------------------------------------------------------

  for (col in c("type", "name")) {
    if (!col %in% names(survey)) stop("Missing survey column: ", col)
  }
  for (col in c("list_name", "name")) {
    if (!col %in% names(choices)) stop("Missing choices column: ", col)
  }

  survey_label_cols <- resolve_label_cols(survey,  language, "survey")
  choice_label_cols <- resolve_label_cols(choices, language, "choices")

  # ------------------------------------------------------------
  # Get select questions
  # ------------------------------------------------------------

  select_types <- c("select_one", "select_multiple", if (include_rank) "rank")
  type_regex   <- paste0("^(", paste(select_types, collapse = "|"), ")\\s+")

  survey$type <- trimws(survey$type)

  is_select <- !is.na(survey$type) & stringr::str_detect(survey$type, type_regex)

  questions <- survey[is_select, , drop = FALSE]

  questions <- data.frame(
    question_name  = questions$name,
    question_label = combine_labels(questions, survey_label_cols, label_sep),
    question_type  = stringr::str_extract(questions$type, "^[a-z_]+"),
    list_name      = questions$type |>
      stringr::str_remove(type_regex) |>
      stringr::str_remove("\\s+or_other$") |>
      trimws(),
    stringsAsFactors = FALSE
  )

  if (nrow(questions) == 0) {
    warning("No select questions found in the survey sheet.")
    return(data.frame())
  }

  # ------------------------------------------------------------
  # Build choice strings once per list_name
  # ------------------------------------------------------------

  choices <- choices[!is.na(choices$list_name) & !is.na(choices$name), ,
                     drop = FALSE]

  choices$.label <- combine_labels(choices, choice_label_cols, label_sep)

  choices$.display <- if (include_name) {
    ifelse(is.na(choices$.label),
           as.character(choices$name),
           paste0(choices$name, " (", choices$.label, ")"))
  } else {
    ifelse(is.na(choices$.label), as.character(choices$name), choices$.label)
  }

  missing_lists <- setdiff(unique(questions$list_name),
                           unique(choices$list_name))
  if (length(missing_lists) > 0) {
    warning("List(s) used in survey but not found in choices: ",
            paste(missing_lists, collapse = ", "))
  }

  choices_by_list <- split(choices, choices$list_name)

  # ------------------------------------------------------------
  # Long output
  # ------------------------------------------------------------

  if (output == "long") {

    long <- lapply(seq_len(nrow(questions)), function(i) {
      q <- questions[i, ]
      x <- choices_by_list[[q$list_name]]
      if (is.null(x) || nrow(x) == 0) return(NULL)
      data.frame(
        question_name  = q$question_name,
        question_label = q$question_label,
        question_type  = q$question_type,
        list_name      = q$list_name,
        choice_name    = x$name,
        choice_label   = x$.label,
        choice         = x$.display,
        stringsAsFactors = FALSE
      )
    })

    return(do.call(rbind, long))
  }

  # ------------------------------------------------------------
  # Wide output (one column per question, for drop-downs)
  # ------------------------------------------------------------

  question_choices <- lapply(questions$list_name, function(ln) {
    x <- choices_by_list[[ln]]
    if (is.null(x)) character(0) else x$.display
  })

  max_choices <- max(lengths(question_choices), 1L)

  question_choices <- lapply(question_choices, function(x) {
    length(x) <- max_choices
    x
  })

  names(question_choices) <- questions$question_name

  as.data.frame(
    question_choices,
    check.names      = FALSE,
    stringsAsFactors = FALSE
  )
}

