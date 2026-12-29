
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

# create reference choice list for drop down
make_kobo_choice_reference <- function(kobo_path,
                                       language = "English") {

  survey  <- openxlsx::read.xlsx(kobo_path, sheet = "survey")
  choices <- openxlsx::read.xlsx(kobo_path, sheet = "choices")

  survey_label_col <- paste0("label::", language)
  choice_label_col <- paste0("label::", language)

  # ------------------------------------------------------------
  # Check columns
  # ------------------------------------------------------------

  required_survey <- c("type", "name", survey_label_col)

  if (!all(required_survey %in% names(survey))) {
    stop(
      "Missing survey columns: ",
      paste(
        setdiff(required_survey, names(survey)),
        collapse = ", "
      )
    )
  }

  required_choices <- c(
    "list_name",
    "name",
    choice_label_col
  )

  if (!all(required_choices %in% names(choices))) {
    stop(
      "Missing choices columns: ",
      paste(
        setdiff(required_choices, names(choices)),
        collapse = ", "
      )
    )
  }


  # ------------------------------------------------------------
  # Get select questions
  # ------------------------------------------------------------

  questions <- survey %>%
    dplyr::filter(
      stringr::str_detect(
        type,
        "^select_(one|multiple)\\s+"
      )
    ) %>%
    dplyr::mutate(
      list_name = stringr::str_remove(
        type,
        "^select_(one|multiple)\\s+"
      )
    ) %>%
    dplyr::select(
      question_name = name,
      question_label = dplyr::all_of(survey_label_col),
      type,
      list_name
    )


  # ------------------------------------------------------------
  # Build choices for each question
  # ------------------------------------------------------------

  question_choices <- lapply(
    seq_len(nrow(questions)),
    function(i) {

      q <- questions[i, ]

      x <- choices %>%
        dplyr::filter(
          list_name == q$list_name
        ) %>%
        dplyr::filter(
          !is.na(name),
          !is.na(.data[[choice_label_col]])
        ) %>%
        dplyr::transmute(
          choice = paste0(
            name,
            " (",
            .data[[choice_label_col]],
            ")"
          )
        ) %>%
        dplyr::pull(choice)

      x
    }
  )


  # ------------------------------------------------------------
  # Make equal-length columns
  # ------------------------------------------------------------

  max_choices <- max(
    lengths(question_choices),
    na.rm = TRUE
  )

  question_choices <- lapply(
    question_choices,
    function(x) {
      length(x) <- max_choices
      x
    }
  )


  # ------------------------------------------------------------
  # Create final data frame
  # ------------------------------------------------------------

  output <- as.data.frame(
    question_choices,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )

  names(output) <- questions$question_name

  output
}


#-----------------------------------------------------------------------------
# fix_select_multiple()
# rebuild select_multiple main columns from one-hot columns
#-----------------------------------------------------------------------------
fix_select_multiple <- function(df, all_zero_value = NA_character_) {

  # find all one-hot columns
  one_hot_cols <- grep("\\.", names(df), value = TRUE)

  if (length(one_hot_cols) == 0) {
    return(df)
  }

  # identify main questions
  main_cols <- unique(sub("\\..*$", "", one_hot_cols))

  for (main_col in main_cols) {

    # corresponding one-hot columns
    cols <- one_hot_cols[
      sub("\\..*$", "", one_hot_cols) == main_col
    ]

    # choice names
    choices <- sub(
      paste0("^", main_col, "\\."),
      "",
      cols
    )

    # rebuild main column
    df[[main_col]] <- apply(
      df[cols],
      1,
      function(x) {

        selected <- choices[
          !is.na(x) & x == 1
        ]

        if (length(selected) > 0) {
          return(paste(selected, collapse = " "))
        }

        if (all(is.na(x))) {
          return(NA_character_)
        }

        return(all_zero_value)
      }
    )
  }

  df
}


#-----------------------------------------------------------------------------
# proper_log()
# add question type and clean new_value in the log
#-----------------------------------------------------------------------------
proper_log <- function(log_df, survey_df) {

  survey_df <- survey_df %>%
    select(type, name) %>%
    filter(!type %in% c(
      "begin_group", "end_group",
      "begin_repeat", "end_repeat"
    )) %>%
    mutate(
      type = case_when(
        str_starts(type, "select_one") ~ "select_one",
        str_starts(type, "select_multiple") ~ "select_multiple",
        TRUE ~ type
      )
    )


  log_df <- log_df %>%
    filter(change_type %in% c("update", "delete_response")) %>%
    left_join(survey_df, by = c("question" = "name")) %>%
    mutate(
      new_value = case_when(
        type == "select_one" ~ str_remove(new_value, " .*"),
        TRUE ~ new_value
      )
    )

  return(log_df)
}


#-----------------------------------------------------------------------------
# find_empty_select_multiple()
# find rows where select_multiple has no selected choices
#-----------------------------------------------------------------------------

find_empty_select_multiple <- function(df) {

  one_hot_cols <- grep("^[^.]+\\..+$", names(df), value = TRUE)

  if (length(one_hot_cols) == 0) {
    return(data.frame(
      question = character(0),
      issue_count = integer(0)
    ))
  }

  main_cols <- sub("\\..*$", "", one_hot_cols)

  group_counts <- table(main_cols)
  main_cols <- names(group_counts[group_counts >= 2])

  issues <- data.frame(
    question = character(0),
    issue_count = integer(0)
  )

  for (main_col in main_cols) {

    cols <- one_hot_cols[
      sub("\\..*$", "", one_hot_cols) == main_col
    ]

    values <- suppressWarnings(
      sapply(df[cols], as.numeric)
    )

    # ignore rows where all one-hot values are NA
    all_na <- rowSums(!is.na(values)) == 0

    # issue: at least one value exists, but none is 1
    empty <- rowSums(values == 1, na.rm = TRUE) == 0

    issue_count <- sum(empty & !all_na)

    if (issue_count > 0) {
      issues <- rbind(
        issues,
        data.frame(
          question = main_col,
          issue_count = issue_count
        )
      )
    }
  }

  issues
}
#-----------------------------------------------------------------------------
# restore_unchanged_columns()
# restore columns that were not changed in the cleaning log
#-----------------------------------------------------------------------------

restore_unchanged_columns <- function(clean_df, raw_df, cleaning_log) {

  # columns actually changed by the cleaning log
  changed_cols <- cleaning_log %>%
    filter(change_type == "update") %>%
    pull(question) %>%
    unique()

  # columns that were not changed
  unchanged_cols <- setdiff(
    names(raw_df),
    changed_cols
  )

  # only restore columns that exist in clean data
  unchanged_cols <- intersect(
    unchanged_cols,
    names(clean_df)
  )

  # match clean rows to original rows using uuid
  raw_match <- match(
    clean_df$uuid,
    raw_df$uuid
  )

  for (col in unchanged_cols) {
    clean_df[[col]] <- raw_df[[col]][raw_match]
  }

  clean_df
}



#-----------------------------------------------------------------------------
# integrate_clog()
# apply a cleaning log directly to a list of datasets
#-----------------------------------------------------------------------------

integrate_clog <- function(dfs, log) {

  # check required log columns
  required_cols <- c(
    "dataset",
    "uuid",
    "question",
    "new_value",
    "change_type"
  )

  missing_cols <- setdiff(required_cols, names(log))

  if (length(missing_cols) > 0) {
    stop(
      "Missing columns in cleaning log: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  # process each dataset
  for (dataset_name in names(dfs)) {

    cat("\nProcessing:", dataset_name, "\n")

    # get log for this dataset
    dataset_log <- log %>%
      filter(dataset == dataset_name)

    if (nrow(dataset_log) == 0) {
      cat("  No cleaning log found\n")
      next
    }

    # check that uuid column exists
    if (!"uuid" %in% names(dfs[[dataset_name]])) {
      stop(
        "Dataset '", dataset_name,
        "' does not contain a 'uuid' column."
      )
    }

    df <- dfs[[dataset_name]]

    #--------------------------------------------------
    # update responses
    #--------------------------------------------------

    update_log <- dataset_log %>%
      filter(change_type == "update")

    if (nrow(update_log) > 0) {

      for (i in seq_len(nrow(update_log))) {

        uuid <- update_log$uuid[i]
        question <- update_log$question[i]
        new_value <- update_log$new_value[i]

        # check question exists
        if (!question %in% names(df)) {
          stop(
            "Question '", question,
            "' from cleaning log was not found in dataset '",
            dataset_name, "'."
          )
        }

        # update all records
        if (uuid == "all_data") {

          df[[question]] <- new_value

        } else {

          # update specific UUID
          idx <- df$uuid == uuid

          if (any(idx, na.rm = TRUE)) {
            df[[question]][idx] <- new_value
          }
        }
      }
    }

    #--------------------------------------------------
    # delete response
    #--------------------------------------------------

    delete_response_log <- dataset_log %>%
      filter(change_type == "delete_response")

    if (nrow(delete_response_log) > 0) {

      for (i in seq_len(nrow(delete_response_log))) {

        uuid <- delete_response_log$uuid[i]
        question <- delete_response_log$question[i]

        if (!question %in% names(df)) {
          stop(
            "Question '", question,
            "' from cleaning log was not found in dataset '",
            dataset_name, "'."
          )
        }

        if (uuid == "all_data") {

          df[[question]] <- NA

        } else {

          idx <- df$uuid == uuid

          if (any(idx, na.rm = TRUE)) {
            df[[question]][idx] <- NA
          }
        }
      }
    }

    #--------------------------------------------------
    # delete survey
    #--------------------------------------------------

    delete_survey_log <- dataset_log %>%
      filter(change_type == "delete_survey")

    if (nrow(delete_survey_log) > 0) {

      delete_uuids <- delete_survey_log$uuid

      df <- df %>%
        filter(!uuid %in% delete_uuids)
    }

    #--------------------------------------------------
    # fix select_multiple parent columns
    #--------------------------------------------------

    df <- fix_select_multiple(df)

    # save back to list
    dfs[[dataset_name]] <- df

    cat(
      "  Applied:",
      nrow(update_log), "updates,",
      nrow(delete_response_log), "response deletions,",
      nrow(delete_survey_log), "survey deletions\n"
    )
  }

  return(dfs)
}


#-----------------------------------------------------------------------------
# integrate_log_updates()
# Apply new values from a log to multiple data frames
#
# log_df: columns = uuid, question, new_value
# data_list: named list of data frames, each containing uuid
#-----------------------------------------------------------------------------
integrate_log_updates <- function(
    data_list,
    log_df
) {

  for (df_name in names(data_list)) {

    df <- data_list[[df_name]]

    # Skip data frames without uuid
    if (!"uuid" %in% names(df)) {
      next
    }

    # Apply log entries
    logs <- log_df %>%
      dplyr::filter(uuid %in% df$uuid)

    if (nrow(logs) == 0) {
      next
    }

    for (i in seq_len(nrow(logs))) {

      row_index <- match(logs$uuid[i], df$uuid)
      question  <- logs$question[i]

      # Skip unknown columns
      if (!question %in% names(df)) {
        warning(
          "Column '", question,
          "' not found in ", df_name
        )
        next
      }

      df[row_index, question] <- logs$new_value[i]
    }

    data_list[[df_name]] <- df
  }

  data_list
}


#-----------------------------------------------------------------------------
# convert_to_numeric()
# convert char columns to numeric if applicable
#
#-----------------------------------------------------------------------------
convert_to_numeric <- function(df) {

  df <- df %>%
    mutate(
      across(
        where(is.character),
        ~ {
          x <- suppressWarnings(as.numeric(.x))

          if (all(is.na(x) == is.na(.x))) {
            x
          } else {
            .x
          }
        }
      )
    )

  return(df)
}



#-----------------------------------------------------------------------------
# merge_clogs()
# merge all clogs
#
#-----------------------------------------------------------------------------
merge_clogs <-  function(folder_path) {

  # required columns
  required_cols <- c(
    "uuid",
    "question",
    "issue",
    "old_value",
    "new_value",
    "change_type",
    "enumerator",
    "organization",
    "admin2_label"
  )

  # get excel files
  files <- list.files(
    path = folder_path,
    pattern = "\\.xlsx?$",
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(files) == 0) {
    stop("No Excel files found in the specified folder.")
  }

  # read and merge logs
  logs <- purrr::map_dfr(files, function(file) {

    tryCatch({

      data <- openxlsx::read.xlsx(
        file,
        sheet = "logs"
      )

      # add missing columns
      missing_cols <- setdiff(required_cols, names(data))
      data[missing_cols] <- NA_character_

      # select required columns and convert to character
      data <- data %>%
        dplyr::select(dplyr::all_of(required_cols)) %>%
        dplyr::mutate(dplyr::across(dplyr::everything(), as.character))

      data

    }, error = function(e) {

      warning(
        sprintf(
          "Could not read %s: %s",
          basename(file),
          e$message
        )
      )

      NULL
    })
  })

  return(logs)
}



#-----------------------------------------------------------------------------
# add_labels_to_long_analysis()
# add labels from kobo tool to the long analysis and
# arrange the result following the kobo survey order
#-----------------------------------------------------------------------------
add_labels_to_long_analysis <- function(df,
                                        survey,
                                        choices,
                                        label_col = NULL,     # e.g. "label::English"; auto-detected if NULL
                                        add_group_labels = TRUE,
                                        fallback_to_name = TRUE,
                                        arrange_by_survey = TRUE) {

  # --- pick label column (first column starting with "label") ---
  if (is.null(label_col)) {
    label_col <- grep("^label", names(survey), value = TRUE)[1]
    if (is.na(label_col)) stop("No label column found in survey sheet.")
  }
  if (!label_col %in% names(choices)) stop("`", label_col, "` not found in choices sheet.")

  # --- question lookup: name -> label + list_name + position in survey ---
  q_lookup <- survey %>%
    mutate(q_order = row_number()) %>%
    filter(!is.na(name)) %>%
    mutate(
      list_name = if_else(
        str_detect(type, "^select_(one|multiple)"),
        str_trim(str_remove(type, "^select_(one|multiple)(_from_file)?\\s+")),
        NA_character_
      )
    ) %>%
    distinct(name, .keep_all = TRUE) %>%
    transmute(name, list_name, question_label = .data[[label_col]], q_order)

  # --- choice lookup: list_name + name -> label + position in choices ---
  c_lookup <- choices %>%
    mutate(c_order = row_number()) %>%
    filter(!is.na(list_name), !is.na(name)) %>%
    transmute(list_name, name = as.character(name),
              choice_label = .data[[label_col]], c_order) %>%
    distinct(list_name, name, .keep_all = TRUE)

  # --- keep original row order as the last tie-breaker ---
  df <- df %>% mutate(.row_id = row_number())

  # --- analysis_var / analysis_var_value ---
  out <- df %>%
    mutate(analysis_var_value = as.character(analysis_var_value)) %>%
    left_join(q_lookup %>% rename(analysis_var = name,
                                  analysis_var_label = question_label,
                                  list_name_av = list_name,
                                  av_q_order = q_order),
              by = "analysis_var") %>%
    left_join(c_lookup %>% rename(list_name_av = list_name,
                                  analysis_var_value = name,
                                  analysis_var_value_label = choice_label,
                                  av_c_order = c_order),
              by = c("list_name_av", "analysis_var_value")) %>%
    select(-list_name_av)

  # --- group_var / group_var_value ---
  if (add_group_labels && all(c("group_var", "group_var_value") %in% names(out))) {
    out <- out %>%
      mutate(group_var_value = as.character(group_var_value)) %>%
      left_join(q_lookup %>% rename(group_var = name,
                                    group_var_label = question_label,
                                    list_name_gv = list_name,
                                    gv_q_order = q_order),
                by = "group_var") %>%
      left_join(c_lookup %>% rename(list_name_gv = list_name,
                                    group_var_value = name,
                                    group_var_value_label = choice_label,
                                    gv_c_order = c_order),
                by = c("list_name_gv", "group_var_value")) %>%
      select(-list_name_gv)
  }

  # --- fallback: use the raw name/value when no label exists ---
  if (fallback_to_name) {
    out <- out %>%
      mutate(
        analysis_var_label       = coalesce(analysis_var_label, analysis_var),
        analysis_var_value_label = coalesce(analysis_var_value_label, analysis_var_value)
      )
    if (add_group_labels && "group_var_label" %in% names(out)) {
      out <- out %>%
        mutate(
          group_var_label       = coalesce(group_var_label, group_var),
          group_var_value_label = coalesce(group_var_value_label, group_var_value)
        )
    }
  }

  # --- arrange following the kobo survey / choices order ---
  if (arrange_by_survey) {
    out <- out %>%
      arrange(across(any_of(c("av_q_order", "av_c_order",
                              "gv_q_order", "gv_c_order",
                              ".row_id"))))
  }

  # --- drop helper columns ---
  out <- out %>%
    select(-any_of(c("av_q_order", "av_c_order",
                     "gv_q_order", "gv_c_order", ".row_id")))

  # --- put labels next to their original columns ---
  out <- out %>%
    relocate(analysis_var_label, .after = analysis_var) %>%
    relocate(analysis_var_value_label, .after = analysis_var_value)
  if ("group_var_label" %in% names(out)) {
    out <- out %>%
      relocate(group_var_label, .after = group_var) %>%
      relocate(group_var_value_label, .after = group_var_value)
  }

  out
}
