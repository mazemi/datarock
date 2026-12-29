

#' Add Variables from a Main Dataset to a Loop Dataset
#'
#' Copies selected columns from a main survey dataset to a loop dataset
#' by matching their identifier columns. The function uses a left join,
#' preserving all records in the loop dataset.
#'
#' @param vars Character vector of column names to copy from the main dataset.
#' @param main_df Data frame containing the main survey data.
#' @param loop_df Data frame containing the loop data.
#' @param main_key Name of the matching identifier column in `main_df`.
#' Defaults to `"uuid"`.
#' @param loop_key Name of the matching identifier column in `loop_df`.
#'
#' @return A data frame containing the original loop data and the selected
#' columns from the main dataset.
#'
#' @importFrom dplyr left_join
#' @export

add_to_loop <- function(vars, main_df, loop_df, main_key = "uuid", loop_key) {

  # check requested columns
  missing_vars <- setdiff(vars, names(main_df))
  if (length(missing_vars) > 0) {
    stop("columns not found in main_df: ",
         paste(missing_vars, collapse = ", "))
  }

  # create lookup table
  lookup <- main_df[, c(main_key, vars), drop = FALSE]

  # rename key to match loop dataset
  names(lookup)[1] <- loop_key

  # join
  dplyr::left_join(loop_df, lookup, by = loop_key)
}


#' Validate Survey Responses Against Kobo XLSForm Choices
#'
#' Checks survey responses against the Kobo XLSForm `survey` and `choices`
#' sheets. It identifies invalid select_one responses, inconsistencies
#' between select_multiple main and one-hot columns, and invalid values
#' in integer and decimal questions.
#'
#' @param data Data frame containing the collected survey responses.
#' @param survey Data frame containing the Kobo XLSForm survey sheet.
#' @param choices Data frame containing the Kobo XLSForm choices sheet.
#' @param key_column Name of the unique identifier column in `data`.
#' Defaults to `"uuid"`.
#'
#' @return A data frame containing identified validation issues, including
#' the record identifier, question name, response value, issue description,
#' and question data type.
#'
#' @importFrom dplyr filter mutate select pull transmute bind_rows
#' @importFrom stringr str_detect str_remove
#' @export

check_choices <- function(data, survey, choices, key_column = "uuid") {


  logs <- list()

  # --- select_one ---
  select_one_q <- survey %>%
    filter(
      stringr::str_detect(type, "^select_one"),
      !stringr::str_detect(type, "^select_one_from_file")
    ) %>%
    mutate(
      list_name = str_remove(type, "select_one "),
      data_type = "select_one"
    ) %>%
    select(name, list_name, data_type)

  # --- select_multiple ---
  select_multi_q <- survey %>%
    dplyr::filter(str_detect(type, "^select_multiple")) %>%
    mutate(
      list_name = str_remove(type, "select_multiple "),
      data_type = "select_multiple"
    ) %>%
    select(name, list_name, data_type)

  # --- numeric ---
  numeric_q <- survey %>%
    dplyr::filter(type %in% c("integer", "decimal")) %>%
    select(name, data_type = type)

  # --- valid choices ---
  valid_choices <- choices %>%
    select(list_name, value = name)

  #  ---select_one  ---
  for (i in seq_len(nrow(select_one_q))) {

    q <- select_one_q$name[i]
    l <- select_one_q$list_name[i]
    dtype <- select_one_q$data_type[i]

    valid_vals <- valid_choices %>%
      dplyr::filter(list_name == l) %>%
      pull(value)

    if (q %in% names(data)) {

      tmp <- data %>%
        dplyr::filter(!is.na(.data[[q]]) & !(.data[[q]] %in% valid_vals)) %>%
        transmute(
          !!key_column := .data[[key_column]],
          question = q,
          value = as.character(.data[[q]]),
          issue = "invalid choice, not exist in the tool",
          data_type = dtype
        )

      logs[[length(logs) + 1]] <- tmp
    }
  }

  #  --- select_multiple  ---
  for (i in seq_len(nrow(select_multi_q))) {

    q <- select_multi_q$name[i]
    l <- select_multi_q$list_name[i]
    dtype <- select_multi_q$data_type[i]

    valid_vals <- valid_choices %>%
      dplyr::filter(list_name == l) %>%
      pull(value)

    if (!(q %in% names(data))) next

    for (choice in valid_vals) {

      col <- paste0(q, ".", choice)

      if (!(col %in% names(data))) next

      tmp <- data %>%
        dplyr::mutate(
          main_val = as.character(.data[[q]]),
          child_val = .data[[col]],
          selected_in_main = str_detect(
            paste0(" ", main_val, " "),
            paste0(" ", choice, " ")
          )
        ) %>%
        filter(
          !is.na(child_val) &
            (
              (selected_in_main & child_val != 1) |
                (!selected_in_main & child_val == 1)
            )
        ) %>%
        transmute(
          !!key_column := .data[[key_column]],
          question = col,
          value = as.character(child_val),
          issue = paste0("inconsistent value ", q, ": ", main_val),
          data_type = dtype
        )

      logs[[length(logs) + 1]] <- tmp
    }
  }

  # =========================
  # numeric
  # =========================
  for (i in seq_len(nrow(numeric_q))) {

    q <- numeric_q$name[i]
    dtype <- numeric_q$data_type[i]

    if (q %in% names(data)) {

      tmp <- data %>%
        filter(
          !is.na(.data[[q]]) &
            is.na(suppressWarnings(as.numeric(as.character(.data[[q]]))))
        ) %>%
        transmute(
          !!key_column := .data[[key_column]],
          question = q,
          value = as.character(.data[[q]]),
          issue = "inconsistent data type",
          data_type = dtype
        )

      logs[[length(logs) + 1]] <- tmp
    }
  }

  cat("check done.\n")

  bind_rows(logs)
}

#' Add Missing Choices to a Select Multiple Question
#'
#' Adds one or more missing choice columns to a select_multiple question.
#' New columns are initialized with the specified default value for records
#' where the parent question has an existing response. The new columns
#' are placed next to the existing columns of the parent question.
#'
#' @param data Data frame containing the survey data.
#' @param question_name Name of the parent select_multiple question.
#' @param new_choices Character vector of choice names to add.
#' @param default_value Value assigned to new choice columns for answered
#' records. Defaults to `0`.
#'
#' @return The input data frame with the new choice columns added.
#'
#' @export

add_select_multiple_choice <- function(data, question_name, new_choices, default_value = 0) {

  new_choices <- as.character(new_choices)

  # existing columns for this select_multiple question
  existing_cols <- grep(paste0("^", question_name, "\\."), names(data), value = TRUE)

  # rows where the parent question has any answer
  parent_answered <- if (length(existing_cols) > 0) {
    rowSums(!is.na(data[existing_cols])) > 0
  } else {
    rep(FALSE, nrow(data))
  }

  for (choice in new_choices) {

    new_col <- paste0(question_name, ".", choice)

    if (new_col %in% names(data)) {
      warning(paste("Column", new_col, "already exists. Skipping."))
      next
    }

    # create values
    values <- rep(NA_integer_, nrow(data))
    values[parent_answered] <- default_value

    # add column at the end
    data[[new_col]] <- values

    # move it after the last parent column
    parent_cols <- grep(paste0("^", question_name, "\\."), names(data))

    if (length(parent_cols) > 1) {
      new_order <- append(
        names(data)[-ncol(data)],   # all columns except the new one
        new_col,
        after = max(parent_cols[parent_cols != ncol(data)])
      )

      data <- data[, new_order, drop = FALSE]
    }
  }

  data
}


#' Add Choice Labels to Select One Responses
#'
#' Adds human-readable labels to select_one responses using the
#' survey and choices sheets from a Kobo XLSForm. Supports one or
#' multiple question names and allows selection of the label language.
#' New label columns are placed immediately after their corresponding
#' question columns.
#'
#' @param df Data frame containing the collected survey responses.
#' @param tool_path File path to the Kobo XLSForm Excel file.
#' @param question Character vector of select_one question names to label.
#' @param label_language Language of the choice labels to use.
#' Defaults to `"English"`.
#' @param column_name_extension Suffix added to question names when
#' creating label columns. Defaults to `"_label"`.
#'
#' @return The input data frame with additional columns containing
#' human-readable choice labels.
#'
#' @importFrom readxl read_excel
#' @export

add_select_one_label <- function(
    df,
    tool_path,
    question,
    label_language = "English",
    column_name_extension = "_label"
) {
  # read Kobo sheets
  survey <- readxl::read_excel(tool_path, sheet = "survey")
  choices <- readxl::read_excel(tool_path, sheet = "choices")

  # handle vector of questions
  questions <- question

  # validate questions exist in survey
  invalid_questions <- setdiff(questions, survey$name)
  if (length(invalid_questions) > 0) {
    warning(
      "The following questions were not found in the survey and will be skipped: ",
      paste(invalid_questions, collapse = ", ")
    )
    questions <- intersect(questions, survey$name)
  }

  if (length(questions) == 0) {
    stop("No valid questions found in the survey.")
  }

  # validate questions exist in dataframe
  missing_from_df <- setdiff(questions, names(df))
  if (length(missing_from_df) > 0) {
    warning(
      "The following questions were not found in the dataframe and will be skipped: ",
      paste(missing_from_df, collapse = ", ")
    )
    questions <- setdiff(questions, missing_from_df)
  }

  if (length(questions) == 0) {
    stop("No valid questions found in the dataframe.")
  }

  # find label columns
  label_cols <- grep("^label::", names(choices), value = TRUE)

  # normalize language names for matching
  normalize_language <- function(x) {
    x <- tolower(x)
    x <- gsub("\\s+", "", x)
    x <- gsub("[()_-]", "", x)
    x
  }

  # process each question
  for (q in questions) {
    # find question in survey
    question_row <- survey[survey$name == q, , drop = FALSE]

    if (nrow(question_row) == 0) {
      warning("Question not found in survey: ", q)
      next
    }

    type <- question_row$type[1]

    if (!grepl("^select_one ", type)) {
      warning("Question is not a select_one question: ", q, " (type: ", type, ")")
      next
    }

    # get choice list name
    list_name <- sub("^select_one ", "", type)

    # get relevant choices
    choice_list <- choices[choices$list_name == list_name, , drop = FALSE]

    if (nrow(choice_list) == 0) {
      warning("No choices found for list_name: ", list_name, " (question: ", q, ")")
      next
    }

    # determine which label column to use
    if (length(label_cols) > 0) {
      # try to match language
      requested <- normalize_language(label_language)
      normalized_cols <- normalize_language(
        sub("^label::", "", label_cols)
      )

      # find matching label column - fixed the grepl issue
      match_id <- which(
        normalized_cols == requested |
          sapply(normalized_cols, function(col) grepl(requested, col, fixed = TRUE)) |
          sapply(normalized_cols, function(col) grepl(col, requested, fixed = TRUE))
      )

      if (length(match_id) > 0) {
        # use matched language column
        label_col <- label_cols[match_id[1]]
        cat("\n","Using label column '", label_col, "' for question '", q, "'")
      } else {
        # no match found, fall back to "label" if available
        if ("label" %in% names(choice_list)) {
          label_col <- "label"
          warning(
            "Could not find label language '", label_language,
            "' for question '", q, "'. Using 'label' column instead. ",
            "Available language columns: ",
            paste(sub("^label::", "", label_cols), collapse = ", ")
          )
        } else {
          warning(
            "Could not find label language '", label_language,
            "' or 'label' column for question '", q,
            "'. Available columns: ",
            paste(names(choice_list), collapse = ", ")
          )
          next
        }
      }
    } else {
      # no label:: columns at all, use plain "label" if available
      if ("label" %in% names(choice_list)) {
        label_col <- "label"
        message("No language-specific label columns found. Using 'label' column for question '", q, "'")
      } else {
        warning(
          "No label columns found in choices sheet for question '", q,
          "'. Available columns: ",
          paste(names(choice_list), collapse = ", ")
        )
        next
      }
    }

    # verify the label column exists in the filtered choice_list
    if (!label_col %in% names(choice_list)) {
      warning(
        "Label column '", label_col, "' not found in choices for list_name '",
        list_name, "' (question: ", q, ")"
      )
      next
    }

    # create lookup
    lookup <- setNames(
      as.character(choice_list[[label_col]]),
      as.character(choice_list$name)
    )

    # create label column name
    label_column_name <- paste0(q, column_name_extension)

    # add label
    df[[label_column_name]] <- unname(
      lookup[as.character(df[[q]])]
    )

    # reorder columns: place label column right after question column
    col_order <- names(df)
    q_index <- which(col_order == q)
    label_index <- which(col_order == label_column_name)

    if (label_index != q_index + 1) {
      # remove label from current position
      cols_without_label <- col_order[-label_index]
      # insert after question
      new_order <- append(
        cols_without_label,
        label_column_name,
        after = q_index
      )
      df <- df[, new_order, drop = FALSE]
    }
  }

  df
}


#' Detect Arabic Text Across Data Frame Columns
#'
#' Searches the data frame for Arabic characters across all columns
#' except the specified identifier column. Each matching value is
#' returned with its record identifier and original column name.
#'
#' @param df Data frame to scan for Arabic text.
#' @param uuid_col Name of the unique identifier column to retain
#' in the output. Defaults to `"uuid"`.
#'
#' @return A data frame containing the record identifier, column name,
#' and value for each entry containing Arabic characters.
#'
#' @importFrom dplyr mutate across filter select distinct
#' @importFrom tidyr pivot_longer
#' @export

detect_arabic_text <- function(df, uuid_col = "uuid") {
  arabic_pattern <- "[\u0600-\u06FF\u0750-\u077F\u08A0-\u08FF\uFB50-\uFDFF\uFE70-\uFEFF]"

  df %>%
    # Convert all columns except uuid to character
    mutate(across(-all_of(uuid_col), as.character)) %>%
    # Pivot longer to work with columns as rows
    pivot_longer(cols = -all_of(uuid_col),
                 names_to = "column",
                 values_to = "value") %>%
    # Filter for Arabic characters
    filter(grepl(arabic_pattern, value, perl = TRUE)) %>%
    # Select uuid, column, and value
    select(all_of(uuid_col), column, value) %>%
    distinct()
}

#' Export a Data Frame to a Formatted Excel Workbook
#'
#' Creates an Excel workbook from a data frame using openxlsx.
#' The output filename includes a timestamp. The workbook includes
#' a formatted header row, a frozen header, and optional custom
#' column widths.
#'
#' @param path Output file path and filename prefix, without the
#' `.xlsx` extension.
#' @param df Data frame to export.
#' @param sheet_name Name of the Excel worksheet. Defaults to `"Sheet1"`.
#' @param column_widths Optional numeric vector of column widths.
#' Each value corresponds to a column in the data frame.
#'
#' @return A character string containing the path of the created Excel file.
#'
#' @importFrom openxlsx createWorkbook addWorksheet createStyle writeData
#' freezePane setColWidths saveWorkbook
#' @export

make_xlsx <- function(
    path,
    df,
    sheet_name = "Sheet1",
    column_widths = NULL
) {

  # add timestamp to path
  output_file <- paste0(
    path, "_",
    format(Sys.time(), "%d_%b_%Y__%H_%M"),
    ".xlsx"
  )

  wb <- createWorkbook()
  addWorksheet(wb, sheet_name)

  # header style
  header_style <- createStyle(
    fgFill = "#D9EAD3",
    textDecoration = "bold",
    halign = "center",
    border = "bottom"
  )

  writeData(
    wb,
    sheet_name,
    df,
    headerStyle = header_style
  )

  # freeze first row
  freezePane(wb, sheet_name, firstRow = TRUE)

  # column widths
  if (!is.null(column_widths)) {
    setColWidths(
      wb,
      sheet_name,
      cols = seq_along(column_widths),
      widths = column_widths
    )
  }

  saveWorkbook(
    wb,
    output_file,
    overwrite = TRUE
  )

  return(output_file)
}


#' Check for Arabic Text in a Data Frame
#'
#' Checks all columns in a data frame for Arabic characters and
#' generates a log of matching records. Unlike `detect_arabic_text()`,
#' this function returns results using the specified identifier column
#' and does not reshape the input data.
#'
#' @param data Data frame to check for Arabic text.
#' @param uuid_col Name of the unique identifier column. Defaults to `"uuid"`.
#'
#' @return A data frame containing the record identifier, column name,
#' and text value for matching entries. Returns `NULL` if no Arabic
#' text is found.
#'
#' @export

check_arabic <- function(data, uuid_col = "uuid") {

  results <- lapply(names(data), function(col) {

    x <- as.character(data[[col]])

    # check Arabic Unicode range
    has_arabic <- grepl("[\u0600-\u06FF]", x)

    if (any(has_arabic, na.rm = TRUE)) {
      data.frame(
        uuid = data[[uuid_col]][has_arabic],
        column = col,
        value = x[has_arabic],
        stringsAsFactors = FALSE
      )
    }
  })

  results <- Filter(Negate(is.null), results)

  if (length(results) == 0) {
    cat("No Arabic text found.\n")
    return(NULL)
  }

  do.call(rbind, results)
}


#' Count Non-Informative Responses by Record
#'
#' Counts occurrences of `"pnta"`, `"dnk"`, and `"999"` across
#' selected columns for each record. The counts are added as
#' three new columns to the input data frame.
#'
#' @param df Data frame containing survey responses.
#' @param exclude Character vector of column names to exclude
#' from the counts. Defaults to an empty character vector.
#'
#' @return The input data frame with three additional columns:
#' `pnta_count`, `dnk_count`, and `999_count`.
#'
#' @export


add_non_informative_counts <- function(df, exclude = character()) {

  # columns to check
  cols <- setdiff(names(df), exclude)

  # count each value per row
  df$pnta_count <- rowSums(df[cols] == "pnta", na.rm = TRUE)
  df$dnk_count  <- rowSums(df[cols] == "dnk",  na.rm = TRUE)
  df$`999_count` <- rowSums(df[cols] == "999", na.rm = TRUE)

  return(df)
}


#' Identify Records with Duplicate Values
#'
#' Identifies all records containing duplicated values in a specified
#' column. Both the original and subsequent occurrences of duplicated
#' values are included in the output.
#'
#' @param df Data frame to check for duplicate values.
#' @param col Name of the column used to identify duplicates.
#' Defaults to `"uuid"`.
#'
#' @return A data frame containing all records with duplicated values
#' in the specified column. Returns an empty data frame if no duplicates
#' are found.
#'
#' @export

detect_duplicates <- function(df, col = "uuid") {

  dup <- duplicated(df[[col]]) | duplicated(df[[col]], fromLast = TRUE)

  result <- df[dup, , drop = FALSE]

  cat("Found", nrow(result), "records with duplicated", col, "\n")

  return(result)
}


#' Rebuild Select Multiple Responses from One-Hot Columns
#'
#' Reconstructs select_multiple parent columns using their corresponding
#' one-hot choice columns. Choices with a value of `1` are combined
#' into a space-separated string. Records with all missing choice
#' values remain missing.
#'
#' @param df Data frame containing select_multiple one-hot columns.
#' @param all_zero_value Value assigned to records where all choice
#' columns are zero. Defaults to `NA_character_`.
#'
#' @return The input data frame with reconstructed select_multiple
#' parent columns.
#'
#' @export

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


#' Identify Empty Select Multiple Responses
#'
#' Checks select_multiple one-hot columns and identifies questions
#' where records have no selected choices despite having at least
#' one non-missing choice value. Questions with entirely missing
#' choice values are excluded.
#'
#' @param df Data frame containing select_multiple one-hot columns.
#'
#' @return A data frame containing the parent question name and
#' the number of records with empty select_multiple responses.
#'
#' @export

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


#' Convert Character Columns to Numeric Where Possible
#'
#' Attempts to convert character columns to numeric values.
#' A column is converted only when all non-missing values can
#' be successfully converted. Columns containing non-numeric
#' values are retained in their original character format.
#'
#' @param df Data frame to process.
#'
#' @return The input data frame with eligible character columns
#' converted to numeric.
#'
#' @importFrom dplyr mutate across where
#' @export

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


#' Add Kobo Labels to Long Analysis Data
#'
#' Adds human-readable question and choice labels to a long-format
#' analysis data frame using the survey and choices sheets from
#' a Kobo XLSForm. Labels can be added to both analysis variables
#' and grouping variables. The output can optionally be arranged
#' according to the original order of questions and choices in
#' the Kobo XLSForm.
#'
#' @param df Long-format analysis data containing analysis and
#' optional grouping variables.
#' @param survey Data frame containing the Kobo XLSForm survey sheet.
#' @param choices Data frame containing the Kobo XLSForm choices sheet.
#' @param label_col Name of the label column to use, such as
#' `"label::English"`. If `NULL`, the first column starting with
#' `"label"` in the survey sheet is selected.
#' @param add_group_labels Logical. Whether to add labels to grouping
#' variables and their values. Defaults to `TRUE`.
#' @param fallback_to_name Logical. Whether to use the original variable
#' names and values when labels are missing. Defaults to `TRUE`.
#' @param arrange_by_survey Logical. Whether to arrange the output
#' according to the question and choice order in the Kobo XLSForm.
#' Defaults to `TRUE`.
#'
#' @return A data frame containing the original analysis data and
#' additional question and choice label columns.
#'
#' @importFrom dplyr mutate row_number filter if_else distinct transmute
#' left_join rename select coalesce arrange across any_of relocate
#' @importFrom stringr str_detect str_trim str_remove
#' @export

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
