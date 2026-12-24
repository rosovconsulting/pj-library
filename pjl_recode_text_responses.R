#recoding function

recode_other <- function(
    data,
    text_var,
    existing = list(),
    new = list(),
    rec_suffix = "rec"
) {
  
  # Automatically identify question prefix and Other variable
  other_var <- sub("_text$", "", text_var)
  question <- sub("_\\d+$", "", other_var)
  other_code <- as.integer(sub(".*_", "", other_var))
  
  stopifnot(text_var %in% names(data))
  
  # Identify all original response variables
  original_vars <- grep(
    paste0("^", question, "_\\d+$"),
    names(data),
    value = TRUE
  )
  
  original_codes <- as.integer(
    sub(".*_", "", original_vars)
  )
  
  stopifnot(other_var %in% original_vars)
  
  # Generate recoded variable names
  rec_name <- function(code) {
    paste0(question, "_", rec_suffix, "_", code)
  }
  
  # Copy original variables and preserve labels
  for (i in original_codes) {
    data[[paste0(question, "_rec_", i)]] <-
      data[[paste0(question, "_", i)]]
  }
  
  # Extract existing response option labels
  original_labels <- vapply(
    original_vars,
    function(v) {
      label <- attr(data[[v]], "label")
      
      if (!is.null(label) &&
          grepl(" - Selected Choice", label)) {
        return(trimws(
          sub(".* - Selected Choice", "", label)
        ))
      }
      
      value_labels <- attr(data[[v]], "labels")
      selected_label <- names(value_labels)[
        which(value_labels == 1)
      ]
      
      if (length(selected_label) == 1) {
        return(selected_label)
      }
      
      return(NA_character_)
    },
    character(1)
  )
  
  # Validate category names
  for (label in names(existing)) {
    if (sum(original_labels == label, na.rm = TRUE) != 1) {
      stop("Existing response option not uniquely found: ", label)
    }
  }
  
  stopifnot(
    length(names(existing)) == length(existing),
    length(names(new)) == length(new),
    !anyDuplicated(names(new)),
    !any(names(new) %in% original_labels)
  )
  
  option_codes <- setNames(original_codes, original_labels)
  
  # Extract original question stem
  question_stem <- sub(
    " - Selected Choice.*$",
    "",
    attr(data[[other_var]], "label")
  )
  
  # Create new response options
  # Numbering starts after the highest existing code
  new_codes <- max(original_codes) + seq_along(new)
  
  for (i in seq_along(new)) {
    
    code <- new_codes[i]
    label <- names(new)[i]
    
    data[[paste0(question, "_rec_", code)]] <-
      haven::labelled(
        rep(NA_real_, nrow(data)),
        labels = setNames(1, label),
        label = paste0(
          question_stem,
          " - Selected Choice ",
          label
        )
      )
    
    option_codes[label] <- code
    
    message("New category ", code, ": ", label)
  }
  
  # Combine existing and new recoding instructions
  recodes <- c(existing, new)
  
  source_text <- trimws(as.character(data[[text_var]]))
  
  other_selected <- which(data[[other_var]] == 1)
  
  rec_other_var <- paste0(question, "_rec_", other_code)
  
  # Apply recoding
  for (i in seq_along(recodes)) {
    
    category <- names(recodes)[i]
    code <- option_codes[[category]]
    
    stopifnot(code != other_code)
    
    # Identify exact responses and patterns
    rule <- recodes[[i]]
    
    if (is.list(rule)) {
      responses <- trimws(rule$exact)
      patterns <- rule$pattern
    } else {
      responses <- trimws(rule)
      patterns <- character(0)
    }
    
    # Identify exact matches
    rows <- intersect(
      other_selected,
      which(source_text %in% responses)
    )
    
    # Identify pattern matches
    for (pattern in patterns) {
      
      pattern_rows <- intersect(
        other_selected,
        which(grepl(pattern, source_text, ignore.case = TRUE))
      )
      
      rows <- union(rows, pattern_rows)
      
      # Display responses matched by the pattern for QA
      message("\nPattern: ", pattern)
      
      if (length(pattern_rows) > 0) {
        print(unique(source_text[pattern_rows]))
      } else {
        warning("No responses matched pattern: ", pattern)
      }
    }
    
    # Apply recoding
    for (i in seq_along(recodes)) {
      
      category <- names(recodes)[i]
      code <- option_codes[[category]]
      
      stopifnot(code != other_code)
      
      # Identify exact responses and patterns
      rule <- recodes[[i]]
      
      if (is.list(rule)) {
        responses <- trimws(as.character(rule$exact))
        patterns <- as.character(rule$pattern)
      } else {
        responses <- trimws(rule)
        patterns <- character(0)
      }
      
      # Identify exact matches
      rows <- intersect(
        other_selected,
        which(source_text %in% responses)
      )
      
      # Identify pattern matches
      for (pattern in patterns) {
        
        pattern_rows <- intersect(
          other_selected,
          which(grepl(pattern, source_text, ignore.case = TRUE))
        )
        
        rows <- union(rows, pattern_rows)
        
        # Display responses matched by the pattern for QA
        message("\nPattern: ", pattern)
        
        if (length(pattern_rows) > 0) {
          print(unique(source_text[pattern_rows]))
        } else {
          warning("No responses matched pattern: ", pattern)
        }
      }
      
      # Apply recoding
      target_var <- paste0(question, "_rec_", code)
      
      data[[target_var]][rows] <- 1
      data[[rec_other_var]][rows] <- NA
      
      message(
        category, ": ", length(rows), " responses matched"
      )
      
      # Flag exact responses that did not match
      unmatched <- setdiff(
        responses,
        source_text[other_selected]
      )
      
      if (length(unmatched) > 0) {
        warning(
          "Unmatched responses: ",
          paste(unmatched, collapse = "; ")
        )
      }
    }
    
    # Display remaining Other responses
    message("\nRemaining Other responses for ", question, ":")
    
    remaining <- which(data[[rec_other_var]] == 1)
    
    print(
      tibble::as_tibble(data[remaining, text_var, drop = FALSE]),
      n = Inf
    )
    
    return(data)
  }
}
  
  #Look up existing response option labels
  
  get_options <- function(data, question) {
    
    data |>
      select(matches(paste0("^", question, "_\\d+$"))) |>
      labelled::var_label() |>
      unlist() |>
      tibble::enframe(
        name = "variable",
        value = "response_option"
      ) |>
      mutate(
        response_option = stringr::str_remove(
          response_option,
          ".* - Selected Choice "
        )
      )
  }