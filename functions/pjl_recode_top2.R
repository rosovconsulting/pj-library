#recoding top 2 answer options

recode_binary <- function(data, recodes) {
  
  original_names <- names(data)
  created_vars <- character(0)
  
  # Loop through groups of recoding instructions
  for (rule in recodes) {
    
    prefixes <- rule$prefixes
    suffix <- rule$suffix
    one <- rule$one
    zero <- rule$zero
    
    # Set default value labels if none are provided
    one_label <- if (is.null(rule$one_label)) {
      "Yes"
    } else {
      rule$one_label
    }
    
    zero_label <- if (is.null(rule$zero_label)) {
      "No"
    } else {
      rule$zero_label
    }
    
    # Validate recoding instructions
    stopifnot(
      is.character(prefixes),
      length(prefixes) > 0,
      is.character(suffix),
      length(suffix) == 1,
      grepl("^[A-Za-z0-9_]+$", suffix),
      is.numeric(one),
      is.numeric(zero),
      !anyNA(one),
      !anyNA(zero),
      length(one_label) == 1,
      length(zero_label) == 1
    )
    
    # Check for overlapping response codes
    if (length(intersect(one, zero)) > 0) {
      stop("The same response value cannot be coded as both 0 and 1.")
    }
    
    # Loop through question prefixes
    for (prefix in prefixes) {
      
      # Identify original variables in the battery
      original_vars <- original_names[
        startsWith(original_names, paste0(prefix, "_")) &
          grepl(
            "^[0-9]+$",
            substring(original_names, nchar(prefix) + 2)
          )
      ]
      
      # Also allow single variables without numbered items
      original_vars <- unique(c(
        intersect(original_names, prefix),
        original_vars
      ))
      
      # Flag prefixes with no matching variables
      if (length(original_vars) == 0) {
        warning(
          "No variables found for: ", prefix,
          call. = FALSE
        )
        next
      }
      
      message("\nRecoding: ", prefix)
      
      # Loop through variables
      for (var in original_vars) {
        
        x <- data[[var]]
        
        # Check that the original variable is numeric
        if (!is.numeric(x)) {
          stop("Variable is not numeric: ", var)
        }
        
        # Preserve original variable label
        original_label <- attr(x, "label")
        
        # Extract numeric values, preserving missing values
        values <- as.numeric(haven::zap_missing(x))
        
        # Create new variable name
        new_var <- sub(
          "^([^_]+)_",
          paste0("\\1_", suffix, "_"),
          var
        )
        
        if (new_var == var) {
          stop("Unable to generate a new variable name for: ", var)
        }
        
        # Prevent duplicate recoding within the same function call
        if (new_var %in% created_vars) {
          stop("Duplicate recoded variable: ", new_var)
        }
        
        # Flag previously created variables
        if (new_var %in% names(data)) {
          message("Overwriting: ", new_var)
        }
        
        # Initialize new variable as numeric missing
        recoded <- rep(NA_real_, length(values))
        
        # Recode responses
        recoded[values %in% one] <- 1
        recoded[values %in% zero] <- 0
        
        # Identify unspecified response values
        unmatched <- setdiff(
          unique(values[!is.na(values)]),
          c(one, zero)
        )
        
        if (length(unmatched) > 0) {
          warning(
            var, " has unspecified response values: ",
            paste(unmatched, collapse = ", "),
            ". These have been recoded to NA.",
            call. = FALSE
          )
        }
        
        # QA: Check that original missing values remain missing
        stopifnot(
          all(is.na(recoded[is.na(values)]))
        )
        
        # QA: Check that all nonmissing values are 0 or 1
        stopifnot(
          all(recoded[!is.na(recoded)] %in% c(0, 1))
        )
        
        # Create labelled numeric variable
        data[[new_var]] <- haven::labelled(
          recoded,
          labels = setNames(
            c(0, 1),
            c(zero_label, one_label)
          ),
          label = original_label
        )
        
        created_vars <- c(created_vars, new_var)
        
        # Display QA summary
        message(
          new_var,
          " | 0: ", sum(recoded == 0, na.rm = TRUE),
          " | 1: ", sum(recoded == 1, na.rm = TRUE),
          " | NA: ", sum(is.na(recoded))
        )
      }
    }
  }
  
  # Display overall summary
  message(
    "\nTotal variables successfully recoded: ",
    length(created_vars)
  )
  
  return(data)
}