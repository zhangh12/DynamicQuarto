# vector_controls.R
# Vector selector functions for creating dynamic radio button controls in Shiny
# These functions parse user input strings and create horizontal radio buttons

library(shiny)

# Main Functions ----

#' Create a single vector selector with horizontal radio buttons
#' 
#' @param input_id Character string, the input ID for Shiny
#' @param label Character string, the label to display above the radio buttons
#' @param input_string Character string, the values to parse. Can be:
#'   - Simple mode: "1, 2, 3" or "apple, banana, cherry"
#'   - List mode: "c(1, 2), c(3, 4)" or "c(low=1, high=2), c(low=3, high=4)"
#' @param selected The initially selected value (optional)
#' @param width The width of the input (e.g., "100%", "400px")
#' 
#' @return A Shiny radioButtons input widget
#' 
#' @examples
#' # Simple numeric values
#' create_vector_selector("nums", "Choose number", "1, 2, 3, 4, 5")
#' 
#' # Character values with spaces
#' create_vector_selector("cities", "Select city", "New York, Los Angeles, Chicago")
#' 
#' # List of vectors
#' create_vector_selector("ranges", "Select range", "c(low=0, high=10), c(low=10, high=100)")
#' 
create_vector_selector <- function(input_id, 
                                   label, 
                                   input_string, 
                                   selected = NULL,
                                   width = NULL) {
  
  # Parse the input string
  parsed_result <- parse_input_string(input_string)
  
  if (is.null(parsed_result)) {
    # Return error message as a div
    return(div(
      class = "alert alert-warning",
      strong("Input Error: "), 
      "Invalid input format. Please check your input string."
    ))
  }
  
  # Determine if we have a list or a simple vector
  is_list <- is.list(parsed_result)
  
  # Prepare choices and labels
  if (is_list) {
    # For list of vectors, create formatted labels
    choices <- seq_along(parsed_result)  # Use indices as values
    names(choices) <- sapply(parsed_result, format_vector_label)
    # Store the actual vectors in a hidden attribute (handled by Shiny internals)
    attr(choices, "vectors") <- parsed_result
  } else {
    # For simple vectors, use values directly
    choices <- parsed_result
    names(choices) <- as.character(parsed_result)
  }
  
  # Create radio buttons with inline (horizontal) display
  radioButtons(
    inputId = input_id,
    label = label,
    choices = choices,
    selected = selected,
    inline = TRUE,  # This makes them horizontal
    width = width
  )
}


#' Create multiple vector selectors at once
#' 
#' @param selector_list A list of selector configurations, each containing:
#'   - id: The input ID
#'   - label: The display label
#'   - input: The input string to parse
#'   - selected: (optional) The initially selected value
#' 
#' @return A tagList of radioButton widgets
#' 
#' @examples
#' selectors <- create_selector_group(list(
#'   list(id = "nums", label = "Numbers", input = "1, 2, 3, 4"),
#'   list(id = "colors", label = "Colors", input = "red, blue, green"),
#'   list(id = "ranges", label = "Ranges", input = "c(0, 10), c(10, 100), c(100, 1000)")
#' ))
#' 
create_selector_group <- function(selector_list) {
  # Create a list of selectors
  selectors <- lapply(selector_list, function(config) {
    create_vector_selector(
      input_id = config$id,
      label = config$label,
      input_string = config$input,
      selected = config$selected %||% NULL
    )
  })
  
  # Return as tagList with separators
  do.call(tagList, 
          lapply(selectors, function(selector) {
            tagList(selector, hr())
          }))
}


# Parsing Functions ----

#' Parse an input string into appropriate R object
#' 
#' @param input_string Character string to parse
#' @param validate Whether to validate input characters (default TRUE)
#' 
#' @return Parsed R object (vector or list) or NULL if parsing fails
#' 
parse_input_string <- function(input_string, validate = TRUE) {
  # ---- 统一 & 预处理 ----
  input_string <- gsub("[ \t\r\n]+", " ", input_string, perl = TRUE) # 折叠多空白
  input_string <- trimws(input_string)
  
  # 空输入
  if (nchar(input_string) == 0) {
    warning("Empty input string provided")
    return(NULL)
  }
  
  # 可选的字符校验（放宽规则）
  if (validate && !validate_input_characters(input_string)) {
    warning("Input contains invalid characters")
    return(NULL)
  }
  
  # 检测模式
  if (grepl("^c\\(", input_string)) {
    parse_list_mode(input_string)
  } else {
    parse_simple_mode(input_string)
  }
}

#' Parse simple comma-separated values
#' 
#' @param input_string Character string with comma-separated values
#' 
#' @return A vector of appropriate type (numeric, logical, or character)
#' 
parse_simple_mode <- function(input_string) {
  values <- unlist(strsplit(input_string, ",\\s*", perl = TRUE))
  
  values <- trimws(values)
  values <- values[nchar(values) > 0]
  
  if (length(values) == 0) {
    warning("No valid values found after splitting")
    return(NULL)
  }
  
  auto_convert_type(values)
}


#' Parse list mode input (c() expressions)
#' 
#' @param input_string Character string with c() expressions
#' 
#' @return A list of vectors
#' 
parse_list_mode <- function(input_string) {
  # Wrap in list() and parse
  expr_string <- paste0("list(", input_string, ")")
  
  tryCatch({
    result <- eval(parse(text = expr_string))
    
    # Validate that we got a list of vectors
    if (!is.list(result)) {
      warning("Parsing did not produce a list")
      return(NULL)
    }
    
    # Check that all elements are vectors (not lists or other structures)
    if (!all(sapply(result, is.atomic))) {
      warning("List contains non-atomic elements")
      return(NULL)
    }
    
    result
  }, error = function(e) {
    warning(paste("Failed to parse expression:", e$message))
    NULL
  })
}


# Type Conversion Functions ----

#' Auto-detect and convert vector type
#' 
#' @param values Character vector to convert
#' 
#' @return Vector of appropriate type (numeric, logical, or character)
#' 
auto_convert_type <- function(values) {
  # Try logical first (most restrictive)
  if (all(toupper(values) %in% c("TRUE", "FALSE", "T", "F", "NA"))) {
    return(as.logical(values))
  }
  
  # Try numeric
  numeric_values <- suppressWarnings(as.numeric(values))
  if (!any(is.na(numeric_values) & !is.na(values) & values != "NA")) {
    return(numeric_values)
  }
  
  # Default to character
  return(values)
}


# Validation Functions ----

#' Validate input characters
#' 
#' @param input_string Character string to validate
#' 
#' @return TRUE if valid, FALSE otherwise
#' 
validate_input_characters <- function(input_string) {
  # Allow: letters, numbers, underscore, space, hyphen, period, comma, parentheses, equals, colon
  # The colon is for ranges like 1:5 in c(1:5)
  # The equals is for named vectors like c(a=1, b=2)
  # Parentheses for c() expressions
  pattern <- "^[a-zA-Z0-9_[:space:]\\-\\.,()=:'\"\\\\:]+$"
  grepl(pattern, input_string, perl = TRUE)
}


# Formatting Functions ----

#' Format a vector for display as a radio button label
#' 
#' @param vec A vector (possibly named)
#' 
#' @return Character string for display
#' 
format_vector_label <- function(vec) {
  if (!is.null(names(vec)) && length(names(vec)) > 0) {
    # Named vector: show as "name: value, name: value"
    paste(paste(names(vec), vec, sep = ": "), collapse = ", ")
  } else {
    # Unnamed vector: show as "[value, value, value]"
    paste0("[", paste(vec, collapse = ", "), "]")
  }
}


# Utility Functions ----

#' Get the actual vector value from a list-mode selection
#' 
#' @param input_value The value from input$id
#' @param input_string The original input string used to create the selector
#' 
#' @return The actual vector (for list mode) or the value itself (for simple mode)
#' 
#' @note This function is needed because in list mode, the radio button value
#'       is an index, not the actual vector
#' 
get_selected_vector <- function(input_value, input_string) {
  parsed <- parse_input_string(input_string)
  
  if (is.list(parsed)) {
    # List mode: input_value is an index
    index <- as.numeric(input_value)
    if (!is.na(index) && index >= 1 && index <= length(parsed)) {
      return(parsed[[index]])
    }
  } else {
    # Simple mode: input_value is the actual value
    return(.vc_coerce_scalar(input_value))
  }
  
  return(NULL)
}

# Coerce a single scalar from character to logical/numeric if it looks like one
.vc_coerce_scalar <- function(x) {
  # keep non-character as-is
  if (!is.character(x) || length(x) != 1) return(x)
  x0 <- trimws(x)
  
  # logical: TRUE/FALSE/T/F
  if (grepl("^(true|false|t|f)$", x0, ignore.case = TRUE)) {
    return(toupper(x0) %in% c("TRUE", "T"))
  }
  
  # numeric: integer / decimal / scientific
  if (grepl("^[-+]?[0-9]*\\.?[0-9]+([eE][-+]?[0-9]+)?$", x0)) {
    return(as.numeric(x0))
  }
  
  x
}

# Helper operator for default values
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

create_text_inputs <- function(input_ids,
                               labels,
                               values,
                               width = "100%",
                               placeholders = NULL,
                               ...) {
  stopifnot(is.character(input_ids),
            is.character(labels),
            is.character(values),
            length(input_ids) == length(labels),
            length(input_ids) == length(values))
  
  n <- length(input_ids)
  
  if (length(width)  == 1L) width  <- rep(width,  n)
  if (is.null(placeholders)) {
    placeholders <- rep(NA_character_, n)
  }
  if (length(placeholders) == 1L) placeholders <- rep(placeholders, n)
  
  controls <- mapply(
    FUN = function(id, lab, val, w, ph) {
      if (is.na(ph)) {
        shiny::textInput(inputId = id, label = lab, value = val, width = w, ...)
      } else {
        shiny::textInput(inputId = id, label = lab, value = val, width = w,
                         placeholder = ph, ...)
      }
    },
    id = input_ids, lab = labels, val = values, w = width, ph = placeholders,
    SIMPLIFY = FALSE
  )
  
  shiny::tagList(controls)
}

# 更稳的批量选择器生成函数（runtime: shiny 友好）
create_selectors_from_inputs <- function(input,
                                         text_ids,
                                         selector_ids = NULL,
                                         labels = NULL,
                                         selected = NULL,
                                         width = NULL) {
  stopifnot(is.character(text_ids), length(text_ids) > 0)
  n <- length(text_ids)
  
  if (is.null(selector_ids)) {
    selector_ids <- paste0(sub("_input$", "", text_ids), "_selector")
  }
  if (is.null(labels)) {
    labels <- paste0("Select from vector ", seq_len(n), ":")
  }
  if (is.null(selected)) selected <- rep(list(NULL), n)
  if (length(selected) == 1L) selected <- rep(selected, n)
  if (is.null(width)) width <- rep(NULL, n)
  if (length(width) == 1L) width <- rep(width, n)
  
  # 逐个安全构建；用 lapply 避免 mapply 的简化与回收陷阱
  ui_list <- lapply(seq_len(n), function(i) {
    s <- input[[ text_ids[i] ]]
    if (is.null(s)) return(NULL)              # 输入控件尚未就绪
    s <- trimws(s)
    if (!nzchar(s)) return(NULL)              # 空字符串，跳过
    
    # 直接复用你已有的 create_vector_selector（它已能正确解析并建控件）
    create_vector_selector(
      input_id     = selector_ids[i],
      label        = labels[i],
      input_string = s,
      selected     = selected[[i]],
      width        = width[i]
    )
  })
  
  ui_list <- Filter(Negate(is.null), ui_list)
  if (length(ui_list) == 0) return(NULL)
  
  # 关键：用 do.call(tagList, ...) 而不是 tagList(list(...))
  do.call(tagList, ui_list)
}
