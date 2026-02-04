#' Find an element on the page
#'
#' Finds a single element using CSS selector or XPath.
#'
#' @param session chromote session object
#' @param selector CSS selector or XPath expression
#' @param by either "css" or "xpath" (default: "css")
#' @param timeout timeout in seconds to wait for element (default: 10)
#'
#' @return list with element info or NULL if not found
#' @export
#'
find_element <- function(session, selector, by = "css", timeout = 10) {
  checkmate::assert_choice(by, c("css", "xpath"))

  js_code <- if (by == "css") {
    glue::glue('document.querySelector("{selector}")')
  } else {
    glue::glue('document.evaluate("{selector}", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue')
  }

  start_time <- Sys.time()
  while (difftime(Sys.time(), start_time, units = "secs") < timeout) {
    result <- tryCatch({
      session$Runtime$evaluate(
        expression = as.character(js_code),
        returnByValue = FALSE
      )
    }, error = function(e) NULL)

    if (!is.null(result) && !is.null(result$result$objectId)) {
      return(list(
        session = session,
        objectId = result$result$objectId,
        selector = selector,
        by = by
      ))
    }
    Sys.sleep(0.5)
  }

  NULL
}

#' Find all matching elements on the page
#'
#' Finds all elements matching a CSS selector or XPath.
#'
#' @param session chromote session object
#' @param selector CSS selector or XPath expression
#' @param by either "css" or "xpath" (default: "css")
#'
#' @return list of element objects
#' @export
#'
find_elements <- function(session, selector, by = "css") {
  checkmate::assert_choice(by, c("css", "xpath"))

  js_code <- if (by == "css") {
    glue::glue('
      (function() {{
        var elements = document.querySelectorAll("{selector}");
        return Array.from(elements).length;
      }})()')
  } else {
    glue::glue('
      (function() {{
        var result = document.evaluate("{selector}", document, null, XPathResult.ORDERED_NODE_SNAPSHOT_TYPE, null);
        return result.snapshotLength;
      }})()')
  }

  result <- session$Runtime$evaluate(expression = as.character(js_code))
  count <- result$result$value

  if (is.null(count) || count == 0) return(list())

  elements <- lapply(seq_len(count) - 1, function(i) {
    js_get <- if (by == "css") {
      glue::glue('document.querySelectorAll("{selector}")[{i}]')
    } else {
      glue::glue('document.evaluate("{selector}", document, null, XPathResult.ORDERED_NODE_SNAPSHOT_TYPE, null).snapshotItem({i})')
    }

    res <- session$Runtime$evaluate(expression = as.character(js_get), returnByValue = FALSE)

    if (!is.null(res$result$objectId)) {
      list(
        session = session,
        objectId = res$result$objectId,
        selector = selector,
        by = by,
        index = i
      )
    } else {
      NULL
    }
  })

  Filter(Negate(is.null), elements)
}

#' Click an element
#'
#' Clicks an element found by selector or element object.
#'
#' @param session chromote session object (or element object from find_element)
#' @param selector CSS selector or XPath (optional if element object provided)
#' @param by either "css" or "xpath" (default: "css")
#'
#' @return TRUE if successful, FALSE otherwise
#' @export
#'
click_element <- function(session, selector = NULL, by = "css") {
  # If session is actually an element object from find_element
  if (!is.null(session$objectId)) {
    element <- session
    session <- element$session

    result <- tryCatch({
      session$Runtime$callFunctionOn(
        functionDeclaration = "function() { this.click(); }",
        objectId = element$objectId
      )
      TRUE
    }, error = function(e) {
      message("Click failed: ", e$message)
      FALSE
    })

    return(result)
  }

  # Otherwise find and click by selector
  checkmate::assert_string(selector)
  checkmate::assert_choice(by, c("css", "xpath"))

  js_code <- if (by == "css") {
    glue::glue('
      (function() {{
        var el = document.querySelector("{selector}");
        if (el) {{ el.click(); return true; }}
        return false;
      }})()')
  } else {
    glue::glue('
      (function() {{
        var el = document.evaluate("{selector}", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue;
        if (el) {{ el.click(); return true; }}
        return false;
      }})()')
  }

  result <- session$Runtime$evaluate(expression = as.character(js_code))
  isTRUE(result$result$value)
}

#' Send text to an input element
#'
#' Types text into an input element. Optionally clears existing content first.
#'
#' @param session chromote session object (or element object from find_element)
#' @param text text to type
#' @param selector CSS selector or XPath (optional if element object provided)
#' @param by either "css" or "xpath" (default: "css")
#' @param clear whether to clear existing content first (default: TRUE)
#'
#' @return TRUE if successful, FALSE otherwise
#' @export
#'
send_keys <- function(session, text, selector = NULL, by = "css", clear = TRUE) {
  # Handle element object from find_element
  if (!is.null(session$objectId)) {
    element <- session
    session <- element$session

    # Focus and optionally clear
    tryCatch({
      clear_js <- if (clear) "this.value = ''; " else ""
      session$Runtime$callFunctionOn(
        functionDeclaration = glue::glue("function() {{ this.focus(); {clear_js} }}"),
        objectId = element$objectId
      )
    }, error = function(e) NULL)

    # Type the text using Input.insertText
    tryCatch({
      session$Input$insertText(text = text)
      return(TRUE)
    }, error = function(e) {
      message("Send keys failed: ", e$message)
      return(FALSE)
    })
  }

  # Find by selector first
  checkmate::assert_string(selector)
  checkmate::assert_choice(by, c("css", "xpath"))

  element <- find_element(session, selector, by)
  if (is.null(element)) {
    message("Element not found: ", selector)
    return(FALSE)
  }

  send_keys(element, text, clear = clear)
}

#' Press a special key
#'
#' Presses a special key like Enter, Tab, Escape, etc.
#'
#' @param session chromote session object
#' @param key key name (e.g., "Enter", "Tab", "Escape", "ArrowDown")
#'
#' @return TRUE if successful
#' @export
#'
press_key <- function(session, key) {
  # If session is an element object, extract the actual session
  if (!is.null(session$objectId)) {
    session <- session$session
  }

  key_codes <- list(
    "Enter" = list(key = "Enter", code = "Enter", keyCode = 13),
    "Tab" = list(key = "Tab", code = "Tab", keyCode = 9),
    "Escape" = list(key = "Escape", code = "Escape", keyCode = 27),
    "ArrowDown" = list(key = "ArrowDown", code = "ArrowDown", keyCode = 40),
    "ArrowUp" = list(key = "ArrowUp", code = "ArrowUp", keyCode = 38),
    "Backspace" = list(key = "Backspace", code = "Backspace", keyCode = 8)
  )

  key_info <- key_codes[[key]]
  if (is.null(key_info)) {
    stop("Unknown key: ", key, ". Supported keys: ", paste(names(key_codes), collapse = ", "))
  }

  tryCatch({
    session$Input$dispatchKeyEvent(
      type = "keyDown",
      key = key_info$key,
      code = key_info$code,
      windowsVirtualKeyCode = key_info$keyCode,
      nativeVirtualKeyCode = key_info$keyCode
    )
    session$Input$dispatchKeyEvent(
      type = "keyUp",
      key = key_info$key,
      code = key_info$code,
      windowsVirtualKeyCode = key_info$keyCode,
      nativeVirtualKeyCode = key_info$keyCode
    )
    TRUE
  }, error = function(e) {
    message("Key press failed: ", e$message)
    FALSE
  })
}

#' Get text content of an element
#'
#' Retrieves the text content of an element.
#'
#' @param session chromote session object (or element object from find_element)
#' @param selector CSS selector or XPath (optional if element object provided)
#' @param by either "css" or "xpath" (default: "css")
#'
#' @return character string with text content, or NULL if not found
#' @export
#'
get_element_text <- function(session, selector = NULL, by = "css") {
  # Handle element object from find_element
  if (!is.null(session$objectId)) {
    element <- session
    session <- element$session

    result <- tryCatch({
      session$Runtime$callFunctionOn(
        functionDeclaration = "function() { return this.innerText || this.textContent; }",
        objectId = element$objectId,
        returnByValue = TRUE
      )
    }, error = function(e) NULL)

    if (!is.null(result) && !is.null(result$result$value)) {
      return(result$result$value)
    }
    return(NULL)
  }

  # Find by selector
  checkmate::assert_string(selector)
  checkmate::assert_choice(by, c("css", "xpath"))

  js_code <- if (by == "css") {
    glue::glue('
      (function() {{
        var el = document.querySelector("{selector}");
        return el ? (el.innerText || el.textContent) : null;
      }})()')
  } else {
    glue::glue('
      (function() {{
        var el = document.evaluate("{selector}", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue;
        return el ? (el.innerText || el.textContent) : null;
      }})()')
  }

  result <- session$Runtime$evaluate(expression = as.character(js_code))
  result$result$value
}

#' Get attribute value of an element
#'
#' Retrieves the value of a specified attribute from an element.
#'
#' @param session chromote session object (or element object from find_element)
#' @param attribute attribute name to retrieve
#' @param selector CSS selector or XPath (optional if element object provided)
#' @param by either "css" or "xpath" (default: "css")
#'
#' @return character string with attribute value, or NULL if not found
#' @export
#'
get_element_attribute <- function(session, attribute, selector = NULL, by = "css") {
  checkmate::assert_string(attribute)

  # Handle element object
  if (!is.null(session$objectId)) {
    element <- session
    session <- element$session

    result <- tryCatch({
      session$Runtime$callFunctionOn(
        functionDeclaration = glue::glue('function() {{ return this.getAttribute("{attribute}"); }}'),
        objectId = element$objectId,
        returnByValue = TRUE
      )
    }, error = function(e) NULL)

    if (!is.null(result)) {
      return(result$result$value)
    }
    return(NULL)
  }

  # Find by selector
  checkmate::assert_string(selector)

  js_code <- if (by == "css") {
    glue::glue('
      (function() {{
        var el = document.querySelector("{selector}");
        return el ? el.getAttribute("{attribute}") : null;
      }})()')
  } else {
    glue::glue('
      (function() {{
        var el = document.evaluate("{selector}", document, null, XPathResult.FIRST_ORDERED_NODE_TYPE, null).singleNodeValue;
        return el ? el.getAttribute("{attribute}") : null;
      }})()')
  }

  result <- session$Runtime$evaluate(expression = as.character(js_code))
  result$result$value
}

#' Wait for an element to appear
#'
#' Waits until an element matching the selector appears on the page.
#'
#' @param session chromote session object
#' @param selector CSS selector or XPath
#' @param by either "css" or "xpath" (default: "css")
#' @param timeout timeout in seconds (default: 30)
#'
#' @return element object if found, NULL if timeout
#' @export
#'
wait_for_element <- function(session, selector, by = "css", timeout = 30) {
  find_element(session, selector, by, timeout = timeout)
}

#' Navigate to a URL
#'
#' Navigates the browser to a new URL.
#'
#' @param session chromote session object
#' @param url URL to navigate to
#' @param wait whether to wait for page load (default: TRUE)
#'
#' @return TRUE if successful
#' @export
#'
navigate_to <- function(session, url, wait = TRUE) {
  tryCatch({
    session$Page$navigate(url, wait_ = wait)
    if (wait) {
      Sys.sleep(1)  # Allow JavaScript to execute
    }
    TRUE
  }, error = function(e) {
    message("Navigation failed: ", e$message)
    FALSE
  })
}

#' Close the browser session
#'
#' Closes the chromote session and cleans up resources.
#'
#' @param conn connection object from connect_session
#'
#' @return TRUE if successful
#' @export
#'
close_session <- function(conn) {
  tryCatch({
    if (!is.null(conn$session)) {
      conn$session$close()
    }
    TRUE
  }, error = function(e) {
    message("Error closing session: ", e$message)
    FALSE
  })
}
