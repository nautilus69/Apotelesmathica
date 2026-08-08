# Auth Module
# Compact account area for the app header: sign in / register / sign out.
#
# NOTE: Authentication is session-scoped only. The logged-in user lives in a
# reactiveVal inside this module — there are no cookies or tokens, so
# refreshing the browser logs the user out. The app remains fully usable
# while logged out.

#' Auth UI
#'
#' Renders a compact account area (a "Sign in" button when logged out, or
#' the user's email plus a "Sign out" button when logged in). Intended for
#' the app header region.
#'
#' @param id Module namespace ID
#'
#' @return Shiny UI elements
authUI <- function(id) {
  ns <- NS(id)

  div(
    class = "auth-area",
    uiOutput(ns("account_ui"))
  )
}

#' Auth Server
#'
#' Handles the sign-in / register modal and session-scoped login state.
#'
#' @param id Module namespace ID
#'
#' @return Reactive current_user(): NULL when logged out, otherwise
#'   list(user_id, email)
authServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    ns <- session$ns

    # Session-scoped login state (no cookies/tokens; refresh logs out)
    current_user <- reactiveVal(NULL)

    # Inline error messages shown inside the modal
    login_error <- reactiveVal(NULL)
    register_error <- reactiveVal(NULL)

    # --- Account area (header) ---------------------------------------------

    output$account_ui <- renderUI({
      user <- current_user()

      if (is.null(user)) {
        actionButton(
          ns("show_auth_modal"),
          "Sign in",
          class = "btn btn-sm btn-outline-light auth-signin-btn"
        )
      } else {
        tagList(
          span(class = "auth-user-email", user$email),
          actionButton(
            ns("sign_out"),
            "Sign out",
            class = "btn btn-sm btn-outline-light auth-signout-btn"
          )
        )
      }
    })

    # --- Modal --------------------------------------------------------------

    auth_modal <- function() {
      modalDialog(
        title = "Account",
        easyClose = TRUE,
        footer = modalButton("Cancel"),
        size = "s",

        navset_pill(
          nav_panel(
            "Login",
            div(
              class = "auth-form",
              textInput(ns("login_email"), "Email:", width = "100%"),
              passwordInput(ns("login_password"), "Password:", width = "100%"),
              uiOutput(ns("login_error_ui")),
              actionButton(ns("do_login"), "Sign in", class = "btn-primary w-100")
            )
          ),
          nav_panel(
            "Register",
            div(
              class = "auth-form",
              textInput(ns("register_email"), "Email:", width = "100%"),
              passwordInput(ns("register_password"), "Password (min 8 characters):", width = "100%"),
              passwordInput(ns("register_password_confirm"), "Confirm Password:", width = "100%"),
              uiOutput(ns("register_error_ui")),
              actionButton(ns("do_register"), "Create account", class = "btn-primary w-100")
            )
          )
        )
      )
    }

    observeEvent(input$show_auth_modal, {
      login_error(NULL)
      register_error(NULL)
      showModal(auth_modal())
    })

    output$login_error_ui <- renderUI({
      req(login_error())
      div(class = "auth-error text-danger", login_error())
    })

    output$register_error_ui <- renderUI({
      req(register_error())
      div(class = "auth-error text-danger", register_error())
    })

    # --- Login ---------------------------------------------------------------

    # Per-session brute-force brake: growing delay after repeated failures
    failed_attempts <- reactiveVal(0)

    observeEvent(input$do_login, {
      attempts <- failed_attempts()
      if (attempts >= 5) {
        # Escalating cost per attempt beyond the 5th (caps at 8s); the
        # session-scoped counter resets only on success or a new session
        Sys.sleep(min(2 * (attempts - 4), 8))
      }

      result <- verify_user(input$login_email, input$login_password)

      if (isTRUE(result$success)) {
        failed_attempts(0)
        current_user(list(
          user_id = result$user_id,
          email = trimws(input$login_email)
        ))
        login_error(NULL)
        removeModal()
      } else {
        failed_attempts(attempts + 1)
        login_error(result$message)
      }
    })

    # --- Register ------------------------------------------------------------

    observeEvent(input$do_register, {

      if (!identical(input$register_password, input$register_password_confirm)) {
        register_error("Passwords do not match.")
        return()
      }

      result <- register_user(input$register_email, input$register_password)

      if (isTRUE(result$success)) {
        current_user(list(
          user_id = result$user_id,
          email = trimws(input$register_email)
        ))
        register_error(NULL)
        removeModal()
      } else {
        register_error(result$message)
      }
    })

    # --- Sign out --------------------------------------------------------------

    observeEvent(input$sign_out, {
      current_user(NULL)
    })

    # Return the reactive login state for the rest of the app
    reactive(current_user())
  })
}
