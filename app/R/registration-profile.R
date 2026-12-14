# Profile fields are stored separately to preserve the existing user_base schema.
registrationFields <- function() c(
  first_name = "First name", last_name = "Last name", job_title = "Job title",
  organization = "Research organization name", street = "Street number and street name",
  city = "City", state_region = "State / province / region", postal_code = "Postal / ZIP code",
  country = "Country / location", telephone = "Telephone number with country code")

registrationProfileUI <- function() {
  fields <- registrationFields()
  tagList(
    h4("Personal information"),
    fluidRow(column(6, textInput("reg_first_name", fields[["first_name"]])),
      column(6, textInput("reg_last_name", fields[["last_name"]]))),
    textInput("reg_job_title", fields[["job_title"]]),
    h4("Research organization information"),
    textInput("reg_organization", fields[["organization"]]),
    textInput("reg_street", fields[["street"]]),
    fluidRow(column(6, textInput("reg_city", fields[["city"]])),
      column(6, textInput("reg_state_region", fields[["state_region"]]))),
    fluidRow(column(6, textInput("reg_postal_code", fields[["postal_code"]])),
      column(6, textInput("reg_country", fields[["country"]]))),
    textInput("reg_telephone", fields[["telephone"]], placeholder = "Country code and number"),
    p("Use N/A for state or postal code if not applicable to your organization address."),
    h4("Account details")
  )
}

registrationConsentUI <- function() {
  div(class = "signup-consents",
    tags$style(HTML(".signup-consents { overflow-x:auto; } .signup-consents .shiny-input-container { width:100% !important; } .signup-consents .checkbox label { white-space:nowrap; }")),
    h4("Research usage confirmation"),
    checkboxInput("researchOnly", "I confirm that I will use this tool for research purposes only.", FALSE, width = "100%"),
    h4("Software agreement"),
    checkboxInput("softwareAgreement", paste("I agree to the Fam3PRO Software Agreement.",
      "I acknowledge that accepting these terms constitutes my digital signature."), FALSE, width = "100%"),
    checkboxInput("accurateInfo", paste("I certify that the information I have provided is true and accurate",
      "to the best of my knowledge."), FALSE, width = "100%")
  )
}

registrationVerificationUI <- function() {
  tagList(
    h5("Email verification"),
    actionButton("sendSignupCode", "Send verification code"),
    textInput("signupCode", "Verification code", placeholder = "Enter the code sent to your business email"),
    actionButton("verifySignupCode", "Verify email"),
    textOutput("signupVerificationStatus")
  )
}

collectRegistrationProfile <- function(input) {
  fields <- registrationFields()
  values <- setNames(lapply(names(fields), function(nm) {
    x <- input[[paste0("reg_", nm)]]
    if (is.null(x)) "" else trimws(x)
  }), names(fields))
  missing <- names(values)[!vapply(values, nzchar, logical(1))]
  if (length(missing)) stop(paste("Please complete:", paste(fields[missing], collapse = ", ")))
  if (any(nchar(unlist(values)) > 500)) stop("Profile fields must be 500 characters or fewer.")
  if (!grepl("^[+0-9() .-]{7,40}$", values$telephone))
    stop("Enter a valid telephone number including country code.")
  if (!all(vapply(list(input$researchOnly, input$softwareAgreement,
    input$accurateInfo, input$agreeTerms), isTRUE, logical(1))))
    stop("Confirm research use, both agreement acknowledgements, and information accuracy.")
  as.data.frame(values, stringsAsFactors = FALSE)
}

signupVerificationRequired <- function() {
  !identical(tolower(Sys.getenv("F3PI_REQUIRE_EMAIL_VERIFICATION", "true")), "false")
}

sendSignupVerificationEmail <- function(email, code) {
  if (any(!nzchar(Sys.getenv(c("gmail.json.path", "gmail.email", "gmail.noreply.email")))))
    stop("Email verification is not configured. Please contact the site administrator.")
  token <- gargle::credentials_service_account(
    scopes = "https://mail.google.com/", path = Sys.getenv("gmail.json.path"),
    subject = Sys.getenv("gmail.email"))
  # Public gmailr authentication API; do not alter private package environments.
  gmailr::gm_auth(token = token)
  message <- gmailr::gm_mime()
  message <- gmailr::gm_to(message, email)
  message <- gmailr::gm_from(message, Sys.getenv("gmail.noreply.email"))
  message <- gmailr::gm_subject(message, "Fam3PRO email verification")
  message <- gmailr::gm_text_body(message, paste0(
    "Your Fam3PRO verification code is: ", code,
    "\n\nThis code expires in 10 minutes. If you did not request it, ignore this email."))
  gmailr::gm_send_message(message)
  invisible(TRUE)
}

signupVerificationServer <- function(input, output, botPassed) {
  v <- reactiveValues(hash = NULL, email = NULL, expires = 0, attempts = 0L,
    lastSent = 0, verifiedEmail = NULL, status = "Verify your business email before creating an account.")
  cleanEmail <- reactive(tolower(trimws(if (is.null(input$newEmail)) "" else input$newEmail)))
  observeEvent(cleanEmail(), {
    v$hash <- NULL; v$email <- NULL; v$verifiedEmail <- NULL
    v$status <- "Verify your business email before creating an account."
  }, ignoreInit = TRUE)
  observeEvent(input$sendSignupCode, {
    req(isTRUE(botPassed()))
    tryCatch({
      email <- cleanEmail()
      if (!grepl("^[^[:space:]@]+@[^[:space:]@]+\\.[^[:space:]@]+$", email)) stop("Enter a valid business email first.")
      if (!identical(email, tolower(trimws(input$newEmail2)))) stop("Email entries must match.")
      now <- as.numeric(Sys.time())
      if (now - v$lastSent < 60) stop("Please wait one minute before requesting another code.")
      # Session rate limit also applies when mail delivery fails.
      v$lastSent <- now; v$hash <- NULL; v$verifiedEmail <- NULL
      code <- toupper(paste(sprintf("%02x", as.integer(sodium::random(4))), collapse = ""))
      sendSignupVerificationEmail(email, code)
      v$hash <- sodium::password_store(code); v$email <- email
      v$expires <- now + 600; v$attempts <- 0L
      v$status <- "Code sent. Check your inbox and spam folder."
    }, error = function(e) { v$status <- conditionMessage(e) })
  })
  observeEvent(input$verifySignupCode, {
    req(isTRUE(botPassed()))
    if (is.null(v$hash) || as.numeric(Sys.time()) > v$expires ||
        v$attempts >= 5L || !identical(v$email, cleanEmail())) {
      v$status <- "Request a new verification code."
      return()
    }
    v$attempts <- v$attempts + 1L
    if (sodium::password_verify(v$hash, toupper(trimws(input$signupCode)))) {
      v$verifiedEmail <- v$email; v$hash <- NULL
      v$status <- "Email verified. Complete the form and create your account."
    } else v$status <- "Incorrect code. Five attempts are allowed per code."
  })
  output$signupVerificationStatus <- renderText({
    if (signupVerificationRequired()) v$status else "Email verification is disabled in this environment."
  })
  reactive(!signupVerificationRequired() ||
    (!is.null(v$verifiedEmail) && identical(v$verifiedEmail, cleanEmail())))
}
