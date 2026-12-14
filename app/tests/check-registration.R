# From the app directory: source("tests/check-registration.R"). No database writes or real emails.
library(shiny)
library(sodium)
source("R/registration-profile.R")
inputs <- as.list(setNames(rep("Example", length(registrationFields())),
  paste0("reg_", names(registrationFields()))))
inputs$reg_telephone <- "+1 617 555 0100"
inputs$researchOnly <- inputs$softwareAgreement <- inputs$accurateInfo <- inputs$agreeTerms <- TRUE
profile <- collectRegistrationProfile(inputs)
stopifnot(nrow(profile) == 1L, profile$first_name == "Example")
invalid <- inputs; invalid$reg_first_name <- " "
stopifnot(inherits(try(collectRegistrationProfile(invalid), silent = TRUE), "try-error"))
invalid <- inputs; invalid$researchOnly <- FALSE
stopifnot(inherits(try(collectRegistrationProfile(invalid), silent = TRUE), "try-error"))

local({
  previous <- Sys.getenv("F3PI_REQUIRE_EMAIL_VERIFICATION", unset = NA_character_)
  on.exit(if (is.na(previous)) Sys.unsetenv("F3PI_REQUIRE_EMAIL_VERIFICATION") else
    Sys.setenv(F3PI_REQUIRE_EMAIL_VERIFICATION = previous))
  Sys.setenv(F3PI_REQUIRE_EMAIL_VERIFICATION = "true")
  capture <- new.env(parent = emptyenv())
  capture$sent <- 0L
  # The mock exists only in an isolated function environment and never sends mail.
  verifyFun <- signupVerificationServer
  mockEnv <- new.env(parent = environment(verifyFun))
  mockEnv$sendSignupVerificationEmail <- function(email, code) {
    capture$email <- email; capture$code <- code; capture$sent <- capture$sent + 1L
  }
  environment(verifyFun) <- mockEnv
  testServer(function(input, output, session) {
    verified <- verifyFun(input, output, botPassed = reactive(TRUE))
  }, {
    session$setInputs(newEmail = "test@example.org", newEmail2 = "test@example.org")
    stopifnot(!verified())
    session$setInputs(sendSignupCode = 1)
    stopifnot(capture$sent == 1L, !verified())
    session$setInputs(signupCode = capture$code, verifySignupCode = 1)
    stopifnot(verified())
    # Verification cannot be reused for a different email.
    session$setInputs(newEmail = "other@example.org")
    stopifnot(!verified())
  })
})
message("Registration required-field, consent and mocked email-verification checks passed.")
