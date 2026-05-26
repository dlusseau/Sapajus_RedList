##authenticate on GFW

library(httr2)
library(jsonlite)
library(dplyr)


gfw_email <- "davlu@dtu.dk"     # replace
gfw_password <- "Dol24!phin"    # as you gave

# ---- request token ----
req_token <- request("https://data-api.globalforestwatch.org/auth/token") %>%
  req_headers(`Content-Type` = "application/x-www-form-urlencoded") %>%
  req_body_form(
    grant_type = "password",
    username = gfw_email,
    password = gfw_password
  )

resp_token <- req_perform(req_token)

token_json <- resp_body_json(resp_token)

access_token <- token_json$data$access_token

access_token



req_list <- request("https://data-api.globalforestwatch.org/auth/apikeys") |>
  req_headers(Authorization = paste("Bearer", access_token))


resp_list <- req_perform(req_list)
keys_json <- resp_body_json(resp_list)

# Inspect what you have
str(keys_json$data)

# Find the one with alias "rstudio-key"
existing <- keys_json$data |>
  purrr::keep(~ identical(.x$alias, "rstudio-key"))

if(is.null(existing)!=TRUE) {
  
  api_key <- existing[[1]]$api_key
  
} else {


req_key <- request("https://data-api.globalforestwatch.org/auth/apikey") %>%
  req_headers(
    Authorization = paste("Bearer", access_token),
    `Content-Type` = "application/json"
  ) %>%
  req_body_json(list(
    alias = "rstudio-key",
    organization = "academic",
    email = gfw_email,
    domains = list("localhost")
  ))

resp_key <- req_perform(req_key)

key_json <- resp_body_json(resp_key)

api_key <- key_json$data$api_key  # field name may vary slightly

}

Sys.setenv(GFW_API_KEY = api_key)

