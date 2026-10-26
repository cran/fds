## -----------------------------------------------------------------------
## Log in to the HMD and return a curl/httr handle carrying the session
## cookie.  The modern HMD (v6 site) does NOT accept HTTP basic auth:
## it uses an ASP.NET Core cookie session created by POSTing the login
## form, which is protected by an antiforgery token.
##
## `username` must be the e-mail address registered with the HMD --
## the login form field is called "Email".
## -----------------------------------------------------------------------
hmd_login <- function(username, password)
{
    if (missing(username) || missing(password))
        stop("An HMD account is required: supply 'username' (your registered e-mail) and 'password'.")

    login_url <- "https://www.mortality.org/Account/Login"
    h <- httr::handle("https://www.mortality.org")

    ## 1. GET the login page: sets the antiforgery cookie and gives us the
    ##    matching hidden token.
    pg <- httr::GET(login_url, handle = h)
    if (httr::http_error(pg))
        stop("Cannot reach the HMD login page (HTTP ", httr::status_code(pg), ").")

    html <- httr::content(pg, as = "text", encoding = "UTF-8")
    tag  <- regmatches(html,
                       regexpr("<input[^>]*__RequestVerificationToken[^>]*>", html))
    if (length(tag) != 1L)
        stop("Could not find the HMD antiforgery token; the login page layout may have changed.")
    token <- sub(".*\\bvalue=\"([^\"]*)\".*", "\\1", tag)

    ## 2. POST the credentials.  The cookie jar in `h` keeps the session.
    res <- httr::POST(login_url,
                      body = list(Email    = username,
                                  Password = password,
                                  ReturnUrl = "",
                                  `__RequestVerificationToken` = token),
                      encode = "form",
                      handle = h)

    ## A failed login re-renders /Account/Login; a successful one redirects away.
    if (grepl("/Account/Login", res$url, fixed = TRUE))
        stop("HMD login failed. Check the e-mail address and password registered at https://www.mortality.org/.")

    h
}
