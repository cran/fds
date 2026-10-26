read.hmd <- function(country, sex = c("Female", "Male", "Total"),
                     file = "Mx_1x1.txt",
                     username, password,
                     yname = NULL,
                     handle = NULL)
{
    sex <- match.arg(sex)

    ## Re-use an existing session when one is supplied (so that hmdcountry()
    ## and hmdstatistic() log in once, not once per file).
    if (is.null(handle))
        handle <- hmd_login(username, password)

    path <- paste0("https://www.mortality.org/File/GetDocument/hmd.v6/",
                   country, "/STATS/", file)

    resp <- httr::GET(path, handle = handle)
    if (httr::http_error(resp))
        stop("Download failed for ", country, "/", file,
             " (HTTP ", httr::status_code(resp), "). Check the country code and file name.")

    txt <- httr::content(resp, as = "text", encoding = "UTF-8")

    ## The HMD answers an unauthenticated request with HTTP 200 and the HTML
    ## login page, so the status code alone is not enough.
    if (grepl("^\\s*<", txt) || grepl("<title>Login</title>", txt, fixed = TRUE))
        stop("HMD returned the login page instead of data: the session is not authenticated.")

    con <- textConnection(txt)
    on.exit(close(con), add = TRUE)
    hmd <- utils::read.table(con, skip = 2, header = TRUE,
                             na.strings = ".", stringsAsFactors = FALSE)

    if (!"Year" %in% colnames(hmd))
        stop("Unexpected file layout: no 'Year' column in ", country, "/", file, ".")

    col <- match(tolower(sex), tolower(colnames(hmd)))
    if (is.na(col))
        stop("Column '", sex, "' not found in ", file,
             ". Available columns: ", paste(colnames(hmd), collapse = ", "), ".")

    z  <- hmd[, "Year"]
    z2 <- sort(unique(z))
    if (length(z) == 0L)
        stop("No data returned for ", country, "/", file, ".")

    if (length(z) == length(z2)) {
        ## One row per year, e.g. Births.txt, E0per.txt: a univariate series.
        if (is.null(yname)) yname <- "Count"
        structure(list(x     = z,
                       y     = as.numeric(hmd[, col]),
                       xname = "Year",
                       yname = yname),
                  class = c("fts", "fds"))
    } else {
        ## Age x Year, e.g. Mx_1x1.txt, Deaths_1x1.txt.
        if (is.null(yname)) yname <- "Unknown"
        j <- z == z[1L]
        x <- as.numeric(gsub("\\+", "", as.character(hmd[j, "Age"])))
        y <- matrix(as.numeric(hmd[, col]), nrow = length(x))
        colnames(y) <- z2
        rownames(y) <- as.character(hmd[j, "Age"])
        structure(list(x     = x,
                       y     = y,
                       time  = z2,
                       xname = "Age",
                       yname = yname),
                  class = c("fts", "fds"))
    }
}
