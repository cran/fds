read.jpn_death <- function(region, label = region)
{
    options(HTTPUserAgent = "Mozilla/5.0 (Windows NT 10.0; Win64; x64)")
    path <- paste("https://www.ipss.go.jp/p-toukei/JMD/", region, "/STATS/",   "Deaths_1x1.txt", sep = "")
    mx <- try(read.table(path, skip = 2, header = TRUE, na.strings = "."), TRUE)
    if(inherits(mx, "try-error"))
        stop("Connection error at www.mortality.org. Please check username, password and country label.")
    path <- paste("https://www.ipss.go.jp/p-toukei/JMD/", region, "/STATS/",   "Exposures_1x1.txt", sep = "")
    pop <- try(read.table(path, skip = 2, header = TRUE, na.strings = "."), TRUE)
    if(inherits(pop, "try-error"))
        stop("Exposures file not found at the Japanese Human Mortality Database")
    return(list(Deaths = mx, pop = pop))
}
