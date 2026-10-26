hmdstatistic <-
function(sex, type = c("birth count","death count","population","exposure","mortality rate","life expectancy"), username, password)
{
   type = match.arg(type)
   Country = c("AUS","AUT","BLR","BEL","BGR","CAN","CHL","CZE","DNK",
               "DEUTNP", "DEUTE", "DEUTW","GRC", "EST","FIN","FRATNP",
               "FRACNP","HUN","ISL","IRL","ISR","ITA","JPN","LVA",
               "LTU","LUX","NLD","NZL_NP","NZL_MA","NZL_NM","NOR",
               "POL","PRT","RUS","SVK","SVN","ESP","SWE","CHE","TWN",
               "GBR_NP","GBRTENW","GBRCENW","GBR_SCO","GBR_NIR","USA",
               "UKR")
   file = switch(type, "birth count" = "Births.txt", "death count" = "Deaths_1x1.txt", "population" = "Population.txt", "exposure" = "Exposures_1x1.txt", "mortality rate" = "Mx_1x1.txt", "life expectancy" = "E0per.txt")  
   yname = switch(type, "birth count" = "Birth count", "death count" = "Death count", "population" = "Population", "exposure" = "Exposure", "mortality rate" = "Mortality rate", "life expectancy" = "Life expectancy")
   biglist = list()
   h <- hmd_login(username, password)
   for(i in seq_along(Country))
   {
       biglist[[i]] <- read.hmd(country = Country[i], sex = sex, file = file, yname = yname, handle = h)
       print(i); rm(i)
   }
   return(biglist)
}


