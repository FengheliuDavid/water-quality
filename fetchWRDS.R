library(RPostgres)
library(dplyr)
library(readr)
library(dotenv)

setwd(dirname(rstudioapi::getActiveDocumentContext()$path))
getwd()
dotenv::load_dot_env(".env")

username = Sys.getenv("WRDS_USERNAME")
# print(username)

# create a function for WRDS database connection
fetchWRDS <- function(SQLCommand, account = "Yale") {
  if (account == "Yale") {
    wrds <- dbConnect(Postgres(),
                      host='wrds-pgdata.wharton.upenn.edu',
                      port=9737,
                      user=Sys.getenv("WRDS_USERNAME"),
                      password=Sys.getenv("WRDS_PASSWORD"),
                      dbname='wrds',
                      sslmode='require')
    # collect data into dplyr::tibble
    data <- tbl(wrds, sql(paste0(SQLCommand))) %>% collect()
    # close connection. Recall `fetchWRDS()` method for next usage
    dbDisconnect(wrds)  
  }
  
  return(data)
}

### test
# tmp <- fetchWRDS("SELECT permno, ret, abs(prc) as prc, altprc, shrout, vol, date FROM crsp.msf")
# tmp 