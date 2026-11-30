# list_census_regions() tells census agglomerations from census metropolitan
# areas by their flag, which uses different codes in different censuses.

regions_response <- function(rows) {
  body <- paste0("geo_uid,name,type,population,flag,CMA_UID,CD_UID,PR_UID\n", paste0(rows, collapse = "\n"), "\n")
  structure(list(status_code = 200L, content = charToRaw(body),
                 headers = httr::insensitive(list(`data-version` = "d.1", `content-type` = "text/plain"))),
            class = "response")
}

test_that("list_census_regions labels CMAs and CAs in all censuses", {
  local_mocked_bindings(
    handle_cm_status_code = function(...) invisible(NULL),
    cm_GET = function(...) regions_response(c(
      "825,Calgary 1981,CMA,1,1,,,48",       # 1981 CMA
      "543,Brantford 1981,CMA,1,2,,,35",     # 1981 CA
      "535,Toronto 1991,CMA,1,A,,,35",       # 1986-1996 CMA
      "933,Vancouver 1991,CMA,1,B,,,59",     # 1986-1996 CMA
      "915,Kelowna 1991,CMA,1,C,,,59",       # 1986-1996 CA
      "999,Alma 1991,CMA,1,D,,,24",          # 1986-1996 CA, 2001+ CA
      "001,Granby 2021,CMA,1,K,,,24",        # 2001+ CA
      "5915022,Vancouver,CSD,1,CY,59933,5915,59"
    ))
  )
  result <- list_census_regions("CA1991", use_cache = FALSE, quiet = TRUE)
  expect_equal(result$level, c("CMA", "CA", "CMA", "CMA", "CA", "CA", "CA", "CSD"))
  expect_equal(result$municipal_status, c("1", "2", "A", "B", "C", "D", "K", "CY"))
})
