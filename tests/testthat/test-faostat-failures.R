mock_faostat_response <- function(response) {
    local_mocked_bindings(
        .latest_faostat_release = function(...) "7S2099",
        .get_faostat_token = function(verbose = FALSE) "token",
        .package = "omniAPIr",
        .env = parent.frame()
    )
    local_mocked_bindings(
        req_perform = function(req) response,
        .package = "httr2",
        .env = parent.frame()
    )
}

fetch_cahd <- function() {
    get_faostat_data(
        element = "6120",
        item = "healthy_diet",
        database = "CAHD",
        iso3 = "KEN",
        mrv = 1,
        verbose = FALSE
    )
}

test_that("malformed FAOSTAT responses raise instead of returning no data", {
    # Missing the "Area Code (ISO3)" column the parser selects.
    csv <- "Item Code,Item,Element Code,Element,Year,Value,Unit\n70040,CoHD,6226,Value,2024,4.5,PPP"
    mock_faostat_response(httr2::response(body = charToRaw(csv)))

    expect_error(fetch_cahd(), "Failed to process FAOSTAT response")
})

test_that("unexpected FAOSTAT HTTP statuses raise instead of returning no data", {
    mock_faostat_response(httr2::response(status_code = 202, body = charToRaw("queued")))

    expect_error(fetch_cahd(), "Unexpected HTTP status 202")
})

test_that("empty FAOSTAT bodies raise instead of returning no data", {
    mock_faostat_response(httr2::response(body = raw()))

    expect_error(fetch_cahd(), "Failed to process FAOSTAT response")
})

test_that("header-only FAOSTAT CSVs (the API's no-data reply) return an empty data frame", {
    csv <- "Domain Code,Domain,Area Code (ISO3),Area,Element Code,Element,Item Code,Item,Year Code,Year,Release,Unit,Value,Flag,Flag Description\n"
    mock_faostat_response(httr2::response(body = charToRaw(csv)))

    result <- suppressMessages(fetch_cahd())

    expect_s3_class(result, "data.frame")
    expect_equal(nrow(result), 0)
})
