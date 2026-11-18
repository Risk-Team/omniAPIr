test_that("GRIIS matches checklist titles that spell out '&' as 'and'", {
    local_mocked_bindings(
        dataset_export = function(...) data.frame(
            title = c(
                "Global Register of Introduced and Invasive Species- Sao Tome and Principe",
                "Global Register of Introduced and Invasive Species - Gabon"
            ),
            datasetKey = c("stp-key", "gab-key")
        ),
        dataset_endpoint = function(dataset_key) {
            expect_equal(dataset_key, "stp-key")
            stop("Reached the correct STP checklist", call. = FALSE)
        },
        .package = "rgbif"
    )
    expect_error(
        get_invasive_alien_species("STP", output_filename = tempfile(fileext = ".zip")),
        "Reached the correct STP checklist"
    )
})
