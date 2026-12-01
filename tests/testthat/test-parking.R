test_that ("tags for parking extraction", {

    tags <- uaengine:::ua_parking_osm_tags ()

    expect_false (any (duplicated (tags)))
    expect_false (any (grepl ("amentiy", tags)))
    expect_true ("nwr/amenity=parking" %in% tags)
    expect_true (all (c (
        "nwr/parking", "nwr/building=garage", "nwr/building=garages",
        "nwr/parking:lane:left", "nwr/parking:lane:right",
        "nwr/parking:lane:both"
    ) %in% tags))
})

test_that ("parking densities are added from the file selected by m4ra", {

    skip_if_not (
        "m4ra_parking_file" %in% getNamespaceExports ("m4ra"),
        "installed 'm4ra' has no 'm4ra_parking_file ()'"
    )

    parking <- data.frame (
        x = c (0, 1, 2), y = c (0, 0, 0),
        parking = c (10, 20, 30),
        building_volume = c (2, 4, 5)
    )
    f <- withr::local_tempfile (fileext = ".Rds")
    saveRDS (parking, f)
    s <- data.frame (x = c (0.1, 1.9), y = c (0, 0))

    testthat::local_mocked_bindings (
        m4ra_parking_file = function (city_name, ...) f,
        .package = "m4ra"
    )
    res <- uaengine:::add_parking (s, "test", "bicycle")
    expect_equal (res$parking, c (10 / 2, 30 / 5))

    # no file: input is returned unchanged, with a message
    testthat::local_mocked_bindings (
        m4ra_parking_file = function (city_name, ...) character (0L),
        .package = "m4ra"
    )
    expect_message (
        res <- uaengine:::add_parking (s, "test", "bicycle"),
        "No parking file found"
    )
    expect_identical (res, s)

    # several files is an error from 'm4ra', which is not hidden:
    testthat::local_mocked_bindings (
        m4ra_parking_file = function (city_name, ...) stop ("Multiple parking files"),
        .package = "m4ra"
    )
    expect_error (uaengine:::add_parking (s, "test", "bicycle"), "Multiple parking files")
})
