test_that ("parse_osmium_bbox keeps signs and whole numbers", {

    out <- function (bb) {
        c ("Header:", "  Bounding boxes:", "Data:", paste0 ("  Bounding box: ", bb))
    }

    expect_equal (
        parse_osmium_bbox (out ("(4.3793095,51.8616672,4.6018092,51.9942735)")),
        c (4.3793095, 51.8616672, 4.6018092, 51.9942735)
    )
    expect_equal (
        parse_osmium_bbox (out ("(-71.049028,-33.028836,-70.9174615,-32.9763853)")),
        c (-71.049028, -33.028836, -70.9174615, -32.9763853)
    )
    expect_equal (
        parse_osmium_bbox (out ("(-0.5,-1,0,51)")),
        c (-0.5, -1, 0, 51)
    )
})
