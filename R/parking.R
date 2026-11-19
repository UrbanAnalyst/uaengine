add_parking <- function (s, city, initial_mode) {

    # The file of parking data for this network, as selected by \pkg{m4ra}
    # from the hash of the vertex IDs of the network. This is an error if there
    # is more than one file.
    f <- m4ra::m4ra_parking_file (city)
    if (length (f) == 0L) {
        message (
            "No parking file found for [", city,
            "]. Parking densities can not be calculated."
        )
        return (s)
    }

    parking <- readRDS (f)
    p <- as.numeric (parking$parking / parking$building_volume)

    index <- geodist::geodist_min (s [, c ("x", "y")], parking [, c ("x", "y")])
    s$parking <- p [index]

    return (s)
}
