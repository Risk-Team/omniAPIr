test_that("OSM tag catalog contains expected feature classes", {
    catalog <- get_osm_tag_catalog()
    expected_classes <- c(
        "food_retail",
        "markets",
        "health_facilities",
        "schools",
        "water_points",
        "slaughterhouses",
        "veterinary_services",
        "storage",
        "transport_nodes",
        "border_crossings",
        "major_roads"
    )

    expect_named(catalog, expected_classes)
    expect_equal(list_osm_feature_classes(), expected_classes)
    expect_true("school" %in% catalog$schools$amenity)
    expect_true("hospital" %in% catalog$health_facilities$amenity)
})

test_that("OSM feature class validation rejects unknown classes", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )

    expect_error(
        get_osm_feature_class(region, "not_a_feature_class"),
        "Unknown OSM feature class.*not_a_feature_class.*Available feature classes"
    )
})

test_that("OSM tag set combining preserves repeated keys", {
    catalog <- get_osm_tag_catalog()
    combined <- omniAPIr:::combine_osm_tag_sets(
        catalog[c("health_facilities", "schools")]
    )

    expect_true("amenity" %in% names(combined))
    expect_true("hospital" %in% combined$amenity)
    expect_true("school" %in% combined$amenity)
    expect_equal(length(combined$amenity), length(unique(combined$amenity)))
})

test_that("OSM SQL only uses layer-supported columns", {
    tag_sets <- list(
        amenity = c("hospital", "school"),
        highway = "primary",
        shop = "supermarket"
    )

    points_clause <- omniAPIr:::build_osm_where_clause(
        tag_sets,
        column_tags = omniAPIr:::osm_default_layer_tags("points")
    )
    lines_clause <- omniAPIr:::build_osm_where_clause(
        tag_sets,
        column_tags = omniAPIr:::osm_default_layer_tags("lines")
    )
    promoted_points_clause <- omniAPIr:::build_osm_where_clause(
        tag_sets,
        column_tags = union(omniAPIr:::osm_default_layer_tags("points"), names(tag_sets))
    )

    expect_no_match(points_clause, '"amenity" (=|IN)')
    expect_no_match(points_clause, '"shop" (=|IN)')
    expect_match(points_clause, 'other_tags LIKE .*"amenity"=>"hospital"')
    expect_match(points_clause, 'other_tags LIKE .*"shop"=>"supermarket"')
    expect_match(lines_clause, '"highway" =')
    expect_match(lines_clause, 'other_tags LIKE .*"amenity"=>"school"')
    expect_match(promoted_points_clause, '"amenity" IN')
    expect_match(promoted_points_clause, '"shop" =')
})

test_that("OSM feature filtering matches tags stored in other_tags", {
    features <- sf::st_sf(
        osm_id = c("1", "2", "3"),
        other_tags = c(
            '"shop"=>"supermarket"',
            '"amenity"=>"school","name:en"=>"Example School"',
            '"amenity"=>"clinic"'
        ),
        geometry = sf::st_sfc(
            sf::st_point(c(36.8, -1.3)),
            sf::st_point(c(36.81, -1.31)),
            sf::st_point(c(36.82, -1.32)),
            crs = 4326
        )
    )

    result <- omniAPIr:::filter_osm_sf_by_tags(
        features,
        list(amenity = "school"),
        feature_class = "schools",
        feature_label = "Schools"
    )

    expect_equal(result$osm_id, "2")
    expect_equal(result$feature_class, "schools")
    expect_equal(result$feature_label, "Schools")
})

test_that("OSM region boundary preparation repairs invalid polygons", {
    bowtie <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(
            sf::st_polygon(list(rbind(
                c(0, 0),
                c(1, 1),
                c(1, 0),
                c(0, 1),
                c(0, 0)
            ))),
            crs = 4326
        )
    )

    fixed <- omniAPIr:::prepare_osm_region_boundary(bowtie)

    expect_s3_class(fixed, "sf")
    expect_true(all(sf::st_is_valid(fixed)))
    expect_equal(sf::st_crs(fixed)$epsg, 4326)
    expect_true(all(sf::st_dimension(fixed) == 2))
})

test_that("OSM match input uses explicit match_place when supplied", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )

    expect_equal(omniAPIr:::osm_match_input(region, "Kenya"), "Kenya")
    expect_error(
        omniAPIr:::osm_match_input(region, ""),
        "match_place must be a non-empty length-one character value"
    )
})

test_that("OSM cache key separates explicit match places", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )
    tag_sets <- list(amenity = "school")

    point_cache <- omniAPIr:::osm_cache_file(
        region_sf = region,
        provider = "geofabrik",
        match_level = 2,
        layers = "points",
        tag_sets = tag_sets,
        cache_dir = tempdir()
    )
    place_cache <- omniAPIr:::osm_cache_file(
        region_sf = region,
        provider = "geofabrik",
        match_level = 2,
        layers = "points",
        tag_sets = tag_sets,
        cache_dir = tempdir(),
        match_place = "Kenya"
    )

    expect_false(identical(point_cache, place_cache))
})

test_that("OSM cache key includes all explicit match places", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(20.5, 44)), crs = 4326)
    )
    tag_sets <- list(amenity = "school")

    one_extract <- omniAPIr:::osm_cache_file(
        region, "geofabrik", 2, "points", tag_sets, tempdir(),
        match_place = "Serbia"
    )
    two_extracts <- omniAPIr:::osm_cache_file(
        region, "geofabrik", 2, "points", tag_sets, tempdir(),
        match_place = c("Serbia", "Kosovo")
    )

    expect_false(identical(one_extract, two_extracts))
})

test_that("OSM extract coverage validation unions multiple provider zones", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = 0, ymin = 0, xmax = 2, ymax = 1
        ), crs = 4326))
    )
    west <- sf::st_sf(
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = 0, ymin = 0, xmax = 1, ymax = 1
        ), crs = 4326))
    )
    east <- sf::st_sf(
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = 1, ymin = 0, xmax = 2, ymax = 1
        ), crs = 4326))
    )

    local_mocked_bindings(
        osm_extract_zone = function(match_info, provider) {
            if (identical(match_info$url, "west")) west else east
        },
        .package = "omniAPIr"
    )

    expect_true(omniAPIr:::validate_osm_extract_coverage(
        region_sf = region,
        match_info = list(list(url = "west"), list(url = "east")),
        provider = "geofabrik",
        coverage_check = "error",
        min_coverage = 0.98
    ))
})

test_that("OSM provider fallbacks are used for validation and querying", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = -74.5, ymin = 18.0, xmax = -71.6, ymax = 20.1
        ), crs = 4326))
    )
    fallback_url <- "https://example.test/haiti-latest.osm.pbf"
    validated_provider <- queried_provider <- NULL

    local_mocked_bindings(
        osm_extract_zone = function(match_info, provider) {
            if (identical(provider, "openstreetmap_fr")) region else NULL
        },
        validate_osm_extract_coverage = function(region_sf, match_info, provider, ...) {
            validated_provider <<- provider
            TRUE
        },
        .package = "omniAPIr"
    )
    local_mocked_bindings(
        oe_match = function(...) {
            list(url = fallback_url, file_size = 1000)
        },
        oe_get = function(provider, ...) {
            queried_provider <<- provider
            sf::st_sf(
                osm_id = "1",
                amenity = "marketplace",
                geometry = sf::st_sfc(sf::st_point(c(-72.3, 18.6)), crs = 4326)
            )
        },
        .package = "osmextract"
    )

    result <- get_osm_features(
        region_sf = region,
        tag_sets = list(amenity = "marketplace"),
        provider = "geofabrik",
        match_place = "Haiti",
        layers = "points"
    )

    expect_equal(validated_provider, "openstreetmap_fr")
    expect_equal(queried_provider, "openstreetmap_fr")
    expect_equal(nrow(result$pts), 1)
})

test_that("OSM multi-extract queries merge and deduplicate features", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = 0, ymin = 0, xmax = 2, ymax = 1
        ), crs = 4326))
    )

    queried_places <- character()
    local_mocked_bindings(
        resolve_osm_match_providers = function(match_info, preferred_provider) {
            rep(preferred_provider, length(match_info))
        },
        validate_osm_extract_coverage = function(...) TRUE,
        .package = "omniAPIr"
    )
    local_mocked_bindings(
        oe_match = function(place, ...) {
            list(url = paste0(place, ".pbf"), file_size = 1000)
        },
        oe_get = function(place, ...) {
            place <- as.character(place)[[1]]
            queried_places <<- c(queried_places, place)
            ids <- if (place == "west") c("1", "2") else c("2", "3")
            x <- if (place == "west") c(0.25, 0.75) else c(1.25, 1.75)
            sf::st_sf(
                osm_id = ids,
                amenity = "school",
                geometry = sf::st_sfc(
                    lapply(x, function(x_coord) sf::st_point(c(x_coord, 0.5))),
                    crs = 4326
                )
            )
        },
        .package = "osmextract"
    )

    result <- get_osm_features(
        region_sf = region,
        tag_sets = list(amenity = "school"),
        match_place = c("west", "east"),
        layers = "points"
    )

    expect_equal(queried_places, c("west", "east"))
    expect_equal(sort(result$pts$osm_id), c("1", "2", "3"))
})

test_that("OSM extract coverage validation rejects partial provider zones", {
    india_bbox <- sf::st_as_sfc(sf::st_bbox(c(
        xmin = 68.1,
        ymin = 6.7,
        xmax = 97.2,
        ymax = 33.2
    ), crs = 4326))
    india_region <- sf::st_sf(id = 1, geometry = india_bbox)

    western_match <- list(
        url = "https://download.geofabrik.de/asia/india/western-zone-latest.osm.pbf",
        file_size = 216006656
    )
    india_match <- list(
        url = "https://download.geofabrik.de/asia/india-latest.osm.pbf",
        file_size = 1500000000
    )

    expect_error(
        omniAPIr:::validate_osm_extract_coverage(
            region_sf = india_region,
            match_info = western_match,
            provider = "geofabrik",
            coverage_check = "error",
            min_coverage = 0.98
        ),
        "covers .* of the requested region"
    )
    expect_true(omniAPIr:::validate_osm_extract_coverage(
        region_sf = india_region,
        match_info = india_match,
        provider = "geofabrik",
        coverage_check = "error",
        min_coverage = 0.50
    ))
})

test_that("empty OSM feature filtering returns empty sf objects", {
    empty_features <- list(
        pts = omniAPIr:::empty_osm_sf(),
        lines = omniAPIr:::empty_osm_sf(),
        poly = omniAPIr:::empty_osm_sf(),
        multipoly = omniAPIr:::empty_osm_sf()
    )

    result <- omniAPIr:::filter_osm_features_by_tags(
        empty_features,
        list(amenity = "school"),
        feature_class = "schools",
        feature_label = "Schools"
    )

    expect_s3_class(result$pts, "sf")
    expect_equal(nrow(result$pts), 0)
    expect_equal(sf::st_crs(result$pts)$epsg, 4326)
    expect_true("feature_class" %in% names(result$pts))
    expect_false(is.null(result$pts))
})

test_that("OSM feature class API splits one combined query by class", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )
    query_count <- 0
    captured_tag_sets <- NULL

    mocked_points <- sf::st_sf(
        osm_id = c("1", "2", "3"),
        amenity = c("hospital", "school", NA),
        shop = c(NA, NA, "supermarket"),
        geometry = sf::st_sfc(
            sf::st_point(c(36.8, -1.3)),
            sf::st_point(c(36.81, -1.31)),
            sf::st_point(c(36.82, -1.32)),
            crs = 4326
        )
    )

    local_mocked_bindings(
        get_osm_features = function(region_sf, tag_sets, ...) {
            query_count <<- query_count + 1
            captured_tag_sets <<- tag_sets
            list(
                pts = mocked_points,
                lines = omniAPIr:::empty_osm_sf(),
                poly = omniAPIr:::empty_osm_sf(),
                multipoly = omniAPIr:::empty_osm_sf()
            )
        }
    )

    result <- get_osm_feature_class(
        region,
        c("health_facilities", "schools"),
        layers = "points",
        verbose = FALSE
    )

    expect_equal(query_count, 1)
    expect_true("hospital" %in% captured_tag_sets$amenity)
    expect_true("school" %in% captured_tag_sets$amenity)
    expect_named(result, c("health_facilities", "schools"))
    expect_equal(result$health_facilities$pts$osm_id, "1")
    expect_equal(result$schools$pts$osm_id, "2")
    expect_equal(result$health_facilities$pts$feature_class, "health_facilities")
    expect_equal(result$schools$pts$feature_label, "Schools")
})

test_that("OSM feature class API exposes and does not cache failed layer queries", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )
    cache_dir <- tempfile("osm-cache-")
    dir.create(cache_dir)
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
    query_count <- 0

    local_mocked_bindings(
        get_osm_features = function(region_sf, tag_sets, ...) {
            query_count <<- query_count + 1
            result <- list(
                pts = omniAPIr:::empty_osm_sf(),
                lines = omniAPIr:::empty_osm_sf(),
                poly = omniAPIr:::empty_osm_sf(),
                multipoly = omniAPIr:::empty_osm_sf()
            )
            attr(result, "osm_failed_layers") <- "points"
            attr(result, "osm_query_errors") <- list(points = "test failure")
            result
        }
    )

    first <- get_osm_feature_class(
        region,
        "schools",
        cache_dir = cache_dir,
        layers = "points"
    )
    second <- get_osm_feature_class(
        region,
        "schools",
        cache_dir = cache_dir,
        layers = "points"
    )

    expect_equal(query_count, 2)
    expect_length(list.files(cache_dir, pattern = "[.]rds$"), 0)
    expect_equal(attr(first, "osm_failed_layers"), "points")
    expect_equal(attr(first, "osm_query_errors")$points, "test failure")
    expect_equal(attr(second, "osm_failed_layers"), "points")
})

test_that("OSM feature class API caches successful empty queries", {
    region <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(36.8, -1.3)), crs = 4326)
    )
    cache_dir <- tempfile("osm-cache-")
    dir.create(cache_dir)
    on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
    query_count <- 0

    local_mocked_bindings(
        get_osm_features = function(region_sf, tag_sets, ...) {
            query_count <<- query_count + 1
            result <- list(
                pts = omniAPIr:::empty_osm_sf(),
                lines = omniAPIr:::empty_osm_sf(),
                poly = omniAPIr:::empty_osm_sf(),
                multipoly = omniAPIr:::empty_osm_sf()
            )
            attr(result, "osm_failed_layers") <- character()
            attr(result, "osm_query_errors") <- list()
            result
        }
    )

    get_osm_feature_class(region, "schools", cache_dir = cache_dir, layers = "points")
    get_osm_feature_class(region, "schools", cache_dir = cache_dir, layers = "points")

    expect_equal(query_count, 1)
    expect_length(list.files(cache_dir, pattern = "[.]rds$"), 1)
})

test_that("OSM API metadata points users to feature classes and osmextract", {
    info <- get_api_info("OpenStreetMap")

    expect_equal(info$function_name, "get_osm_feature_class")
    expect_equal(info$base_url, "https://download.geofabrik.de/")
    expect_equal(info$r_packages, "osmextract")
    expect_match(info$description, "feature classes")
})

test_that("OSM spatial polygon matching resolves composite Geofabrik extracts", {
    gmb <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = -16.8143, ymin = 13.0642, xmax = -13.8020, ymax = 13.8163
        ), crs = 4326))
    )
    matched <- omniAPIr:::osm_spatial_match_extract(
        region_sf = gmb,
        provider = "geofabrik",
        match_level = 2,
        min_coverage = 0.98
    )

    expect_equal(matched$match_input, "Senegal and Gambia")
    expect_match(matched$match_info$url, "senegal-and-gambia-latest\\.osm\\.pbf$")

    sau <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = 42.0, ymin = 20.0, xmax = 48.0, ymax = 26.0
        ), crs = 4326))
    )
    matched_sau <- omniAPIr:::osm_spatial_match_extract(
        region_sf = sau,
        provider = "geofabrik",
        match_level = 2,
        min_coverage = 0.98
    )
    expect_equal(matched_sau$match_input, "GCC States")

    pt <- sf::st_sf(
        id = 1,
        geometry = sf::st_sfc(sf::st_point(c(-16.5, 13.4)), crs = 4326)
    )
    expect_null(omniAPIr:::osm_spatial_match_extract(pt))
})

test_that("get_osm_features recovers from fuzzy match_place mismatch via spatial fallback", {
    gmb <- sf::st_sf(
        id = 1,
        geometry = sf::st_as_sfc(sf::st_bbox(c(
            xmin = -16.8143, ymin = 13.0642, xmax = -13.8020, ymax = 13.8163
        ), crs = 4326))
    )
    queried_place <- queried_provider <- NULL

    local_mocked_bindings(
        oe_get = function(place, provider, ...) {
            queried_place <<- as.character(place)[[1]]
            queried_provider <<- provider
            sf::st_sf(
                osm_id = "1",
                amenity = "marketplace",
                geometry = sf::st_sfc(sf::st_point(c(-16.58, 13.45)), crs = 4326)
            )
        },
        .package = "osmextract"
    )

    result <- get_osm_features(
        region_sf = gmb,
        tag_sets = list(amenity = "marketplace"),
        provider = "geofabrik",
        match_place = "Gambia",
        layers = "points"
    )

    expect_equal(queried_place, "Senegal and Gambia")
    expect_equal(queried_provider, "geofabrik")
    expect_equal(nrow(result$pts), 1)
})
