# Constructors & accessors --------------------------------------------------

test_that("new_rack_id_pins basic construction", {
  id <- new_rack_id_pins("my_board")
  expect_s3_class(id, "rack_id_pins")
  expect_s3_class(id, "rack_id")
  expect_equal(id$id, "my_board")
  expect_null(id$version)
})

test_that("new_rack_id_pins with version", {
  id <- new_rack_id_pins("my_board", "v1")
  expect_equal(id$version, "v1")
})

test_that("new_rack_id_pins rejects empty version", {
  expect_error(
    new_rack_id_pins("my_board", ""),
    class = "rack_id_pins_invalid_version"
  )
})

test_that("new_rack_id_pins rejects an NA version", {
  expect_error(
    new_rack_id_pins("my_board", NA_character_),
    class = "rack_id_invalid_version"
  )
})

test_that("new_rack_id_pins_connect basic construction", {

  id <- new_rack_id_pins_connect("alice", "my_board")

  expect_s3_class(id, "rack_id_pins_connect")
  expect_s3_class(id, "rack_id_pins")
  expect_s3_class(id, "rack_id")
  expect_equal(id$user, "alice")
  expect_equal(id$id, "my_board")
  expect_null(id$version)
})

test_that("new_rack_id_pins_connect with version", {
  id <- new_rack_id_pins_connect("alice", "my_board", "v1")
  expect_equal(id$version, "v1")
})

test_that("new_rack_id_pins_connect rejects empty user", {
  expect_error(
    new_rack_id_pins_connect("", "my_board"),
    class = "rack_id_pins_connect_invalid_user"
  )
})

test_that("new_rack_id_pins_connect rejects an NA version", {
  expect_error(
    new_rack_id_pins_connect("alice", "my_board", NA_character_),
    class = "rack_id_invalid_version"
  )
})

test_that("pin_name.rack_id_pins returns the slug", {
  id <- new_rack_id_pins("my_board")
  expect_equal(pin_name(id), "my_board")
})

test_that("pin_name.rack_id_pins_connect returns qualified slug", {
  id <- new_rack_id_pins_connect("alice", "my_board")
  expect_equal(pin_name(id), "alice/my_board")
})

test_that("format.rack_id_pins", {

  id <- new_rack_id_pins("board")
  expect_equal(format(id), "<rack_id_pins: board>")

  id_v <- new_rack_id_pins("board", "v1")
  expect_equal(format(id_v), "<rack_id_pins: board@v1>")
})

test_that("format.rack_id_pins_connect", {

  id <- new_rack_id_pins_connect("alice", "board")
  expect_equal(format(id), "<rack_id_pins_connect: alice/board>")

  id_v <- new_rack_id_pins_connect("alice", "board", "v1")
  expect_equal(format(id_v), "<rack_id_pins_connect: alice/board@v1>")
})

test_that("as_rack_id builds a local id for a file board", {

  backend <- pins::board_temp(versioned = TRUE)
  id <- as_rack_id(list(id = "board"), backend)

  expect_s3_class(id, "rack_id_pins")
  expect_false(inherits(id, "rack_id_pins_connect"))
  expect_equal(id$id, "board")
})

test_that("as_rack_id keys a connect id on the account", {

  backend <- mock_board_connect(account = "nicolas")
  id <- as_rack_id(list(id = "board"), backend)

  expect_s3_class(id, "rack_id_pins_connect")
  expect_equal(id$user, "nicolas")
  expect_equal(id$id, "board")
})

test_that("as_rack_id lets an explicit user override the account", {

  backend <- mock_board_connect(account = "nicolas")
  id <- as_rack_id(list(id = "board", user = "alice"), backend)

  expect_s3_class(id, "rack_id_pins_connect")
  expect_equal(id$user, "alice")
  expect_equal(id$id, "board")
})

test_that("as_rack_id carries and cleans the version", {

  backend <- pins::board_temp(versioned = TRUE)

  with_v <- as_rack_id(list(id = "b", version = "v1"), backend)
  expect_equal(with_v$version, "v1")

  null_v <- as_rack_id(list(id = "b", version = "null"), backend)
  expect_null(null_v$version)
  expect_null(as_rack_id(list(id = "b"), backend)$version)
})

test_that("as_rack_id accepts the legacy board_name key", {

  backend <- pins::board_temp(versioned = TRUE)
  id <- as_rack_id(list(name = "legacy_board"), backend)

  expect_equal(id$id, "legacy_board")
})

# rack_create / rack_append -------------------------------------------------

test_that("rack_create keys on the supplied id; name is a separate attribute", {

  backend <- pins::board_temp(versioned = TRUE)

  id <- rack_create(
    backend, list(blocks = list()),
    id = "egoistic_lowchen", name = "My Cool Board!"
  )

  expect_equal(id$id, "egoistic_lowchen")
  expect_equal(pins::pin_list(backend), "egoistic_lowchen")
  expect_equal(rack_name(id, backend), "My Cool Board!")
})

test_that("rack_create errors on a colliding explicit id (no overwrite)", {

  # A create never overwrites: appending to an existing record is rack_append's
  # job. The save observer upserts (update when the id exists), so it only
  # reaches rack_create for a genuinely new id.
  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "dup", name = "First")

  expect_error(
    rack_create(backend, list(blocks = list(b = 2)), id = "dup",
                name = "Second"),
    class = "rack_create_exists"
  )

  expect_length(pins::pin_list(backend), 1L)
  expect_equal(nrow(rack_info(new_rack_id_pins("dup"), backend)), 1L)
})

test_that("distinct boards with the same name stay distinct (no merge)", {

  # Regression for #61: a name-keyed store appended a version and silently
  # merged two genuinely different boards into one pin.
  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "egoistic_lowchen",
              name = "Quarterly report")
  rack_create(backend, list(blocks = list(b = 2)), id = "crass_gecko",
              name = "Quarterly report")

  expect_setequal(
    pins::pin_list(backend),
    c("egoistic_lowchen", "crass_gecko")
  )

  records <- rack_list(backend)
  expect_length(records, 2L)
  expect_equal(chr_xtr(records, "name"),
               c("Quarterly report", "Quarterly report"))
})

test_that("titles that sanitize alike stay distinct (no collapse)", {

  # `My Workflow!` and `My Workflow?` both collapse to one slug; distinct ids
  # keep them apart.
  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "id_one",
              name = "My Workflow!")
  rack_create(backend, list(blocks = list()), id = "id_two",
              name = "My Workflow?")

  records <- rack_list(backend)
  expect_length(records, 2L)
  expect_setequal(chr_xtr(records, "name"),
                  c("My Workflow!", "My Workflow?"))
})

test_that("rack_append adds a version and preserves the name", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "board-x",
              name = "Original")
  Sys.sleep(1.1)
  res <- rack_append(new_rack_id_pins("board-x"), backend,
                     list(blocks = list(a = 2)))

  expect_equal(res$id, "board-x")
  expect_length(pins::pin_list(backend), 1L)
  expect_equal(nrow(rack_info(new_rack_id_pins("board-x"), backend)), 2L)
  expect_equal(rack_name(new_rack_id_pins("board-x"), backend), "Original")
})

test_that("rack_append reports no version when the lookup fails after upload", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "wf", name = "WF")

  # The pin_upload call consults pin_versions itself to prune, so the failure
  # has to be armed by the write rather than mocked in up front.
  uploaded <- FALSE
  real_upload <- pins::pin_upload
  real_versions <- pins::pin_versions

  local_mocked_bindings(
    pin_upload = function(...) {
      out <- real_upload(...)
      uploaded <<- TRUE
      out
    },
    pin_versions = function(...) {
      if (uploaded) {
        stop("Posit Connect API failed [502]")
      }
      real_versions(...)
    },
    .package = "pins"
  )

  Sys.sleep(1.1)
  res <- suppressWarnings(
    rack_append(new_rack_id_pins("wf"), backend, list(blocks = list(a = 2)))
  )

  expect_null(res$version)
  expect_equal(board_query_string(res, backend), "?id=wf")
})

test_that("rack_append errors when the record does not exist", {

  # rack_append only appends; creating a missing record is rack_create's job.
  backend <- pins::board_temp(versioned = TRUE)

  expect_error(
    rack_append(new_rack_id_pins("absent"), backend, list(blocks = list())),
    class = "rack_append_missing"
  )

  expect_length(pins::pin_list(backend), 0L)
})

test_that("rack_create persists and rack_list finds it as a record", {

  backend <- pins::board_temp(versioned = TRUE)

  res <- rack_create(backend, list(blocks = list()), id = "test-board",
                     name = "Test Board")

  expect_s3_class(res, "rack_id_pins")
  expect_equal(res$id, "test-board")
  expect_true(not_null(res$version))

  boards <- rack_list(backend)
  expect_length(boards, 1L)
  expect_s3_class(boards[[1L]], "rack_record")
  expect_equal(boards[[1L]]$id, "test-board")
  expect_equal(boards[[1L]]$name, "Test Board")
})

test_that("file-board rack_list skips unchanged pin directories (#85)", {

  backend <- pins::board_temp(versioned = TRUE)
  local_pin_cache$reset()
  withr::defer(local_pin_cache$reset())

  rack_create(backend, list(blocks = list()), id = "alpha", name = "Alpha")
  rack_create(backend, list(blocks = list()), id = "beta", name = "Beta")

  rack_list(backend)   # warms the per-directory cache

  walked <- 0L
  real_pin_meta <- pins::pin_meta
  local_mocked_bindings(
    pin_meta = function(...) {
      walked <<- walked + 1L
      real_pin_meta(...)
    },
    .package = "pins"
  )

  records <- rack_list(backend)

  expect_equal(walked, 0L)
  expect_length(records, 2L)
  expect_setequal(chr_xtr(records, "name"), c("Alpha", "Beta"))
})

test_that("file-board rack_list re-walks only the changed pin (#85)", {

  backend <- pins::board_temp(versioned = TRUE)
  local_pin_cache$reset()
  withr::defer(local_pin_cache$reset())

  rack_create(backend, list(blocks = list()), id = "alpha", name = "Alpha")
  rack_create(backend, list(blocks = list()), id = "beta", name = "Beta")

  rack_list(backend)   # warms the cache for both pins

  Sys.sleep(1.1)
  rack_rename(new_rack_id_pins("alpha"), backend, "Alpha renamed")

  walked <- character()
  real_pin_meta <- pins::pin_meta
  local_mocked_bindings(
    pin_meta = function(board, name, ...) {
      walked <<- c(walked, name)
      real_pin_meta(board, name, ...)
    },
    .package = "pins"
  )

  records <- rack_list(backend)

  expect_equal(walked, "alpha")

  nm <- set_names(chr_xtr(records, "name"), chr_xtr(records, "id"))
  expect_equal(nm[["alpha"]], "Alpha renamed")
  expect_equal(nm[["beta"]], "Beta")
})

test_that("file-board rack_list tracks pins added and removed (#85)", {

  backend <- pins::board_temp(versioned = TRUE)
  local_pin_cache$reset()
  withr::defer(local_pin_cache$reset())

  rack_create(backend, list(blocks = list()), id = "alpha", name = "Alpha")
  rack_create(backend, list(blocks = list()), id = "beta", name = "Beta")

  expect_setequal(chr_xtr(rack_list(backend), "id"), c("alpha", "beta"))

  rack_create(backend, list(blocks = list()), id = "gamma", name = "Gamma")
  rack_purge(new_rack_id_pins("alpha"), backend)

  expect_setequal(chr_xtr(rack_list(backend), "id"), c("beta", "gamma"))
})

test_that("a content hash is stored per version, read via rack_content_hash", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "hashed", name = "H")

  meta <- pins::pin_meta(backend, "hashed")
  expect_true(not_null(meta$user$content_hash))
  expect_equal(
    rack_content_hash(new_rack_id_pins("hashed"), backend),
    meta$user$content_hash
  )
})

# rack_name / rack_rename ---------------------------------------------------

test_that("rack_name falls back to the slug for legacy pins", {

  backend <- pins::board_temp(versioned = TRUE)

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(x = 1), tmp, null = "null")
  pins::pin_upload(backend, tmp, "legacy_slug", versioned = TRUE,
                   metadata = list(format = "v1"), tags = "blockr-session")

  id <- new_rack_id_pins("legacy_slug")

  expect_equal(rack_name(id, backend), "legacy_slug")
})

test_that("rack_name returns the written name once one is set", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "named", name = "A Name")

  expect_equal(rack_name(new_rack_id_pins("named"), backend), "A Name")
})

test_that("rack_rename writes the name without changing identity", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "stable-id", name = "Before")
  Sys.sleep(1.1)
  res <- rack_rename(new_rack_id_pins("stable-id"), backend, "After")

  expect_equal(res$id, "stable-id")
  expect_equal(pins::pin_list(backend), "stable-id")
  expect_equal(rack_name(new_rack_id_pins("stable-id"), backend), "After")
})

test_that("rack_rename reports no version when the lookup fails after upload", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "stable-id", name = "Before")

  uploaded <- FALSE
  real_upload <- pins::pin_upload
  real_versions <- pins::pin_versions

  local_mocked_bindings(
    pin_upload = function(...) {
      out <- real_upload(...)
      uploaded <<- TRUE
      out
    },
    pin_versions = function(...) {
      if (uploaded) {
        stop("Posit Connect API failed [502]")
      }
      real_versions(...)
    },
    .package = "pins"
  )

  Sys.sleep(1.1)
  res <- suppressWarnings(
    rack_rename(new_rack_id_pins("stable-id"), backend, "After")
  )

  expect_null(res$version)
})

test_that("rack_rename errors when the record has no versions", {

  backend <- pins::board_temp(versioned = TRUE)

  suppressWarnings(
    expect_error(
      rack_rename(new_rack_id_pins("nope"), backend, "X"),
      class = "rack_rename_no_versions"
    )
  )
})

# rack_exists ---------------------------------------------------------------

test_that("rack_exists reflects whether the record is stored", {

  backend <- pins::board_temp(versioned = TRUE)
  rack_create(backend, list(blocks = list()), id = "here", name = "Here")

  expect_true(rack_exists(new_rack_id_pins("here"), backend))
  expect_false(rack_exists(new_rack_id_pins("absent"), backend))
})

# rack_record ---------------------------------------------------------------

# rack_info / rack_load -----------------------------------------------------

test_that("rack_info returns version data.frame", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "info-test", name = "Info")
  rack_append(new_rack_id_pins("info-test"), backend,
              list(blocks = list(v = 2)))

  info <- rack_info(new_rack_id_pins("info-test"), backend)

  expect_s3_class(info, "data.frame")
  expect_equal(nrow(info), 2L)

  cols <- colnames(info)
  expect_true("version" %in% cols)
  expect_true("created" %in% cols)
  expect_true("ref" %in% cols)
  expect_false("hash" %in% cols)

  # local pins resolve ref to the content pin-hash carried by pin_versions
  expect_setequal(info$ref, pins::pin_versions(backend, "info-test")$hash)
})

test_that("rack_info returns empty data.frame for missing pin", {

  backend <- pins::board_temp(versioned = TRUE)

  info <- rack_info(new_rack_id_pins("nonexistent"), backend)

  expect_s3_class(info, "data.frame")
  expect_equal(nrow(info), 0L)
})

test_that("rack_load succeeds with valid pin", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1), format = "test"),
              id = "load-test", name = "Load Test")

  result <- rack_load(new_rack_id_pins("load-test"), backend)
  expect_type(result, "list")
  expect_equal(result$blocks$a, 1L)
})

test_that("rack_load with specific version", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(v = 1)), id = "ver-load", name = "VL")
  rack_append(new_rack_id_pins("ver-load"), backend, list(blocks = list(v = 2)))

  info <- rack_info(new_rack_id_pins("ver-load"), backend)
  older <- info$version[2L]

  result <- rack_load(new_rack_id_pins("ver-load", older), backend)
  expect_equal(result$blocks$v, 1L)
})

test_that("rack_load errors on missing pin", {

  backend <- pins::board_temp(versioned = TRUE)

  suppressWarnings(
    expect_error(
      rack_load(new_rack_id_pins("does-not-exist"), backend),
      class = "rack_load_no_versions"
    )
  )
})

test_that("rack_load errors on pin without blockr tags", {

  backend <- pins::board_temp(versioned = TRUE)

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(x = 1), tmp)

  pins::pin_upload(
    backend, tmp, "no-tags",
    metadata = list(format = "v1")
  )

  expect_error(
    rack_load(new_rack_id_pins("no-tags"), backend),
    class = "rack_load_invalid_tags"
  )
})

test_that("rack_list filters out non-blockr pins", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "blockr-board",
              name = "Blockr Board")

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(list(x = 1), tmp)
  pins::pin_upload(backend, tmp, "other-pin")

  ids <- chr_xtr(rack_list(backend), "id")

  expect_true("blockr-board" %in% ids)
  expect_false("other-pin" %in% ids)
})

test_that("rack_delete removes specific version", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "del-ver", name = "Del")
  rack_append(new_rack_id_pins("del-ver"), backend, list(blocks = list(v = 2)))

  info <- rack_info(new_rack_id_pins("del-ver"), backend)
  expect_equal(nrow(info), 2L)

  older <- info$version[2L]
  rack_delete(new_rack_id_pins("del-ver", older), backend)

  remaining <- rack_info(new_rack_id_pins("del-ver"), backend)
  expect_equal(nrow(remaining), 1L)
  expect_false(older %in% remaining$version)
})

test_that("rack_purge removes entire pin", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "purge-me", name = "Purge")

  expect_true("purge-me" %in% pins::pin_list(backend))

  rack_purge(new_rack_id_pins("purge-me"), backend)

  expect_false("purge-me" %in% pins::pin_list(backend))
})

# Connect: rack_list --------------------------------------------------------

test_that("rack_list on Connect lists every pin without a per-pin probe", {

  board <- mock_board_connect()
  connect_owner_cache$reset()
  withr::defer(connect_owner_cache$reset())

  probed <- FALSE

  local_mocked_bindings(
    connect_api = function(board, route, ...) {
      if (grepl("GET /users", route, fixed = TRUE)) {
        return(list(username = "user_a"))
      }
      list(
        list(name = "wf-a", title = "WF A", content_category = "pin",
             owner_guid = "g", last_deployed_time = "2020-02-01T00:00:00Z"),
        list(name = "plain-b", title = "Plain B", content_category = "pin",
             owner_guid = "g", last_deployed_time = "2020-01-01T00:00:00Z")
      )
    }
  )
  local_mocked_bindings(
    pin_meta = function(...) {
      probed <<- TRUE
      stop("must not probe a pin at list time")
    },
    .package = "pins"
  )

  result <- rack_list(board)

  expect_false(probed)
  expect_length(result, 2L)
  expect_equal(result[[1L]]$id, "wf-a")
  expect_equal(result[[2L]]$id, "plain-b")
  expect_equal(result[[1L]]$name, "WF A")
  expect_equal(result[[1L]]$user, "user_a")
  expect_equal(result[[1L]]$saved, as.POSIXct("2020-02-01", tz = "UTC"))
})

test_that("rack_list on Connect resolves owners from the bulk listing", {

  board <- mock_board_connect()
  connect_owner_cache$reset()
  withr::defer(connect_owner_cache$reset())

  record_listing <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-owner", name = "blockr-fixture-owner"
    )
    connect_api(
      board_a, "GET /content",
      query = list(name = "blockr-fixture-owner", include = "owner")
    )
  }
  items <- connect_fixture(
    "content_include_owner",
    record_listing,
    pin_cleanup(board_a, "blockr-fixture-owner")
  )

  routes <- character()
  includes <- character()

  local_mocked_bindings(
    connect_api = function(board, route, ..., query = NULL) {
      routes[[length(routes) + 1L]] <<- route
      includes[[length(includes) + 1L]] <<- coal(query$include, NA_character_)
      items
    }
  )

  result <- rack_list(board)

  expect_equal(items[[1L]][["owner"]][["username"]], "user_a")
  expect_equal(routes, "GET /content")
  expect_equal(includes, "owner")
  expect_equal(chr_xtr(result, "user"), "user_a")
})

test_that("rack_list on Connect skips non-pin content", {

  board <- mock_board_connect()
  connect_owner_cache$reset()
  withr::defer(connect_owner_cache$reset())

  local_mocked_bindings(
    connect_api = function(board, route, ...) {
      if (grepl("GET /users", route, fixed = TRUE)) {
        return(list(username = "user_a"))
      }
      list(
        list(name = "wf", title = "WF", content_category = "pin",
             owner_guid = "g"),
        list(name = "an-app", title = "App", content_category = "application")
      )
    }
  )

  result <- rack_list(board)

  expect_length(result, 1L)
  expect_equal(result[[1L]]$id, "wf")
})

test_that("connect_owner_cache resolves an owner once and caches it", {

  board <- mock_board_connect()
  connect_owner_cache$reset()
  withr::defer(connect_owner_cache$reset())

  calls <- 0L
  local_mocked_bindings(
    connect_api = function(board, route, ...) {
      calls <<- calls + 1L
      list(username = "user_a")
    }
  )

  first <- connect_owner_cache$lookup(board, "guid-1")
  second <- connect_owner_cache$lookup(board, "guid-1")

  expect_equal(first, "user_a")
  expect_equal(second, "user_a")
  expect_equal(calls, 1L)
})

test_that("rack_list on Connect ignores the tags argument", {

  board <- mock_board_connect()
  connect_owner_cache$reset()
  withr::defer(connect_owner_cache$reset())

  local_mocked_bindings(
    connect_api = function(board, route, ...) {
      if (grepl("GET /users", route, fixed = TRUE)) {
        return(list(username = "user_a"))
      }
      if (identical(route, "GET /content")) {
        return(
          list(
            list(name = "wf", title = "WF", content_category = "pin",
                 owner_guid = "g", last_deployed_time = "2020-01-01T00:00:00Z")
          )
        )
      }
      list()
    }
  )
  local_mocked_bindings(
    pin_search = function(...) stop("Connect listing must not call pin_search"),
    pin_meta = function(...) stop("Connect listing must not probe pins"),
    .package = "pins"
  )

  result <- rack_list(board, tags = "does-not-match")

  expect_length(result, 1L)
  expect_equal(result[[1L]]$id, "wf")
})

# Connect: rack_info / rack_load --------------------------------------------

test_that("rack_info on Connect returns version data.frame", {

  board <- mock_board_connect()

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    modified <- blockr_test_session
    modified$blocks$c <- list(type = "plot_block")
    rack_append(
      new_rack_id_pins_connect(board_a$account, "blockr-fixture-board"),
      board_a, modified
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_tagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  local_mocked_bindings(
    pin_versions = function(board, name, ...) versions,
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  info <- rack_info(id, board)

  expect_s3_class(info, "data.frame")
  expect_equal(nrow(info), nrow(versions))

  cols <- colnames(info)
  expect_true("version" %in% cols)
  expect_true("created" %in% cols)
  expect_true("ref" %in% cols)
  expect_false("hash" %in% cols)

  # Connect has no hash column, so ref resolves to the version integer
  expect_identical(info$ref, paste0("v", info$version))
})

test_that("rack_load on Connect uses qualified pin name", {

  board <- mock_board_connect()

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    modified <- blockr_test_session
    modified$blocks$c <- list(type = "plot_block")
    rack_append(
      new_rack_id_pins_connect(board_a$account, "blockr-fixture-board"),
      board_a, modified
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_tagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  latest_ver <- versions$version[1L]

  record_meta <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    pins::pin_meta(board_a, qualified, version = latest_ver)
  }
  meta <- connect_fixture("pin_meta_tagged", record_meta)

  record_download <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")

    dl_path <- pins::pin_download(
      board_a, qualified, latest_ver, meta$pin_hash
    )

    jsonlite::fromJSON(dl_path, simplifyVector = FALSE)
  }
  download_data <- connect_fixture("pin_download_tagged", record_download)

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(download_data, tmp, auto_unbox = TRUE, null = "null")

  requested_names <- character()

  local_mocked_bindings(
    pin_versions = function(board, name, ...) {
      requested_names[[length(requested_names) + 1L]] <<- name
      versions
    },
    pin_meta = function(board, name, ...) meta,
    pin_download = function(...) tmp,
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  result <- rack_load(id, board)

  expect_type(result, "list")
  expect_true(not_null(result$blocks))
  expect_true("user_a/my_board" %in% requested_names)
})

test_that("rack_load on Connect errors for missing pin", {

  board <- mock_board_connect()

  record_error <- function() {

    nonexistent <- paste0(board_a$account, "/nonexistent-pin")

    tryCatch(
      pins::pin_versions(board_a, nonexistent),
      error = function(e) {
        msg <- conditionMessage(e)
        list(message = msg)
      }
    )
  }
  versions_err <- connect_fixture("pin_versions_error", record_error)

  local_mocked_bindings(
    pin_versions = function(...) stop(versions_err$message),
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "nonexistent")

  suppressWarnings(
    expect_error(rack_load(id, board), class = "rack_load_no_versions")
  )
})

test_that("rack_load on Connect errors for pin without blockr tags", {

  board <- mock_board_connect()

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-plain")
    upload_blockr_json(
      board_a, list(x = 1), "blockr-fixture-plain",
      versioned = TRUE,
      metadata = list(format = "v1")
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_untagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-plain")
  )

  untagged_ver <- versions$version[1L]

  record_meta <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-plain")
    pins::pin_meta(board_a, qualified, version = untagged_ver)
  }
  meta <- connect_fixture("pin_meta_untagged", record_meta)

  local_mocked_bindings(
    pin_versions = function(...) versions,
    pin_meta = function(...) meta,
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "plain_pin")

  expect_error(rack_load(id, board), class = "rack_load_invalid_tags")
})

test_that("rack_load on Connect loads specific version directly", {

  board <- mock_board_connect()

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    modified <- blockr_test_session
    modified$blocks$c <- list(type = "plot_block")
    rack_append(
      new_rack_id_pins_connect(board_a$account, "blockr-fixture-board"),
      board_a, modified
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_tagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  older_ver <- versions$version[2L]

  record_meta <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    pins::pin_meta(board_a, qualified, version = older_ver)
  }
  meta <- connect_fixture("pin_meta_specific_version", record_meta)

  record_download <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    dl_path <- pins::pin_download(
      board_a, qualified, older_ver, meta$pin_hash
    )
    jsonlite::fromJSON(dl_path, simplifyVector = FALSE)
  }
  download_data <- connect_fixture(
    "pin_download_specific_version",
    record_download
  )

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(download_data, tmp, auto_unbox = TRUE, null = "null")

  versions_called <- FALSE

  local_mocked_bindings(
    pin_versions = function(...) {
      versions_called <<- TRUE
      versions
    },
    pin_meta = function(...) meta,
    pin_download = function(...) tmp,
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board", version = older_ver)
  result <- rack_load(id, board)

  expect_type(result, "list")
  expect_true(not_null(result$blocks))
  expect_false(versions_called)
})

test_that("rack_load on Connect from another user uses qualified name", {

  board <- mock_board_connect(account = "user_b")

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    modified <- blockr_test_session
    modified$blocks$c <- list(type = "plot_block")
    rack_append(
      new_rack_id_pins_connect(board_a$account, "blockr-fixture-board"),
      board_a, modified
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_tagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  latest_ver <- versions$version[1L]

  record_meta <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    pins::pin_meta(board_a, qualified, version = latest_ver)
  }
  meta <- connect_fixture("pin_meta_tagged", record_meta)

  record_download <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    dl_path <- pins::pin_download(
      board_a, qualified, latest_ver, meta$pin_hash
    )
    jsonlite::fromJSON(dl_path, simplifyVector = FALSE)
  }
  download_data <- connect_fixture("pin_download_tagged", record_download)

  tmp <- withr::local_tempfile(fileext = ".json")
  jsonlite::write_json(download_data, tmp, auto_unbox = TRUE, null = "null")

  requested_names <- character()

  local_mocked_bindings(
    pin_versions = function(board, name, ...) {
      requested_names[length(requested_names) + 1L] <<- name
      versions
    },
    pin_meta = function(...) meta,
    pin_download = function(...) tmp,
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  result <- rack_load(id, board)

  expect_type(result, "list")
  expect_true("user_a/my_board" %in% requested_names)
})

# Connect: rack_create / rack_rename / rack_name ----------------------------

test_that("rack_create on Connect returns a connect rack_id", {

  board <- mock_board_connect(account = "user_a")

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_single",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  local_mocked_bindings(
    pin_upload = function(...) invisible(),
    pin_versions = function(...) versions,
    pin_exists = function(...) FALSE,
    .package = "pins"
  )
  local_mocked_bindings(
    connect_content_find = function(board, name) list(guid = "g"),
    connect_api = function(...) list()
  )

  result <- rack_create(board, blockr_test_session, id = "my_board",
                        name = "my_board")

  expect_s3_class(result, "rack_id_pins_connect")
  expect_equal(result$user, "user_a")
  expect_equal(result$id, "my_board")
  expect_true(not_null(result$version))
})

test_that("rack_create on Connect uploads to the owner-qualified slug", {

  board <- mock_board_connect(account = "user_a")

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-new")
    try(pins::pin_delete(board_a, qualified), silent = TRUE)
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-new", name = "blockr-fixture-new"
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_single",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-new")
  )

  uploaded_name <- NULL

  local_mocked_bindings(
    pin_upload = function(board, paths, name, ...) {
      uploaded_name <<- name
      invisible()
    },
    pin_versions = function(...) versions,
    pin_exists = function(...) FALSE,
    .package = "pins"
  )
  local_mocked_bindings(
    connect_content_find = function(board, name) list(guid = "g"),
    connect_api = function(...) list()
  )

  result <- rack_create(board, blockr_test_session, id = "my_new_board",
                        name = "my_new_board")

  expect_s3_class(result, "rack_id_pins_connect")
  expect_equal(result$id, "my_new_board")
  expect_equal(result$version, versions$version[1L])
  expect_equal(uploaded_name, "user_a/my_new_board")
})

test_that("rack_create on Connect reports no version when the lookup fails", {

  board <- mock_board_connect(account = "user_a")

  local_mocked_bindings(
    pin_upload = function(...) invisible(),
    pin_exists = function(...) FALSE,
    pin_versions = function(...) stop("Posit Connect API failed [502]"),
    .package = "pins"
  )
  local_mocked_bindings(
    connect_content_find = function(board, name) list(guid = "g"),
    connect_api = function(...) list()
  )

  res <- suppressWarnings(
    rack_create(board, blockr_test_session, id = "my_new_board",
                name = "my_new_board")
  )

  expect_null(res$version)
  expect_equal(board_query_string(res, board), "?id=my_new_board")
})

test_that("rack_create on Connect sets the content title to the name", {

  board <- mock_board_connect(account = "user_a")

  versions <- data.frame(
    version = "20200101T000000Z-aaaaa",
    created = as.POSIXct("2020-01-01", tz = "UTC"),
    hash = "abc123",
    stringsAsFactors = FALSE
  )

  uploaded_title <- NULL

  local_mocked_bindings(
    pin_upload = function(board, paths, name, ..., title = NULL) {
      uploaded_title <<- title
      invisible()
    },
    pin_versions = function(...) versions,
    pin_exists = function(...) FALSE,
    .package = "pins"
  )

  rack_create(board, blockr_test_session, id = "fixed_slug",
              name = "A Human Title")

  expect_equal(uploaded_title, "A Human Title")
})

test_that("a Connect append preserves the content title, not boilerplate", {

  board <- mock_board_connect(account = "user_a")

  versions <- data.frame(
    version = "20200101T000000Z-aaaaa",
    created = as.POSIXct("2020-01-01", tz = "UTC"),
    hash = "abc123",
    stringsAsFactors = FALSE
  )

  # mirror pins: an upload with no title falls back to the boilerplate
  # default_title, which is what the next read would then see
  boilerplate <- "user_a/board-x: a pinned .json file"
  stored_title <- "My Board"

  local_mocked_bindings(
    pin_upload = function(board, paths, name, ..., title = NULL) {
      stored_title <<- if (is.null(title)) boilerplate else title
      invisible()
    },
    pin_versions = function(...) versions,
    pin_exists = function(...) TRUE,
    .package = "pins"
  )
  local_mocked_bindings(
    connect_content_find = function(board, name) {
      list(guid = "g", title = stored_title)
    }
  )

  rack_append(
    new_rack_id_pins_connect("user_a", "board-x"),
    board,
    blockr_test_session
  )

  expect_equal(
    rack_name(new_rack_id_pins_connect("user_a", "board-x"), board),
    "My Board"
  )
})

test_that("rack_create on Connect scopes the write to the caller's account", {

  versions <- data.frame(
    version = "20200101T000000Z-aaaaa",
    created = as.POSIXct("2020-01-01", tz = "UTC"),
    hash = "abc123",
    stringsAsFactors = FALSE
  )

  upload_target <- function(account) {

    board <- mock_board_connect(account = account)
    uploaded_name <- NULL

    local_mocked_bindings(
      pin_upload = function(board, paths, name, ...) {
        uploaded_name <<- name
        invisible()
      },
      pin_versions = function(...) versions,
      pin_exists = function(...) FALSE,
      .package = "pins"
    )
    local_mocked_bindings(
      connect_content_find = function(board, name) list(guid = "g"),
      connect_api = function(...) list()
    )

    rack_create(board, blockr_test_session, id = "shared_board",
                name = "shared_board")
    uploaded_name
  }

  expect_equal(upload_target("user_a"), "user_a/shared_board")
  expect_equal(upload_target("user_b"), "user_b/shared_board")
})

test_that("rack_rename on Connect PATCHes the content title", {

  board <- mock_board_connect(account = "user_a")

  patched <- NULL

  local_mocked_bindings(
    connect_content_find = function(board, name) list(guid = "the-guid"),
    connect_api = function(board, route, ..., body = NULL, query = NULL,
                           env = parent.frame()) {
      patched <<- list(route = glue::glue(route, .envir = env), body = body)
      list()
    }
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  res <- rack_rename(id, board, "Brand New Title")

  expect_s3_class(res, "rack_id_pins_connect")
  expect_equal(res$id, "my_board")
  expect_match(patched$route, "^PATCH /content/the-guid$")
  expect_equal(patched$body$title, "Brand New Title")
})

test_that("rack_name on Connect reads the content title", {

  board <- mock_board_connect(account = "user_a")

  local_mocked_bindings(
    connect_content_find = function(board, name) list(title = "Stored Title")
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  expect_equal(rack_name(id, board), "Stored Title")
})

test_that("rack_name on Connect falls back to the slug when title is blank", {

  board <- mock_board_connect(account = "user_a")

  local_mocked_bindings(
    connect_content_find = function(board, name) list(title = "")
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  expect_equal(rack_name(id, board), "my_board")
})

# Connect: rack_delete / rack_purge -----------------------------------------

test_that("rack_delete on Connect deletes latest version when none specified", {

  board <- mock_board_connect()

  record_versions <- function() {
    qualified <- paste0(board_a$account, "/blockr-fixture-board")
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-board", name = "blockr-fixture-board"
    )
    modified <- blockr_test_session
    modified$blocks$c <- list(type = "plot_block")
    rack_append(
      new_rack_id_pins_connect(board_a$account, "blockr-fixture-board"),
      board_a, modified
    )
    pins::pin_versions(board_a, qualified)
  }
  versions <- connect_fixture(
    "pin_versions_tagged",
    record_versions,
    pin_cleanup(board_a, "blockr-fixture-board")
  )

  deleted_name <- NULL
  deleted_version <- NULL

  local_mocked_bindings(
    pin_versions = function(...) versions,
    pin_version_delete = function(board, name, version) {
      deleted_name <<- name
      deleted_version <<- version
      invisible()
    },
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  result <- rack_delete(id, board)

  expect_true(result)
  expect_equal(deleted_name, "user_a/my_board")
  expect_equal(deleted_version, versions$version[1L])
})

test_that("rack_delete on Connect deletes specific version directly", {

  board <- mock_board_connect()

  versions_called <- FALSE
  deleted_name <- NULL
  deleted_version <- NULL

  local_mocked_bindings(
    pin_versions = function(...) {
      versions_called <<- TRUE
      stop("should not be called")
    },
    pin_version_delete = function(board, name, version) {
      deleted_name <<- name
      deleted_version <<- version
      invisible()
    },
    .package = "pins"
  )

  target_ver <- "20240101T000000Z-abc"
  id <- new_rack_id_pins_connect("user_a", "my_board", version = target_ver)
  result <- rack_delete(id, board)

  expect_true(result)
  expect_equal(deleted_name, "user_a/my_board")
  expect_equal(deleted_version, target_ver)
  expect_false(versions_called)
})

test_that("rack_delete on Connect errors for missing pin", {

  board <- mock_board_connect()

  record_error <- function() {
    nonexistent <- paste0(board_a$account, "/nonexistent-pin")
    tryCatch(
      pins::pin_versions(board_a, nonexistent),
      error = function(e) list(message = conditionMessage(e))
    )
  }
  versions_err <- connect_fixture("pin_versions_error", record_error)

  local_mocked_bindings(
    pin_versions = function(...) stop(versions_err$message),
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "nonexistent")

  suppressWarnings(
    expect_error(rack_delete(id, board), class = "rack_delete_no_versions")
  )
})

test_that("rack_purge on Connect deletes entire pin", {

  board <- mock_board_connect()

  deleted_name <- NULL

  local_mocked_bindings(
    pin_delete = function(board, name) {
      deleted_name <<- name
      invisible()
    },
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  result <- rack_purge(id, board)

  expect_true(result)
  expect_equal(deleted_name, "user_a/my_board")
})

# rack_exists on Connect ----------------------------------------------------

test_that("rack_exists on Connect queries the qualified slug", {

  board <- mock_board_connect(account = "user_a")

  queried <- NULL

  local_mocked_bindings(
    pin_exists = function(board, name) {
      queried <<- name
      TRUE
    },
    .package = "pins"
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  expect_true(rack_exists(id, board))
  expect_equal(queried, "user_a/my_board")
})

# rack_capabilities --------------------------------------------------------

test_that("rack_capabilities on local board returns expected list", {

  backend <- pins::board_temp()
  caps <- rack_capabilities(backend)

  expect_type(caps, "list")
  expect_true(caps$versioning)
  expect_true(caps$tags)
  expect_true(caps$metadata)
  expect_false(caps$sharing)
  expect_false(caps$visibility)
  expect_false(caps$user_discovery)
})

test_that("rack_capabilities on Connect board returns expected list", {

  board <- mock_board_connect()
  caps <- rack_capabilities(board)

  expect_type(caps, "list")
  expect_true(caps$versioning)
  expect_true(caps$tags)
  expect_true(caps$metadata)
  expect_true(caps$sharing)
  expect_true(caps$visibility)
  expect_true(caps$user_discovery)
})

# rack_tags ----------------------------------------------------------------

test_that("rack_tags strips session markers", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "tag-read", name = "Tag")

  tags <- rack_tags(new_rack_id_pins("tag-read"), backend)

  expect_false("blockr-session" %in% tags)
  expect_equal(tags, character(0))
})

test_that("rack_set_tags writes tags and preserves session marker", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "tag-write", name = "Tag")
  Sys.sleep(1.1)
  id <- new_rack_id_pins("tag-write")

  rack_set_tags(id, backend, tags = c("analysis", "production"))

  meta <- pins::pin_meta(backend, "tag-write")
  expect_true("blockr-session" %in% meta$tags)
  expect_true("analysis" %in% meta$tags)
  expect_true("production" %in% meta$tags)
})

test_that("rack_set_tags preserves the display name", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "tag-keep-name",
              name = "Keep Me")
  Sys.sleep(1.1)
  rack_set_tags(new_rack_id_pins("tag-keep-name"), backend, tags = "analysis")

  expect_equal(rack_name(new_rack_id_pins("tag-keep-name"), backend), "Keep Me")
})

test_that("rack_tags round-trip strips session marker from written tags", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "tag-roundtrip",
              name = "Tag")
  Sys.sleep(1.1)
  id <- new_rack_id_pins("tag-roundtrip")

  rack_set_tags(id, backend, tags = c("analysis", "production"))

  tags <- rack_tags(id, backend)

  expect_true("analysis" %in% tags)
  expect_true("production" %in% tags)
  expect_false("blockr-session" %in% tags)
})

# rack_acl -----------------------------------------------------------------

test_that("rack_acl on local pins returns public", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "acl-test", name = "ACL")

  acl <- rack_acl(new_rack_id_pins("acl-test"), backend)
  expect_equal(acl, "public")
})

# Unsupported operations ---------------------------------------------------

test_that("rack_set_acl on pins errors with rack_not_supported", {

  backend <- pins::board_temp()
  id <- new_rack_id_pins("test")

  expect_error(
    rack_set_acl(id, backend, "public"),
    class = "rack_not_supported"
  )
})

test_that("rack_share on pins errors with rack_not_supported", {

  backend <- pins::board_temp()
  id <- new_rack_id_pins("test")

  expect_error(
    rack_share(id, backend, "user1"),
    class = "rack_not_supported"
  )
})

test_that("rack_unshare on pins errors with rack_not_supported", {

  backend <- pins::board_temp()
  id <- new_rack_id_pins("test")

  expect_error(
    rack_unshare(id, backend, "user1"),
    class = "rack_not_supported"
  )
})

test_that("rack_shares on pins errors with rack_not_supported", {

  backend <- pins::board_temp()
  id <- new_rack_id_pins("test")

  expect_error(
    rack_shares(id, backend),
    class = "rack_not_supported"
  )
})

test_that("rack_find_users on pins errors with rack_not_supported", {

  backend <- pins::board_temp()

  expect_error(
    rack_find_users(backend, "alice"),
    class = "rack_not_supported"
  )
})

# rack_list tag filtering --------------------------------------------------

test_that("rack_list filters by user tags", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "board-a", name = "A")
  rack_create(backend, list(blocks = list()), id = "board-b", name = "B")
  Sys.sleep(1.1)

  rack_set_tags(
    new_rack_id_pins("board-b"), backend,
    tags = "production"
  )

  all_boards <- rack_list(backend)
  expect_length(all_boards, 2L)

  filtered <- rack_list(backend, tags = "production")
  expect_length(filtered, 1L)
  expect_equal(filtered[[1L]]$id, "board-b")
})

test_that("rack_list with no matching tags returns empty list", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list()), id = "board-no-match",
              name = "NM")

  result <- rack_list(backend, tags = "nonexistent")
  expect_length(result, 0L)
})

# Tag round-trip -----------------------------------------------------------

test_that("tag round-trip: create, tag, filter, load", {

  backend <- pins::board_temp(versioned = TRUE)

  rack_create(backend, list(blocks = list(a = 1)), id = "roundtrip",
              name = "RT")
  Sys.sleep(1.1)
  rack_set_tags(
    new_rack_id_pins("roundtrip"), backend,
    tags = "analysis"
  )

  filtered <- rack_list(backend, tags = "analysis")
  expect_length(filtered, 1L)

  result <- rack_load(new_rack_id_pins(filtered[[1L]]$id), backend)
  expect_equal(result$blocks$a, 1L)
})

# Connect: rack_acl -------------------------------------------------------

test_that("rack_acl on Connect returns access_type from API", {

  board <- mock_board_connect()

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-acl", name = "blockr-fixture-acl"
    )
    qualified <- paste0(board_a$account, "/blockr-fixture-acl")
    content <- connect_api(
      board_a, "GET /content", query = list(name = "blockr-fixture-acl")
    )
    content[[1L]]
  }
  content <- connect_fixture(
    "content_find",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-acl")
  )

  local_mocked_bindings(
    connect_content_find = function(board, name) content
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  acl <- rack_acl(id, board)
  expect_type(acl, "character")
})

test_that("rack_set_acl on Connect calls API with access_type", {

  board <- mock_board_connect()
  id <- new_rack_id_pins_connect("user_a", "my_board")

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-sharing", name = "blockr-fixture-sharing"
    )
    connect_api(
      board_a, "GET /content",
      query = list(name = "blockr-fixture-sharing")
    )[[1L]]
  }
  content <- connect_fixture(
    "content_for_sharing",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-sharing")
  )

  patched_body <- NULL

  local_mocked_bindings(
    connect_content_find = function(board, name) content,
    connect_api = function(board, route, ..., body = NULL, query = NULL,
                           env = parent.frame()) {
      patched_body <<- body
      list()
    }
  )

  rack_set_acl(id, board, "all")
  expect_equal(patched_body$access_type, "all")
})

# Connect: rack_share / rack_unshare / rack_shares -------------------------

test_that("rack_shares on Connect returns permissions from API", {

  board <- mock_board_connect()

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-sharing", name = "blockr-fixture-sharing"
    )
    content <- connect_api(
      board_a, "GET /content", query = list(name = "blockr-fixture-sharing")
    )
    content[[1L]]
  }
  content <- connect_fixture(
    "content_for_sharing",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-sharing")
  )

  record_perms <- function() {
    me_b <- connect_api(board_b, "GET /user")
    connect_api(
      board_a, "POST /content/{content$guid}/permissions",
      body = list(
        principal_guid = me_b$guid,
        principal_type = "user",
        role = "viewer"
      )
    )
    connect_api(board_a, "GET /content/{content$guid}/permissions")
  }
  perms <- connect_fixture("content_permissions", record_perms)

  local_mocked_bindings(
    connect_content_find = function(board, name) content,
    connect_api = function(board, route, ...) perms
  )

  id <- new_rack_id_pins_connect("user_a", "my_board")
  result <- rack_shares(id, board)
  expect_type(result, "list")
  expect_length(result, 1L)
  expect_equal(result[[1L]]$principal_type, "user")
  expect_equal(result[[1L]]$role, "viewer")
})

test_that("rack_share on Connect posts permission", {

  board <- mock_board_connect()
  id <- new_rack_id_pins_connect("user_a", "my_board")

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-sharing", name = "blockr-fixture-sharing"
    )
    connect_api(
      board_a, "GET /content",
      query = list(name = "blockr-fixture-sharing")
    )[[1L]]
  }
  content <- connect_fixture(
    "content_for_sharing",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-sharing")
  )

  posted_body <- NULL

  local_mocked_bindings(
    connect_content_find = function(board, name) content,
    connect_api = function(board, route, ..., body = NULL, query = NULL,
                           env = parent.frame()) {
      posted_body <<- body
      list()
    }
  )

  rack_share(id, board, "user-guid-456")
  expect_equal(posted_body$principal_guid, "user-guid-456")
  expect_equal(posted_body$principal_type, "user")
  expect_equal(posted_body$role, "viewer")
})

test_that("rack_unshare on Connect deletes permission", {

  board <- mock_board_connect()
  id <- new_rack_id_pins_connect("user_a", "my_board")

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-sharing", name = "blockr-fixture-sharing"
    )
    connect_api(
      board_a, "GET /content",
      query = list(name = "blockr-fixture-sharing")
    )[[1L]]
  }
  content <- connect_fixture(
    "content_for_sharing",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-sharing")
  )

  record_perms <- function() {
    me_b <- connect_api(board_b, "GET /user")
    connect_api(
      board_a, "POST /content/{content$guid}/permissions",
      body = list(
        principal_guid = me_b$guid,
        principal_type = "user",
        role = "viewer"
      )
    )
    connect_api(board_a, "GET /content/{content$guid}/permissions")
  }
  perms <- connect_fixture("content_permissions", record_perms)

  deleted_route <- NULL

  local_mocked_bindings(
    connect_content_find = function(board, name) content,
    connect_api = function(board, route, ..., body = NULL, query = NULL,
                           env = parent.frame()) {
      resolved <- glue::glue(route, .envir = env)
      if (grepl("^GET", resolved)) return(perms)
      deleted_route <<- resolved
      list()
    }
  )

  target <- perms[[1L]]$principal_guid
  rack_unshare(id, board, target)

  expected <- paste0(
    "DELETE /content/", content$guid,
    "/permissions/", perms[[1L]]$id
  )
  expect_equal(deleted_route, expected)
})

test_that("rack_unshare on Connect errors for unknown principal", {

  board <- mock_board_connect()
  id <- new_rack_id_pins_connect("user_a", "my_board")

  record_content <- function() {
    rack_create(
      board_a, blockr_test_session,
      id = "blockr-fixture-sharing", name = "blockr-fixture-sharing"
    )
    connect_api(
      board_a, "GET /content",
      query = list(name = "blockr-fixture-sharing")
    )[[1L]]
  }
  content <- connect_fixture(
    "content_for_sharing",
    record_content,
    pin_cleanup(board_a, "blockr-fixture-sharing")
  )

  record_perms <- function() {
    me_b <- connect_api(board_b, "GET /user")
    connect_api(
      board_a, "POST /content/{content$guid}/permissions",
      body = list(
        principal_guid = me_b$guid,
        principal_type = "user",
        role = "viewer"
      )
    )
    connect_api(board_a, "GET /content/{content$guid}/permissions")
  }
  perms <- connect_fixture("content_permissions", record_perms)

  local_mocked_bindings(
    connect_content_find = function(board, name) content,
    connect_api = function(board, route, ...) perms
  )

  expect_error(
    rack_unshare(id, board, "nonexistent"),
    class = "rack_permission_not_found"
  )
})

# Connect: rack_find_users ------------------------------------------------

test_that("rack_find_users on Connect returns users from API", {

  board <- mock_board_connect()

  record_users <- function() {
    connect_api(
      board_a, "GET /users",
      query = list(prefix = board_a$account)
    )
  }
  user_response <- connect_fixture("user_search", record_users)

  local_mocked_bindings(
    connect_api = function(board, route, ...) user_response
  )

  users <- rack_find_users(board, "test")
  expect_type(users, "list")
  expect_length(users, 1L)
  expect_equal(users[[1L]]$username, "user_a")
  expect_equal(users[[1L]]$first_name, "Alice")
})

test_that("rack_find_users pages through every result", {

  board <- mock_board_connect()

  pages <- list(
    list(
      results = list(
        list(username = "user_1"),
        list(username = "user_2")
      ),
      current_page = 1L,
      total = 3L
    ),
    list(
      results = list(
        list(username = "user_3")
      ),
      current_page = 2L,
      total = 3L
    )
  )

  requested <- integer()

  local_mocked_bindings(
    connect_api = function(board, route, ..., query = NULL) {
      page <- coal(query$page_number, 1L, fail_all = FALSE)
      requested <<- c(requested, page)
      pages[[page]]
    }
  )

  users <- rack_find_users(board, "user")

  expect_equal(chr_xtr(users, "username"), c("user_1", "user_2", "user_3"))
  expect_equal(requested, c(1L, 2L))
})

# saved_by / created_by -----------------------------------------------------

signed_in <- function(user) {
  session <- shiny::MockShinySession$new()
  session$user <- user
  session
}

test_that("a save records who saved it and who created the workflow", {

  backend <- pins::board_temp(versioned = TRUE)
  id <- new_rack_id_pins("owned")

  shiny::withReactiveDomain(signed_in("ann"), {
    rack_create(backend, list(blocks = list(a = 1)), id = "owned", name = "O")
  })
  Sys.sleep(1.1)
  shiny::withReactiveDomain(signed_in("bob"), {
    rack_append(id, backend, list(blocks = list(a = 2)))
  })

  meta <- pins::pin_meta(backend, "owned")$user
  expect_identical(meta$saved_by, "bob")
  expect_identical(meta$created_by, "ann")

  record <- rack_list(backend)[[1L]]
  expect_identical(record$owner, "ann")
  expect_identical(record$saved_by, "bob")

  versions <- rack_info(id, backend)
  expect_identical(version_saved_by(id, backend, versions), c("bob", "ann"))
})

test_that("without a signed-in user nothing is recorded", {

  backend <- pins::board_temp(versioned = TRUE)
  id <- new_rack_id_pins("anon")

  rack_create(backend, list(blocks = list(a = 1)), id = "anon", name = "A")

  meta <- pins::pin_meta(backend, "anon")$user
  expect_null(meta$saved_by)
  expect_null(meta$created_by)
  expect_null(rack_list(backend)[[1L]]$owner)
  expect_identical(
    version_saved_by(id, backend, rack_info(id, backend)),
    NA_character_
  )
})

test_that("saving a workflow from before the record does not make an owner", {

  backend <- pins::board_temp(versioned = TRUE)
  id <- new_rack_id_pins("legacy")

  rack_create(backend, list(blocks = list(a = 1)), id = "legacy", name = "L")
  Sys.sleep(1.1)
  shiny::withReactiveDomain(signed_in("bob"), {
    rack_append(id, backend, list(blocks = list(a = 2)))
  })

  meta <- pins::pin_meta(backend, "legacy")$user
  expect_identical(meta$saved_by, "bob")
  expect_null(meta$created_by)
})
