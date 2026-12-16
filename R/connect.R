# Constructor --------------------------------------------------------------

new_rack_id_pins_connect <- function(user, id, version = NULL) {

  if (!is_string(user) || !nzchar(user)) {
    blockr_abort(
      "rack_id_pins_connect user must be a non-empty string.",
      class = "rack_id_pins_connect_invalid_user"
    )
  }

  if (not_null(version) && (!is_string(version) || !nzchar(version))) {
    blockr_abort(
      "rack_id_pins_connect version must be a non-empty string.",
      class = "rack_id_pins_connect_invalid_version"
    )
  }

  new_rack_id(
    id,
    version = version,
    user = user,
    class = c("rack_id_pins_connect", "rack_id_pins")
  )
}

#' @export
as_rack_id.pins_board_connect <- function(x, backend, ...) {

  user <- if (not_null(x$user) && nzchar(x$user)) x$user else backend$account

  new_rack_id_pins_connect(user, input_id(x), input_version(x))
}

# pin_name / format ---------------------------------------------------------

#' @export
pin_name.rack_id_pins_connect <- function(id, ...) {
  paste0(id$user, "/", id$id)
}

#' @export
format.rack_id_pins_connect <- function(x, ...) {
  v <- if (not_null(x$version)) paste0("@", x$version) else ""
  paste0("<rack_id_pins_connect: ", x$user, "/", x$id, v, ">")
}

# rack_name / rack_rename ---------------------------------------------------

#' @export
rack_name.rack_id_pins_connect <- function(id, backend, ...) {

  content <- tryCatch(
    connect_content_find(backend, id$id),
    error = function(e) NULL
  )

  if (is.null(content) || is.null(content$title) || !nzchar(content$title)) {
    return(id$id)
  }

  content$title
}

#' @export
rack_rename.rack_id_pins_connect <- function(id, backend, name, ...) {

  content <- connect_content_find(backend, id$id) # nolint: object_usage.

  connect_api(
    backend, "PATCH /content/{content$guid}",
    body = list(title = name)
  )

  new_rack_id_pins_connect(
    coal(id$user, backend$account, fail_all = FALSE),
    id$id,
    version = id$version
  )
}

# rack_list -----------------------------------------------------------------

#' @export
rack_list.pins_board_connect <- function(backend, tags = NULL, ...) {

  spec <- connect_tag_spec()

  if (not_null(spec)) {
    return(connect_list_by_tag(backend, spec))
  }

  connect_list_all_pins(backend)
}

# Search resolves the tag from the configured name or Category/Name path itself
# and carries owners inline, so a tagged listing costs one paged request.
# GET /tags/{id}/content instead needs the id resolved first and ignores
# include=owner, leaving a GET /users call per owner. The quotes matter: an
# unquoted space would end the filter value and start a search term, silently
# matching nothing.
connect_list_by_tag <- function(backend, spec) {

  items <- tryCatch(
    connect_api_paged(
      backend, "GET /search/content",
      query = list(q = paste0("tag:\"", spec, "\""), include = "owner")
    ),
    error = function(e) NULL
  )

  connect_pin_records(backend, items)
}

# Without a configured tag the listing shows every pin and defers the blockr
# membership check to load time. Whether an item is a pin is already in the
# bulk response, so no pin is inspected -- a non-blockr pin is filtered out
# only when someone tries to open it. `include=owner` carries each owner's
# username along, so the whole listing costs one request whatever the pin count.
connect_list_all_pins <- function(backend) {

  items <- tryCatch(
    connect_api(backend, "GET /content", query = list(include = "owner")),
    error = function(e) NULL
  )

  connect_pin_records(backend, items)
}

connect_pin_records <- function(backend, items) {

  records <- list()

  for (item in items) {

    if (!identical(item$content_category, "pin")) {
      next
    }

    records[[length(records) + 1L]] <- new_rack_record(
      id = item$name,
      name = connect_item_title(item),
      user = connect_item_owner(backend, item),
      saved = connect_item_saved(item),
      owner = connect_item_owner(backend, item)
    )
  }

  connect_sort_records(records)
}

connect_sort_records <- function(records) {

  if (length(records) < 2L) {
    return(records)
  }

  key <- dbl_ply(
    records,
    function(r) if (is.null(r$saved)) NA_real_ else as.numeric(r$saved)
  )

  records[order(key, decreasing = TRUE, na.last = TRUE)]
}

connect_item_title <- function(item) {
  if (not_null(item$title) && nzchar(item$title)) item$title else item$name
}

connect_item_saved <- function(item) {

  stamp <- item$last_deployed_time

  if (is.null(stamp) || !nzchar(stamp)) {
    return(NULL)
  }

  connect_parse_time(stamp)
}

# `[[` rather than `$`: an item carrying only owner_guid would partial-match
# that guid as `$owner`.
connect_item_owner <- function(backend, item) {

  name <- item[["owner"]][["username"]]

  if (not_null(name) && nzchar(name)) {
    return(name)
  }

  connect_owner_cache$lookup(backend, item$owner_guid)
}

# Fallback for an item that arrives carrying a guid but no owner, the field
# being nullable. A pin's owner is intrinsic to the content and identical for
# every viewer, so the guid -> username resolution memoizes process-wide, keyed
# by server and owner guid: an owner is resolved once however many of their
# pins are listed.
connect_owner_cache <- local({

  owners <- list()

  reset <- function() {
    owners <<- list()
  }

  lookup <- function(backend, guid) {

    if (is.null(guid) || !nzchar(guid)) {
      return(backend$account)
    }

    key <- paste(backend$url, guid, sep = "\r")

    if (is.null(owners[[key]])) {
      owners[[key]] <<- list(user = connect_owner_name(backend, guid))
    }

    owners[[key]]$user
  }

  list(lookup = lookup, reset = reset)
})

connect_owner_name <- function(backend, guid) {

  name <- tryCatch(
    connect_api(backend, "GET /users/{guid}")$username,
    error = function(e) NULL
  )

  coal(name, backend$account, fail_all = FALSE)
}

# Connect native tags -------------------------------------------------------

connect_tag_spec <- function() {

  spec <- blockr_option("session_connect_tag", NULL)

  if (is.null(spec) || !is_string(spec) || !nzchar(spec)) {
    return(NULL)
  }

  spec
}

# Applying a tag on upload needs its id, which only the tag listing carries.
connect_tag_id <- function(backend) {

  spec <- connect_tag_spec()

  if (is.null(spec)) {
    return(NULL)
  }

  connect_resolve_tag(backend, spec)
}

connect_resolve_tag <- function(backend, spec) {

  tags <- tryCatch(
    connect_api(backend, "GET /tags"),
    error = function(e) NULL
  )

  if (!length(tags)) {
    return(NULL)
  }

  parts <- strsplit(spec, "/", fixed = TRUE)[[1L]]
  parts <- parts[nzchar(parts)]

  if (!length(parts)) {
    return(NULL)
  }

  if (length(parts) > 1L) {
    return(connect_walk_tag_path(tags, parts))
  }

  hits <- Filter(function(t) identical(t$name, parts[[1L]]), tags)

  if (!length(hits)) {
    return(NULL)
  }

  if (length(hits) > 1L) {
    blockr_warn(
      "Connect tag {parts[[1L]]} matches multiple tags; ",
      "qualify it as \"Category/Name\".",
      class = "connect_tag_ambiguous"
    )
  }

  hits[[1L]]$id
}

connect_walk_tag_path <- function(tags, parts) {

  parent <- NULL

  for (part in parts) {

    hit <- Find(
      function(t) identical(t$name, part) && identical(t$parent_id, parent),
      tags
    )

    if (is.null(hit)) {
      return(NULL)
    }

    parent <- hit$id
  }

  parent
}

connect_add_tag <- function(backend, guid, tag_id) {
  connect_api(
    backend, "POST /content/{guid}/tags",
    body = list(tag_id = tag_id)
  )
}

connect_apply_tag <- function(backend, slug) {

  tag_id <- connect_tag_id(backend)

  if (is.null(tag_id)) {
    return(invisible())
  }

  tryCatch(
    connect_add_tag(backend, connect_content_find(backend, slug)$guid, tag_id),
    error = function(e) {
      blockr_warn(
        "Could not apply Connect tag to {slug}: {conditionMessage(e)}",
        class = "connect_tag_apply_failed"
      )
    }
  )

  invisible()
}

# rack_info -----------------------------------------------------------------

#' @export
rack_info.rack_id_pins_connect <- function(id, backend, ...) {

  versions <- version_table(id, backend)

  if (is.null(versions)) {
    return(empty_version_info())
  }

  data.frame(
    version = versions$version,
    created = versions$created,
    ref = paste0("v", versions$version),
    stringsAsFactors = FALSE
  )
}

# rack_upload ---------------------------------------------------------------

#' @export
rack_upload.pins_board_connect <- function(backend, path, id, name = NULL,
                                           content_hash = NULL,
                                           versioned = TRUE, ...) {

  slug <- id$id
  qualified <- paste0(backend$account, "/", slug)

  # pins defaults a missing title to boilerplate and PATCHes the content title
  # on every write, so an append with no title silently resets it. Pass the
  # intended title through -- the new name on create, the current stored title
  # on append -- so pins re-asserts the right one instead of the boilerplate.
  title <- if (not_null(name)) name else rack_name(id, backend)

  metadata <- list(format = "v1")

  if (not_null(content_hash)) {
    metadata[["content_hash"]] <- content_hash
  }

  if (not_null(session_user())) {
    # An unreadable latest version is not a new workflow: no created_by then.
    stored <- tryCatch(pin_stored_meta(backend, id), error = function(e) list())
    metadata <- c(metadata, pin_user_meta(stored))
  }

  log_debug("Connect pin upload target {qualified}")

  pins::pin_upload(
    backend,
    path,
    qualified,
    title = title,
    versioned = versioned,
    metadata = metadata,
    tags = blockr_session_tags()
  )

  connect_apply_tag(backend, slug)

  base <- new_rack_id_pins_connect(backend$account, slug)

  new_rack_id_pins_connect(
    user = backend$account,
    id = slug,
    version = latest_version(base, backend)
  )
}

# rack_capabilities --------------------------------------------------------

#' @export
rack_capabilities.pins_board_connect <- function(backend, ...) {

  session <- get_session()
  has_api <- is.null(session) ||
    !is.null(session$request$HTTP_POSIT_CONNECT_USER_SESSION_TOKEN)

  list(
    versioning = TRUE,
    tags = TRUE,
    metadata = TRUE,
    sharing = has_api,
    visibility = has_api,
    user_discovery = has_api
  )
}

# rack_acl -----------------------------------------------------------------

#' @export
rack_acl.rack_id_pins_connect <- function(id, backend, ...) {
  content <- connect_content_find(backend, id$id)
  content$access_type
}

#' @export
rack_set_acl.rack_id_pins_connect <- function(id, backend, acl_type, ...) {
  content <- connect_content_find(backend, id$id) # nolint: object_usage.
  connect_api(
    backend, "PATCH /content/{content$guid}",
    body = list(access_type = acl_type)
  )
  invisible(id)
}

# rack_share ---------------------------------------------------------------

#' @export
rack_share.rack_id_pins_connect <- function(id, backend, with_sub, ...) {
  content <- connect_content_find(backend, id$id) # nolint: object_usage.
  connect_api(
    backend, "POST /content/{content$guid}/permissions",
    body = list(
      principal_guid = with_sub,
      principal_type = "user",
      role = "viewer"
    )
  )
  invisible(id)
}

#' @export
rack_unshare.rack_id_pins_connect <- function(id, backend, with_sub, ...) {
  content <- connect_content_find(backend, id$id) # nolint: object_usage.
  perms <- connect_api(backend, "GET /content/{content$guid}/permissions")

  match <- Filter(function(p) p$principal_guid == with_sub, perms)

  if (length(match) == 0L) {
    blockr_abort(
      "No permission found for principal {with_sub}.",
      class = "rack_permission_not_found"
    )
  }

  connect_api(
    backend,
    "DELETE /content/{content$guid}/permissions/{match[[1L]]$id}"
  )
  invisible(id)
}

#' @export
rack_shares.rack_id_pins_connect <- function(id, backend, ...) {

  content <- connect_content_find(backend, id$id) # nolint: object_usage.
  perms <- connect_api(backend, "GET /content/{content$guid}/permissions")

  lapply(perms, function(p) {
    guid <- p$principal_guid # nolint: object_usage.
    user <- tryCatch(
      connect_api(backend, "GET /users/{guid}"),
      error = function(e) NULL
    )

    p$display_name <- if (not_null(user)) {
      name <- paste(coal(user$first_name, ""), coal(user$last_name, ""))
      if (nzchar(trimws(name))) trimws(name) else coal(user$username, guid)
    } else {
      guid
    }

    p
  })
}

# rack_find_users ----------------------------------------------------------

#' @export
rack_find_users.pins_board_connect <- function(backend, query, ...) {
  connect_api_paged(backend, "GET /users", query = list(prefix = query))
}

# Connect API helpers (internal) -------------------------------------------

connect_api <- function(board, route, ..., body = NULL, query = NULL,
                        env = parent.frame()) {

  url <- paste0(board$url, "/__api__/v1")

  req <- httr2::request(url)
  req <- httr2::req_template(req, glue::glue(route, .envir = env))
  req <- httr2::req_headers(req, Authorization = paste("Key", board$auth))

  if (length(query)) {
    req <- do.call(httr2::req_url_query, c(list(req), query))
  }

  if (is.list(body)) {
    req <- httr2::req_body_json(req, body)
  }

  req <- httr2::req_error(req,
    body = function(resp) httr2::resp_body_string(resp)
  )

  resp <- httr2::req_perform(req)

  # A write endpoint may answer 200 with an empty text/plain body, which
  # resp_body_json() rejects -- reporting a failure for a call that succeeded.
  if (!httr2::resp_has_body(resp)) {
    return(NULL)
  }

  httr2::resp_body_json(resp)
}

connect_api_paged <- function(board, route, query = NULL,
                              env = parent.frame()) {

  page_size <- 500L

  results <- list()
  page <- 1L

  repeat {

    resp <- connect_api(
      board, route,
      query = c(query, list(page_number = page, page_size = page_size)),
      env = env
    )

    batch <- resp$results

    if (!length(batch)) {
      break
    }

    results <- c(results, batch)

    total <- resp$total

    if (!is_number(total) || length(results) >= total) {
      break
    }

    page <- page + 1L
  }

  results
}

connect_content_find <- function(board, name) {

  results <- connect_api(board, "GET /content", query = list(name = name))

  if (length(results) == 0L) {
    blockr_abort(
      "No content found with name {name}.",
      class = "rack_content_not_found"
    )
  }

  results[[1L]]
}

connect_parse_time <- function(x) {
  as.POSIXct(x, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")
}
