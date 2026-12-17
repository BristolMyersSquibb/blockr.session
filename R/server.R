#' @param board Reactive values object containing board state
#' @param ... Extra arguments (may include dock object)
#'
#' @rdname manage_project
#' @export
manage_project_server <- function(id, board, ...) {

  dot_args <- list(...)

  moduleServer(
    id,
    function(input, output, session) {

      backend <- get_session_backend(session)

      refresh_trigger <- reactiveVal(0)
      save_status <- reactiveVal("Not saved")
      pending_save_mode <- reactiveVal(NULL)
      save_event <- reactiveVal(0)

      serialize_now <- function(id = board$board_id) {
        do.call(
          serialize_board,
          c(
            list(board$board, board$blocks, id),
            dot_args,
            list(session = session)
          )
        )
      }

      prev_query <- reactiveVal(NULL)

      current_query <- reactive(
        coal(prev_query(), session$clientData$url_search, "")
      )

      current_id <- reactive({

        query <- parseQueryString(current_query())

        qid <- coal(query$id, query$board_name, fail_all = FALSE)

        if (is.null(qid) || !nzchar(qid)) {
          return(NULL)
        }

        as_rack_id(
          list(id = qid, user = query$user),
          backend
        )
      })

      current_rack_id <- reactive(
        coal(current_id()$id, board$board_id, fail_all = FALSE)
      )

      observeEvent(
        current_id(),
        {
          id <- current_id()

          if (is.null(id)) {
            save_status("Not saved")
            return()
          }

          # the backend's native name field is authoritative for a persisted
          # record, so seed the in-session board name from it on load (a rename
          # not followed by a content save would otherwise revert on reload).
          nm <- tryCatch(
            rack_name(id, backend),
            error = function(e) NULL
          )
          if (not_null(nm)) {
            tryCatch(
              set_board_option_value(
                "board_name", nm, board$board, session
              ),
              error = function(e) NULL
            )
          }

          info <- tryCatch(rack_info(id, backend), error = function(e) NULL)

          if (not_null(info) && nrow(info) > 0L) {
            save_status(format_time_ago(info$created[1L]))
          } else {
            save_status("Not saved")
          }
        },
        ignoreNULL = FALSE
      )

      observeEvent(
        input$save_btn,
        {
          # Save keys on the board's stable id: a loaded record (current_id),
          # else the board id. A first save of a not-yet-persisted board mints
          # the record, so it opens the id chooser (like naming an untitled
          # document); a save of an existing record appends a version silently.
          target <- coal(
            current_id(),
            as_rack_id(list(id = board$board_id), backend)
          )

          exists <- tryCatch(
            rack_exists(target, backend),
            error = cnd_to_notif(type = "error")
          )

          if (is.null(exists)) {
            return()
          }

          # Not the user's to change (rack_can_save()): keep a copy instead
          if (exists && !can_save_current(target, backend)) {
            pending_save_mode("fork")
            show_rack_id_modal(
              session,
              default = suggest_copy_id(current_rack_id(), backend)
            )
            return()
          }

          if (!exists) {
            pending_save_mode("create")
            show_rack_id_modal(
              session,
              default = coal(current_id()$id, board$board_id, fail_all = FALSE)
            )
            return()
          }

          data <- tryCatch(
            serialize_now(),
            error = cnd_to_notif(type = "error")
          )

          if (is.null(data)) {
            return()
          }

          if (!rack_content_changed(target, backend, data)) {
            notify("No changes to save", type = "message", session = session)
            return()
          }

          res <- tryCatch(
            rack_append(target, backend, data),
            error = cnd_to_notif(type = "error")
          )

          if (is.null(res)) {
            return()
          }

          notify(
            sprintf("Saved workflow %s", res$id),
            type = "message",
            glue = FALSE,
            session = session
          )
          save_status("Just now")
          refresh_trigger(refresh_trigger() + 1)
          save_event(save_event() + 1)

          saved <- as_rack_id(
            list(id = res$id, user = res$user),
            backend
          )
          new_url <- board_query_string(saved, backend, keep = current_query())
          prev_query(new_url)
          updateQueryString(new_url, mode = "replace", session = session)
        }
      )

      observeEvent(
        input$save_as_btn,
        {
          pending_save_mode("fork")
          show_rack_id_modal(
            session,
            default = suggest_copy_id(current_rack_id(), backend)
          )
        }
      )

      observeEvent(
        input$rack_id_confirm,
        {
          new_id <- trimws(coal(input$rack_id_input, ""))
          mode <- pending_save_mode()

          if (!nzchar(new_id)) {
            return()
          }

          data <- tryCatch(
            serialize_now(new_id),
            error = cnd_to_notif(type = "error")
          )

          if (is.null(data)) {
            return()
          }

          res <- tryCatch(
            rack_create(backend, data, id = new_id, name = new_id),
            error = cnd_to_notif(type = "error")
          )

          if (is.null(res)) {
            return()
          }

          removeModal(session)
          refresh_trigger(refresh_trigger() + 1)

          saved <- as_rack_id(
            list(id = res$id, user = res$user),
            backend
          )

          if (identical(mode, "fork")) {
            navigate_to_board(saved, backend, session)
            return()
          }

          save_status("Just now")
          save_event(save_event() + 1)
          new_url <- board_query_string(saved, backend, keep = current_query())
          prev_query(new_url)
          updateQueryString(new_url, mode = "replace", session = session)
          notify(
            sprintf("Saved workflow %s", res$id),
            type = "message",
            glue = FALSE,
            session = session
          )
        },
        ignoreInit = TRUE
      )

      observeEvent(
        input$new_btn,
        {
          updateQueryString(
            build_query_string(
              c(list(new = rand_names()), drop_session_query(current_query()))
            ),
            mode = "replace",
            session = session
          )
          session$reload()
        }
      )

      all_workflows <- reactive({
        refresh_trigger()
        tryCatch(rack_records(backend), error = function(e) list())
      })

      workflow_query <- debounce(
        reactive(coal(input$workflow_filter, "")),
        250
      )

      filtered_workflows <- reactive(
        search_workflows(all_workflows(), workflow_query())
      )

      workflow_batch <- 10L
      n_shown <- reactiveVal(workflow_batch)

      observeEvent(
        list(workflow_query(), refresh_trigger()),
        n_shown(workflow_batch)
      )

      observeEvent(
        input$workflow_load_more,
        {
          total <- length(filtered_workflows())
          n_shown(min(n_shown() + workflow_batch, total))
        }
      )

      output$workflow_count <- renderText(
        {
          total <- length(all_workflows())

          if (total == 0L) {
            return("")
          }

          if (nzchar(trimws(workflow_query()))) {
            paste0(length(filtered_workflows()), " / ", total)
          } else {
            as.character(total)
          }
        }
      )

      output$recent_workflows <- renderUI(
        {
          if (length(all_workflows()) == 0L) {
            return(
              tags$div(class = "blockr-workflow-empty", "No saved workflows")
            )
          }

          matches <- filtered_workflows()

          if (length(matches) == 0L) {
            return(
              tags$div(
                class = "blockr-workflow-noresults",
                "No workflows match your search"
              )
            )
          }

          shown <- matches[seq_len(min(n_shown(), length(matches)))]

          tagList(
            lapply(shown, workflow_item, backend, session$ns),
            if (length(matches) > length(shown)) {
              tags$div(
                class = "blockr-workflow-sentinel",
                `data-input-id` = session$ns("workflow_load_more"),
                tags$div(class = "blockr-workflow-spinner")
              )
            }
          )
        }
      )

      output$save_status <- renderText(
        save_status()
      )

      # The name button's label: the workflow's id once it has one. It gives
      # way on a narrow bar, and shows whole in a tooltip while it is cut.
      output$rack_id_area <- renderUI({

        name <- if (is.null(current_id())) {
          "Untitled workflow"
        } else {
          current_rack_id()
        }

        tags$span(
          class = "blockr-navbar-title",
          `data-blockr-tooltip` = name,
          `data-blockr-tooltip-overflow` = NA,
          name
        )
      })

      # The save menu's rows: Save always, Save as and Download once there
      # is a record to fork from or download
      output$save_items <- renderUI(
        save_items(
          session$ns,
          saved = not_null(current_id()),
          can_save = can_save_current(current_id(), backend)
        )
      )

      # Download the saved workflow as a file, as the backend stores it
      output$download_current <- downloadHandler(
        filename = function() paste0(current_rack_id(), ".json"),
        content = function(file) {
          id <- current_id()
          req(id)
          sel <- list(list(id = id$id, name = id$id, user = coal(id$user, "")))
          tryCatch(
            file.copy(prepare_download(sel, backend), file),
            error = function(e) {
              notify(
                paste("Download failed:", conditionMessage(e)),
                type = "error",
                glue = FALSE,
                session = session
              )
            }
          )
        }
      )

      # Rendered while the menu is closed: Ctrl+S clicks the Save row, and
      # Download's link needs its href
      outputOptions(output, "save_items", suspendWhenHidden = FALSE)
      outputOptions(output, "download_current", suspendWhenHidden = FALSE)


      output$new_controls <- renderUI(
        new_controls(
          session$ns,
          build_query_string(
            c(list(new = rand_names()), drop_session_query(current_query()))
          )
        )
      )

      observeEvent(
        input$load_workflow,
        navigate_to_board(
          as_rack_id(input$load_workflow, backend),
          backend,
          session
        )
      )

      # MANAGE WORKFLOWS modal: a server-side window of the filtered list, with
      # selection tracked server-side so select-all and delete act over the
      # whole filtered set rather than the loaded rows.

      modal_query <- debounce(
        reactive(coal(input$modal_workflow_filter, "")),
        250
      )

      modal_filtered <- reactive(
        search_workflows(all_workflows(), modal_query())
      )

      modal_n_shown <- reactiveVal(workflow_batch)
      modal_selection <- reactiveVal(character())
      modal_open <- reactiveVal(FALSE)
      modal_expanded <- reactiveVal(character())
      modal_focus <- reactiveVal(NULL)

      # Version history for the expanded rows. Recomputes only when the expanded
      # set or the backend contents change -- not on scroll or filter -- so the
      # windowed table renders sub-rows without a backend hit per render.
      expanded_versions <- reactive({

        refresh_trigger()

        recs <- modal_selected_records(modal_expanded(), all_workflows())

        set_names(lapply(recs, record_versions, backend), chr_xtr(recs, "id"))
      })

      observeEvent(
        input$view_all_workflows,
        {
          if (length(all_workflows()) == 0L) {
            notify("No saved workflows", type = "message")
            return()
          }

          modal_n_shown(workflow_batch)
          modal_selection(character())
          modal_expanded(character())
          modal_focus(NULL)
          modal_open(TRUE)

          show_workflows_modal(session)
        }
      )

      observeEvent(input$modal_closed, modal_open(FALSE))

      observeEvent(
        modal_query(),
        {
          modal_n_shown(workflow_batch)
          modal_selection(character())
          modal_focus(NULL)
        }
      )

      observeEvent(
        input$modal_toggle_expand,
        {
          id <- input$modal_toggle_expand$id
          cur <- modal_expanded()

          if (id %in% cur) {
            modal_expanded(setdiff(cur, id))
          } else {
            modal_expanded(c(cur, id))
          }
        }
      )

      observeEvent(
        input$modal_load_more,
        {
          total <- length(modal_filtered())
          modal_n_shown(min(modal_n_shown() + workflow_batch, total))
        }
      )

      observeEvent(
        input$modal_toggle,
        {
          tog <- input$modal_toggle

          if (isTRUE(tog$checked)) {
            modal_selection(union(modal_selection(), tog$id))
          } else {
            modal_selection(setdiff(modal_selection(), tog$id))
          }
        }
      )

      observeEvent(
        input$modal_select_all,
        {
          if (isTRUE(input$modal_select_all$checked)) {
            modal_selection(chr_xtr(modal_filtered(), "id"))
          } else {
            modal_selection(character())
          }
        }
      )

      observe(
        {
          if (!isTRUE(modal_open())) {
            return()
          }

          session$sendCustomMessage(
            "blockr-modal-selection",
            list(
              count = length(
                modal_selected_records(modal_selection(), all_workflows())
              ),
              total = length(modal_filtered())
            )
          )
        }
      )

      observeEvent(
        input$modal_delete,
        {
          records <- modal_selected_records(modal_selection(), all_workflows())
          req(length(records) > 0L)

          deleted <- delete_rack_records(records, backend, session)

          if (deleted > 0L) {
            notify(paste("Deleted", deleted, "workflow(s)"), type = "message")
            modal_selection(character())
            refresh_trigger(refresh_trigger() + 1)
          }
        }
      )

      output$modal_workflow_count <- renderText(
        {
          total <- length(all_workflows())

          if (total == 0L) {
            return("")
          }

          if (nzchar(trimws(modal_query()))) {
            paste0(length(modal_filtered()), " / ", total)
          } else {
            as.character(total)
          }
        }
      )

      output$workflows_modal_rows <- renderUI(
        {
          if (length(all_workflows()) == 0L) {
            return(modal_message_row("No saved workflows"))
          }

          matches <- modal_filtered()

          if (length(matches) == 0L) {
            return(modal_message_row("No workflows match your search"))
          }

          matches <- float_to_front(matches, modal_focus())

          shown <- matches[seq_len(min(modal_n_shown(), length(matches)))]

          active_version <- parseQueryString(current_query())$version

          rows <- lapply(
            shown, modal_row_with_history,
            modal_expanded(), expanded_versions(), current_id(),
            active_version, isolate(modal_selection()), backend, session$ns
          )

          tagList(
            rows,
            if (length(matches) > length(shown)) {
              modal_sentinel_row(session$ns("modal_load_more"))
            }
          )
        }
      )

      output$download_selected <- downloadHandler(
        filename = function() {
          records <- modal_selected_records(modal_selection(), all_workflows())
          if (length(records) == 1L) {
            paste0(records[[1L]]$name, ".json")
          } else {
            "workflows.zip"
          }
        },
        content = function(file) {
          records <- modal_selected_records(modal_selection(), all_workflows())
          req(length(records) > 0L)

          sel <- lapply(
            records,
            function(wf) {
              list(id = wf$id, name = wf$name, user = coal(wf$user, ""))
            }
          )

          tryCatch(
            file.copy(prepare_download(sel, backend), file),
            error = function(e) {
              notify(
                paste("Download failed:", conditionMessage(e)),
                type = "error",
                glue = FALSE,
                session = session
              )
            }
          )
        }
      )

      observeEvent(
        input$delete_workflows,
        {
          req(input$delete_workflows)

          records <- normalize_js_input(input$delete_workflows)
          deleted <- delete_rack_records(records, backend, session)

          if (deleted > 0) {
            notify(paste("Deleted", deleted, "workflow(s)"), type = "message")
            refresh_trigger(refresh_trigger() + 1)
          }
        }
      )

      # DOWNLOAD workflows
      output$download_workflows <- downloadHandler(
        filename = function() {
          sel <- normalize_js_input(input$wf_selection)
          if (length(sel) == 1L) {
            paste0(sel[[1]]$name, ".json")
          } else {
            "workflows.zip"
          }
        },
        content = function(file) {
          sel <- normalize_js_input(input$wf_selection)
          req(length(sel) > 0L)
          tryCatch(
            file.copy(prepare_download(sel, backend), file),
            error = function(e) {
              notify(
                paste("Download failed:", conditionMessage(e)),
                type = "error",
                glue = FALSE,
                session = session
              )
            }
          )
        }
      )

      # DOWNLOAD versions
      output$download_versions <- downloadHandler(
        filename = function() {
          sel <- normalize_js_input(input$ver_selection)
          slug <- if (length(sel)) sel[[1]]$id else "workflow"
          if (length(sel) == 1L) {
            paste0(slug, "_v", sel[[1]]$version, ".json")
          } else {
            paste0(slug, "_versions.zip")
          }
        },
        content = function(file) {
          sel <- normalize_js_input(input$ver_selection)
          req(length(sel) > 0L)
          dl_sel <- lapply(sel, function(v) {
            list(
              id = v$id,
              name = paste0(v$id, "_v", v$version),
              user = coal(v$user, ""),
              version = v$version
            )
          })
          tryCatch(
            file.copy(prepare_download(dl_sel, backend), file),
            error = function(e) {
              notify(
                paste("Download failed:", conditionMessage(e)),
                type = "error",
                glue = FALSE,
                session = session
              )
            }
          )
        }
      )

      # The Download buttons on modal rows click these anchors; a suspended
      # output never gets the href that would make the click do anything.
      outputOptions(output, "download_selected", suspendWhenHidden = FALSE)
      outputOptions(output, "download_workflows", suspendWhenHidden = FALSE)
      outputOptions(output, "download_versions", suspendWhenHidden = FALSE)

      # UPLOAD workflows
      observeEvent(
        input$upload_file,
        {
          req(input$upload_file)

          result <- tryCatch(
            upload_workflows(input$upload_file, backend),
            error = function(e) {
              list(
                ok = FALSE, uploaded = 0L,
                errors = paste("Upload failed:",
                               conditionMessage(e))
              )
            }
          )

          for (err in result$errors) {
            notify(err, type = "error", glue = FALSE, session = session)
          }

          if (result$ok) {
            notify(
              paste("Uploaded", result$uploaded, "workflow(s)"),
              type = "message",
              session = session
            )
            removeModal()
            refresh_trigger(refresh_trigger() + 1)
          }
        }
      )

      output$version_history <- renderUI(
        {
          refresh_trigger()

          id <- current_id()
          if (is.null(id)) {
            return(NULL)
          }

          versions <- tryCatch(
            rack_info(id, backend),
            error = function(e) NULL
          )

          if (!is.null(versions) && nrow(versions) > 0L) {
            versions <- with_saved_by(versions[seq_len(min(nrow(versions), 3)), ],
                                      id, backend)
          }

          if (is.null(versions) || nrow(versions) == 0L) {
            return(
              tags$div(class = "blockr-history-empty", "No versions found")
            )
          }

          active_version <- parseQueryString(current_query())$version

          items <- lapply(
            seq_len(min(nrow(versions), 3)),
            function(i) {
              v <- versions[i, ]
              time_ago <- format_time_ago(v$created)
              is_current <- version_is_current(i, v$version, active_version)

              tags$div(
                class = paste(
                  "blockr-workflow-item",
                  if (is_current) "current" else ""
                ),
                onclick = if (!is_current) {
                  shiny_input_obj_js(
                    session$ns("load_version"),
                    id = id$id,
                    user = coal(id$user, ""),
                    version = v$version
                  )
                },
                tags$div(class = "blockr-workflow-name", time_ago),
                tags$div(
                  class = "blockr-workflow-meta",
                  version_id_span(v),
                  if (is_current) " (Current)",
                  version_saved_by_span(v)
                )
              )
            }
          )

          tagList(items)
        }
      )

      # Rendered while hidden: the save menu shows its Versions block only
      # once this has content, so a suspended output would never show
      outputOptions(output, "version_history", suspendWhenHidden = FALSE)

      observeEvent(
        input$load_version,
        {
          ver <- input$load_version
          req(coal(ver$id, ver$name, fail_all = FALSE), ver$version)

          navigate_to_board(
            as_rack_id(ver, backend),
            backend,
            session
          )
        }
      )

      # VIEW ALL VERSIONS: open the workflows overview with the loaded record
      # expanded in place. History lives inline in the one modal, so a corrupted
      # latest version stays recoverable without loading the record.
      observeEvent(
        input$view_all_versions,
        {
          id <- current_id()

          if (is.null(id)) {
            notify("Save workflow first to see versions", type = "message")
            return()
          }

          modal_n_shown(workflow_batch)
          modal_selection(character())
          modal_expanded(id$id)
          modal_focus(id$id)
          modal_open(TRUE)

          show_workflows_modal(session)
        }
      )

      # Delete a single version from the record named in the payload -- each
      # inline row carries its own id, since several can be open at once.
      observeEvent(
        input$delete_versions,
        {
          del <- input$delete_versions
          req(del$id, del$version)

          ver_id <- as_rack_id(
            list(id = del$id, user = del$user, version = del$version),
            backend
          )

          ok <- tryCatch(
            {
              rack_delete(ver_id, backend)
              TRUE
            },
            error = function(e) {
              notify(paste("Failed to delete version:", del$version),
                     type = "error")
              FALSE
            }
          )

          if (isTRUE(ok)) {
            notify("Deleted version", type = "message")
            refresh_trigger(refresh_trigger() + 1)
          }
        }
      )

      # --- Sharing & visibility (capability-driven) ---

      capabilities <- reactive(rack_capabilities(backend))

      has_sharing <- reactive({
        caps <- capabilities()

        # no sharing UI until the workflow is a saved pin to share
        (isTRUE(caps$sharing) || isTRUE(caps$visibility)) &&
          not_null(current_id())
      })

      sharing_trigger <- reactiveVal(0)

      # "Share..." at the foot of the save menu, under Version history; it
      # swaps the menu for the sharing panel
      output$share_item <- renderUI({
        req(has_sharing())
        tagList(
          tags$div(
            class = "blockr-menu blockr-save-actions",
            tags$button(
              class = "dropdown-item blockr-menu__item blockr-share-item",
              type = "button",
              onclick = panel_switch_js(session$ns("panel_sharing")),
              tags$span(
                class = "blockr-menu__icon",
                bsicons::bs_icon("people")
              ),
              tags$span(class = "blockr-menu__label", "Share\u2026")
            )
          )
        )
      })

      output$sharing_panel <- renderUI({
        req(has_sharing())
        caps <- capabilities()

        tags$div(
          id = session$ns("panel_sharing"),
          class = paste(
            "blockr-tab-panel blockr-tab-panel-hidden",
            "blockr-sharing-panel"
          ),
          tags$button(
            class = "blockr-sharing-back",
            type = "button",
            onclick = panel_switch_js(session$ns("panel_save")),
            bsicons::bs_icon("arrow-left"),
            "Share"
          ),
          if (isTRUE(caps$visibility)) {
            tags$div(
              class = "blockr-sharing-section",
              tags$div(class = "blockr-sharing-label", "VISIBILITY"),
              uiOutput(session$ns("visibility_control"))
            )
          },
          uiOutput(session$ns("sharing_controls"))
        )
      })

      # Render the row and panel eagerly (whether they show is fixed once a
      # workflow loads), so opening the save menu shows Share at once rather
      # than a beat later.
      outputOptions(output, "share_item", suspendWhenHidden = FALSE)
      outputOptions(output, "sharing_panel", suspendWhenHidden = FALSE)

      output$sharing_controls <- renderUI({
        req(identical(input$visibility_select, "acl"))
        caps <- capabilities()

        tagList(
          if (isTRUE(caps$sharing)) {
            tags$div(
              class = "blockr-sharing-section",
              tags$div(class = "blockr-sharing-label", "SHARED WITH"),
              uiOutput(session$ns("shared_users_list"))
            )
          },
          if (isTRUE(caps$user_discovery)) {
            tags$div(
              class = "blockr-sharing-section",
              tags$div(class = "blockr-sharing-label", "ADD PEOPLE"),
              tags$input(
                type = "text",
                id = session$ns("user_search_input"),
                class = "blockr-user-search",
                placeholder = "Search users...",
                oninput = sprintf(
                  "Shiny.setInputValue('%s', this.value, {priority: 'event'})",
                  session$ns("user_search_input")
                )
              ),
              uiOutput(session$ns("user_search_results"))
            )
          }
        )
      })

      output$visibility_control <- renderUI({
        sharing_trigger()
        req(has_sharing())
        caps <- capabilities()
        req(isTRUE(caps$visibility))

        id <- current_id()

        acl <- tryCatch(rack_acl(id, backend), error = function(e) "acl")

        selected <- if (identical(acl, "acl")) {
          shares <- tryCatch(
            rack_shares(id, backend),
            error = function(e) list()
          )
          if (length(shares) > 0L) "acl" else "private"
        } else {
          acl
        }

        selectInput(
          session$ns("visibility_select"),
          label = NULL,
          choices = c(
            "Private" = "private",
            "Restricted" = "acl",
            "Logged-in" = "logged_in",
            "Public" = "all"
          ),
          selected = selected,
          width = "100%"
        )
      })

      output$shared_users_list <- renderUI({
        sharing_trigger()
        req(has_sharing())
        caps <- capabilities()
        req(isTRUE(caps$sharing))

        id <- current_id()

        shares <- tryCatch(
          rack_shares(id, backend),
          error = function(e) list()
        )

        if (length(shares) == 0) {
          return(
            tags$div(
              class = "blockr-shared-empty",
              "Not shared with anyone"
            )
          )
        }

        tagList(lapply(shares, function(s) {
          tags$div(
            class = "blockr-shared-user",
            tags$div(
              class = "blockr-shared-user-info",
              tags$span(
                class = "blockr-shared-user-name",
                s$display_name
              )
            ),
            tags$button(
              class = "blockr-shared-user-remove",
              onclick = sprintf(
                "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                session$ns("unshare_user"),
                s$principal_guid
              ),
              "Remove"
            )
          )
        }))
      })

      user_search_query <- debounce(reactive(input$user_search_input), 300)

      output$user_search_results <- renderUI({
        query <- user_search_query()
        req(query, nzchar(query))

        users <- tryCatch(
          rack_find_users(backend, query),
          error = function(e) list()
        )

        if (length(users) == 0) {
          return(
            tags$div(class = "blockr-search-empty", "No users found")
          )
        }

        tagList(lapply(users, function(u) {
          display <- paste(coal(u$first_name, ""), coal(u$last_name, ""))
          email <- coal(u$email, u$username, "")

          tags$div(
            class = "blockr-search-result",
            tags$div(
              class = "blockr-search-result-info",
              tags$span(class = "blockr-search-result-name", display),
              if (nzchar(email)) {
                tags$span(class = "blockr-search-result-email", email)
              }
            ),
            tags$button(
              class = "blockr-search-result-share",
              onclick = sprintf(
                "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
                session$ns("share_user"),
                u$guid
              ),
              "Share"
            )
          )
        }))
      })

      observeEvent(
        input$visibility_select,
        {
          req(current_id())
          id <- current_id()

          acl_value <- if (identical(input$visibility_select, "private")) {
            "acl"
          } else {
            input$visibility_select
          }

          tryCatch(
            {
              rack_set_acl(id, backend, acl_value)

              if (identical(input$visibility_select, "private")) {
                shares <- rack_shares(id, backend)
                for (s in shares) {
                  rack_unshare(id, backend, s$principal_guid)
                }
              }
            },
            error = cnd_to_notif(type = "error")
          )
        },
        ignoreInit = TRUE
      )

      observeEvent(
        input$share_user,
        {
          req(current_id())
          id <- current_id()
          tryCatch(
            {
              rack_share(id, backend, input$share_user)
              sharing_trigger(sharing_trigger() + 1)
              notify(
                "Shared successfully",
                type = "message",
                session = session
              )
            },
            error = cnd_to_notif(type = "error")
          )
        }
      )

      observeEvent(
        input$unshare_user,
        {
          req(current_id())
          id <- current_id()
          tryCatch(
            {
              rack_unshare(id, backend, input$unshare_user)
              sharing_trigger(sharing_trigger() + 1)
              notify(
                "Removed user",
                type = "message",
                session = session
              )
            },
            error = cnd_to_notif(type = "error")
          )
        }
      )

      draft_writer(
        board, backend, current_id, save_event, serialize_now, current_query,
        save_status, session
      )

      draft_recovery(
        input, output, backend, current_id, current_query, session
      )

      # core's preserve_board validator requires a reactive return; this plugin
      # resolves boards at the request phase, so nothing flows back through it.
      reactiveVal()
    }
  )
}

#' Rack-backed board loader
#'
#' @description
#' A [blockr.core::board_loader()] for [blockr.core::serve()] that picks the
#' board to build from the request URL. The board named by the URL handle
#' (`board_name` / `user` / `version`) loads from the `session_mgmt_backend`
#' backend; a `new` handle (minted when the user hits New) yields an empty
#' board under that fresh id, so saving it forks a distinct record rather than
#' overwriting the served board; a request without any handle (a cold load)
#' gets a cleared copy of the served board. The backend is resolved with the
#' loader's own request (at the GET, before any session) or session (at the WS
#' connect), so a user-scoped backend such as [user_pins_board()] resolves
#' under the *visitor's* own Posit Connect credentials at both phases; a board
#' the visitor may not read does not resolve, whatever the `user` / `board_name`
#' in the URL. Pair it with [manage_project()] when calling
#' [blockr.core::serve()]:
#'
#' ```r
#' serve(
#'   board,
#'   plugins = custom_plugins(manage_project()),
#'   loader = rack_loader()
#' )
#' ```
#'
#' @return A [blockr.core::board_loader()] object.
#'
#' @export
rack_loader <- function() {

  resolve <- function(request, session, default) {

    # the page query is on the request at the GET (no session yet) but in the
    # session's client data at the WS connect
    search <- if (is.null(session)) {
      request[["QUERY_STRING"]]
    } else {
      isolate(session$clientData$url_search)
    }

    query <- parseQueryString(coal(search, ""))

    # the fresh id rides in the URL rather than being minted here: resolve runs
    # once at the GET and again at the WS connect, and the id becomes the board
    # module's namespace at both, so it must be identical across the two phases.
    fresh <- query[["new"]]

    if (not_null(fresh) && nzchar(fresh)) {
      return(new_rack_board(default, fresh))
    }

    recover <- recovery_key(search)

    if (not_null(recover)) {

      recovered <- load_draft(
        recover,
        get_session_backend(
          if (is.null(session)) list(request = request) else session
        )
      )

      if (not_null(recovered)) {
        return(recovered)
      }
    }

    handle <- coal(query$id, query$board_name, fail_all = FALSE)

    if (is.null(handle) || !nzchar(handle)) {
      return(clear_board(default))
    }

    backend <- get_session_backend(
      if (is.null(session)) list(request = request) else session
    )

    id <- as_rack_id(
      list(id = handle, user = query$user, version = query$version),
      backend
    )

    # resolve runs at both the GET (UI) and the WS connect (server), so a
    # rack-backed board is fetched and deserialized twice per page load. The
    # double fetch is deliberate: a shared cache keyed by the URL handle would
    # leak across sessions when backend credentials are visitor-scoped, and a
    # session-scoped cache cannot span the GET -> WS boundary.
    board_ser <- tryCatch(
      rack_load(id, backend),
      rack_load_invalid_tags = function(e) {
        refuse_incompatible_load(e, session)
        NULL
      },
      error = function(e) NULL
    )

    if (is.null(board_ser)) {
      return(clear_board(default))
    }

    loaded <- tryCatch(blockr_deser(board_ser), error = function(e) NULL)

    if (is.null(loaded)) {
      return(clear_board(default))
    }

    loaded
  }

  board_loader(resolve)
}

new_rack_board <- function(board, id) {

  board <- clear_board(board)
  attr(board, "id") <- id

  reset_board_name(board, id_to_sentence_case(id))
}

# A URL may point at a pin that is not a blockr workflow -- directly, or because
# the unconfigured listing shows every pin. Loading one aborts before the
# deserializer; warn the visitor at the WS phase (where a session exists) rather
# than silently handing back a cleared board.
refuse_incompatible_load <- function(cnd, session) {

  if (is.null(session)) {
    return(invisible())
  }

  notify(
    conditionMessage(cnd),
    type = "warning",
    glue = FALSE,
    session = session
  )
}

search_workflows <- function(workflows, query) {

  query <- tolower(trimws(query))

  if (!nzchar(query)) {
    return(workflows)
  }

  Filter(
    function(wf) grepl(query, tolower(coal(wf$name, "")), fixed = TRUE),
    workflows
  )
}

workflow_item <- function(wf, backend, ns) {

  tags$div(
    class = "blockr-workflow-item",
    onclick = shiny_input_obj_js(
      ns("load_workflow"),
      id = wf$id,
      user = coal(wf$user, "")
    ),
    tags$div(
      class = "blockr-workflow-item-content",
      tags$div(class = "blockr-workflow-name", wf$name),
      tags$div(
        class = "blockr-workflow-meta",
        record_time_ago(wf),
        record_owner_span(wf)
      )
    ),
    tags$a(
      class = "blockr-open-newtab",
      href = board_query_string(wf, backend),
      target = "_blank",
      `aria-label` = "Open in new tab",
      `data-blockr-tooltip` = "Open in new tab",
      onclick = "event.stopPropagation();",
      bsicons::bs_icon("box-arrow-up-right", size = "0.75em")
    )
  )
}

navigate_to_board <- function(id, backend, session) {

  reload_with_query(
    board_query_string(
      id,
      backend,
      keep = isolate(session$clientData$url_search)
    ),
    session
  )
}

# Whether the open record may be saved in place. A failed check keeps Save:
# the backend still refuses a forbidden write.
can_save_current <- function(id, backend) {
  if (is.null(id)) {
    return(TRUE)
  }
  res <- tryCatch(rack_can_save(id, backend), error = function(e) TRUE)
  !isFALSE(res)
}

save_items <- function(ns, saved, can_save = TRUE) {

  item <- function(id, icon, label, key = NULL, cls = NULL) {
    tags$button(
      id = ns(id),
      class = paste("dropdown-item blockr-menu__item", cls),
      type = "button",
      onclick = sprintf(
        "Shiny.setInputValue('%s', Date.now(), {priority: 'event'})",
        ns(id)
      ),
      tags$span(class = "blockr-menu__icon", bsicons::bs_icon(icon)),
      tags$span(class = "blockr-menu__label", label),
      if (not_null(key)) {
        tags$span(class = "blockr-menu__meta", blockr.ui::shortcut(key))
      }
    )
  }

  tagList(
    # Before the first save, Save asks for a name ("Save..."); after, it
    # saves in place, unless the backend refuses (rack_can_save()): then only
    # Save as is offered, and Ctrl+S saves as
    if (!saved || can_save) {
      item(
        "save_btn", "floppy", if (saved) "Save" else "Save\u2026",
        key = "Mod+S", cls = "blockr-save-item"
      )
    },
    if (saved) {
      tagList(
        item(
          "save_as_btn", "copy", "Save as new workflow\u2026",
          key = "Mod+Shift+S", cls = "blockr-save-as-item"
        ),
        tags$a(
          id = ns("download_current"),
          class = paste(
            "dropdown-item blockr-menu__item shiny-download-link"
          ),
          href = "",
          target = "_blank",
          download = NA,
          tags$span(class = "blockr-menu__icon", bsicons::bs_icon("download")),
          tags$span(class = "blockr-menu__label", "Download")
        )
      )
    }
  )
}

new_controls <- function(ns, new_tab_href) {

  tagList(
    tags$button(
      id = ns("new_btn"),
      class = "dropdown-item blockr-menu__item",
      type = "button",
      onclick = sprintf(
        "Shiny.setInputValue('%s', Date.now(), {priority: 'event'})",
        ns("new_btn")
      ),
      tags$span(class = "blockr-menu__label", "New workflow")
    ),
    tags$a(
      class = "dropdown-item blockr-menu__item",
      href = new_tab_href,
      target = "_blank",
      tags$span(class = "blockr-menu__label", "New in a new tab")
    )
  )
}

show_rack_id_modal <- function(session, default) {

  ns <- session$ns

  showModal(
    modalDialog(
      title = "Choose a workflow ID",
      size = "s",
      easyClose = TRUE,
      textInput(ns("rack_id_input"), "Workflow ID", value = default),
      tags$p(
        class = "blockr-rack-id-hint",
        "Must be unique."
      ),
      footer = tagList(
        modalButton("Cancel"),
        actionButton(ns("rack_id_confirm"), "Save", class = "btn-primary")
      )
    )
  )
}

suggest_copy_id <- function(base, backend, max_tries = 100L) {

  taken <- function(id) {
    isTRUE(
      tryCatch(
        rack_exists(as_rack_id(list(id = id), backend), backend),
        error = function(e) FALSE
      )
    )
  }

  candidate <- paste0(base, "-copy")

  n <- 2L
  while (taken(candidate) && n <= max_tries) {
    candidate <- paste0(base, "-copy-", n)
    n <- n + 1L
  }

  candidate
}

shiny_input_js <- function(ns_id, value) {
  sprintf(
    "Shiny.setInputValue('%s', '%s', {priority: 'event'})",
    ns_id,
    value
  )
}

shiny_input_obj_js <- function(ns_id, ...) {
  props <- list(...)
  obj_parts <- chr_ply(
    names(props),
    function(k) sprintf("%s: '%s'", k, props[[k]])
  )
  sprintf(
    "Shiny.setInputValue('%s', {%s}, {priority: 'event'})",
    ns_id,
    paste(obj_parts, collapse = ", ")
  )
}

hide_modal_js <- function(modal_id) {
  sprintf(
    "bootstrap.Modal.getInstance(document.getElementById('%s')).hide()",
    modal_id
  )
}

modal_selected_records <- function(ids, workflows) {
  Filter(function(wf) wf$id %in% ids, workflows)
}

delete_rack_records <- function(records, backend, session) {

  deleted <- 0L

  for (wf in records) {
    ok <- tryCatch(
      {
        rack_purge(as_rack_id(wf, backend), backend)
        TRUE
      },
      error = function(e) {
        notify(
          paste("Failed to delete:", coal(wf$name, wf$id, fail_all = FALSE)),
          type = "error",
          session = session
        )
        FALSE
      }
    )

    if (ok) {
      deleted <- deleted + 1L
    }
  }

  deleted
}

workflow_modal_row <- function(wf, selected, backend, ns, expanded = FALSE) {

  tags$tr(
    class = paste0("blockr-workflow-row", if (expanded) " expanded"),
    tags$td(
      class = "blockr-wf-expand-cell",
      tags$button(
        class = "btn btn-sm blockr-wf-expand",
        `aria-label` = "Version history",
        `data-blockr-tooltip` = "Version history",
        `aria-expanded` = if (expanded) "true" else "false",
        onclick = shiny_input_obj_js(
          ns("modal_toggle_expand"),
          id = wf$id,
          user = coal(wf$user, "")
        ),
        bsicons::bs_icon("chevron-right")
      )
    ),
    tags$td(
      class = "blockr-wf-checkbox",
      tags$input(
        type = "checkbox",
        class = "blockr-wf-select",
        `data-id` = wf$id,
        checked = if (wf$id %in% selected) "checked"
      )
    ),
    tags$td(
      class = "blockr-wf-name",
      wf$name,
      if (not_null(record_owner_span(wf))) {
        tags$div(class = "blockr-wf-owner", record_owner_span(wf))
      }
    ),
    tags$td(class = "blockr-wf-time", record_time_ago(wf)),
    tags$td(
      class = "blockr-wf-action",
      tags$div(
        class = "blockr-wf-row-actions",
        tags$button(
          class = "btn btn-sm btn-primary",
          onclick = paste0(
            shiny_input_obj_js(
              ns("load_workflow"),
              id = wf$id,
              user = coal(wf$user, "")
            ),
            "\n",
            hide_modal_js(ns("workflows_modal"))
          ),
          "Load"
        ),
        tags$a(
          class = "btn btn-sm btn-outline-secondary",
          href = board_query_string(wf, backend),
          target = "_blank",
          `aria-label` = "Open in new tab",
          `data-blockr-tooltip` = "Open in new tab",
          bsicons::bs_icon("box-arrow-up-right", size = "0.85em")
        ),
        tags$button(
          class = "btn btn-sm btn-outline-primary blockr-wf-row-btn",
          `aria-label` = "Download",
          `data-blockr-tooltip` = "Download",
          onclick = sprintf(
            "Shiny.setInputValue('%s', [{id: '%s', name: '%s',
              user: '%s'}], {priority: 'event'});
              setTimeout(function() {
                document.getElementById('%s').click();
              }, 100);",
            ns("wf_selection"),
            wf$id,
            wf$name,
            coal(wf$user, ""),
            ns("download_workflows")
          ),
          bsicons::bs_icon("download")
        ),
        tags$button(
          class = "btn btn-sm btn-outline-danger blockr-wf-row-btn",
          `aria-label` = "Delete",
          `data-blockr-tooltip` = "Delete",
          onclick = sprintf(
            "if (confirm('Delete %s?')) {
              Shiny.setInputValue('%s',
                [{id: '%s', name: '%s', user: '%s'}],
                {priority: 'event'});
            }",
            wf$name,
            ns("delete_workflows"),
            wf$id,
            wf$name,
            coal(wf$user, "")
          ),
          bsicons::bs_icon("trash")
        )
      )
    )
  )
}

modal_sentinel_row <- function(input_id) {
  tags$tr(
    class = "blockr-wf-modal-sentinel",
    `data-input-id` = input_id,
    tags$td(
      colspan = "5",
      tags$div(
        class = "blockr-wf-modal-loader",
        tags$div(class = "blockr-workflow-spinner")
      )
    )
  )
}

modal_message_row <- function(text) {
  tags$tr(
    tags$td(class = "blockr-wf-modal-message", colspan = "5", text)
  )
}

show_workflows_modal <- function(session) {

  ns <- session$ns

  showModal(
    modalDialog(
      title = NULL,
      size = "l",
      easyClose = TRUE,
      footer = NULL,
      tags$div(
        id = ns("workflows_modal"),
        class = "blockr-workflows-modal blockr-wf-manage-modal",
        `data-toggle-input` = ns("modal_toggle"),
        `data-select-all-input` = ns("modal_select_all"),
        `data-filter-input` = ns("modal_workflow_filter"),
        `data-delete-input` = ns("modal_delete"),
        `data-closed-input` = ns("modal_closed"),
        `data-delete-btn` = ns("delete_selected_btn"),
        `data-download-wrap` = ns("download_selected_wrap"),
        tags$div(
          class = "blockr-wf-header",
          tags$h5("Manage Workflows"),
          tags$div(
            class = "blockr-wf-header-actions",
            tags$button(
              id = ns("delete_selected_btn"),
              class = "btn btn-sm btn-outline-danger",
              style = "display: none;",
              "Delete"
            ),
            tags$div(
              id = ns("download_selected_wrap"),
              style = "visibility: hidden; position: absolute;",
              downloadButton(
                ns("download_selected"),
                label = "Download",
                class = "btn-sm btn-primary"
              )
            ),
            tags$div(
              class = "blockr-wf-upload-compact",
              fileInput(
                ns("upload_file"),
                label = NULL,
                accept = ".json",
                multiple = TRUE,
                buttonLabel = "Upload",
                placeholder = NULL
              )
            ),
            tags$div(
              class = "blockr-wf-search-wrap",
              tags$input(
                type = "text",
                id = ns("modal_workflow_filter"),
                class = "blockr-wf-search",
                placeholder = "Search workflows...",
                autocomplete = "off",
                oninput = sprintf(
                  "Shiny.setInputValue('%s', this.value, {priority: 'event'})",
                  ns("modal_workflow_filter")
                )
              ),
              tags$span(
                class = "blockr-wf-count",
                textOutput(ns("modal_workflow_count"), inline = TRUE)
              )
            )
          )
        ),
        tags$div(
          class = "blockr-wf-table-container",
          tags$table(
            class = "blockr-wf-table",
            tags$thead(
              tags$tr(
                tags$th(class = "blockr-wf-expand-cell"),
                tags$th(
                  class = "blockr-wf-checkbox",
                  tags$input(
                    type = "checkbox",
                    class = "blockr-wf-select-all"
                  )
                ),
                tags$th("Name"),
                tags$th("Last Modified"),
                tags$th("")
              )
            ),
            uiOutput(ns("workflows_modal_rows"), container = tags$tbody)
          )
        ),
        tags$div(
          style = "display: none;",
          downloadButton(ns("download_workflows"), label = NULL),
          downloadButton(ns("download_versions"), label = NULL)
        )
      )
    )
  )
}

same_record <- function(x, y) {

  if (is.null(x) || is.null(y)) {
    return(FALSE)
  }

  identical(x$id, y$id) &&
    identical(
      coal(x$user, "", fail_all = FALSE),
      coal(y$user, "", fail_all = FALSE)
    )
}

# When the history is not the loaded board, no row is "current": the URL's
# ?version= describes the loaded board, and "current" also disables Load/Delete.
version_is_current <- function(i, version, active_version, is_active = TRUE) {

  if (!is_active) {
    return(FALSE)
  }

  if (is.null(active_version)) {
    return(i == 1L)
  }

  identical(version, active_version)
}

record_versions <- function(wf, backend) {
  tryCatch(
    with_saved_by(rack_info(as_rack_id(wf, backend), backend),
                  as_rack_id(wf, backend), backend),
    error = function(e) NULL
  )
}

# rack_info() plus who saved each version, when the backend knows it.
with_saved_by <- function(versions, id, backend) {

  if (is.null(versions) || nrow(versions) == 0L) {
    return(versions)
  }

  versions$saved_by <- tryCatch(
    version_saved_by(id, backend, versions),
    error = function(e) rep(NA_character_, nrow(versions))
  )

  versions
}

# The owner of a workflow, when the backend records one, after its time.
record_owner_span <- function(wf) {

  owner <- wf$owner

  if (!is_string(owner) || !nzchar(owner)) {
    return(NULL)
  }

  tags$span(class = "blockr-workflow-owner", owner)
}

version_saved_by_span <- function(v) {

  user <- v$saved_by

  if (!is_string(user) || is.na(user) || !nzchar(user)) {
    return(NULL)
  }

  tags$span(class = "blockr-wf-version-by", paste("by", user))
}

float_to_front <- function(workflows, id) {

  if (is.null(id)) {
    return(workflows)
  }

  is_focus <- chr_xtr(workflows, "id") == id

  c(workflows[is_focus], workflows[!is_focus])
}

modal_row_with_history <- function(wf, expanded, versions, loaded,
                                   active_version, selected, backend, ns) {

  row <- workflow_modal_row(
    wf, selected, backend, ns,
    expanded = wf$id %in% expanded
  )

  if (!(wf$id %in% expanded)) {
    return(row)
  }

  is_active <- same_record(as_rack_id(wf, backend), loaded)

  tagList(
    row,
    version_subrows(
      wf, versions[[wf$id]], is_active,
      if (is_active) active_version, backend, ns
    )
  )
}

version_subrows <- function(wf, versions, is_active, active_version, backend,
                            ns) {

  if (is.null(versions) || nrow(versions) == 0L) {
    return(
      tags$tr(
        class = "blockr-wf-subrow",
        tags$td(
          colspan = "5",
          tags$div(class = "blockr-wf-subrow-empty", "No versions found")
        )
      )
    )
  }

  lapply(
    seq_len(nrow(versions)),
    function(i) {
      version_subrow(wf, versions[i, ], i, is_active, active_version, backend,
                     ns)
    }
  )
}

version_id_span <- function(v) {
  tags$span(class = "blockr-wf-version-id", v$ref)
}

version_subrow <- function(wf, v, i, is_active, active_version, backend, ns) {

  is_current <- version_is_current(i, v$version, active_version, is_active)
  user <- coal(wf$user, "")

  tags$tr(
    class = "blockr-workflow-row blockr-wf-subrow",
    tags$td(class = "blockr-wf-expand-cell"),
    tags$td(class = "blockr-wf-checkbox"),
    tags$td(
      class = "blockr-wf-name blockr-wf-subrow-name",
      version_id_span(v),
      version_saved_by_span(v),
      if (is_current) {
        tags$span(class = "blockr-version-badge", "(Current)")
      }
    ),
    tags$td(class = "blockr-wf-time", format_time_ago(v$created)),
    tags$td(
      class = "blockr-wf-action",
      tags$div(
        class = "blockr-wf-row-actions",
        if (is_current) {
          tags$span(class = "btn btn-sm blockr-wf-slot-hidden", "Load")
        } else {
          tags$button(
            class = "btn btn-sm btn-primary",
            onclick = paste0(
              shiny_input_obj_js(
                ns("load_version"),
                id = wf$id, user = user, version = v$version
              ),
              "\n",
              hide_modal_js(ns("workflows_modal"))
            ),
            "Load"
          )
        },
        tags$a(
          class = "btn btn-sm btn-outline-secondary",
          href = board_query_string(
            list(id = wf$id, user = wf$user, version = v$version),
            backend
          ),
          target = "_blank",
          `aria-label` = "Open in new tab",
          `data-blockr-tooltip` = "Open in new tab",
          bsicons::bs_icon("box-arrow-up-right", size = "0.85em")
        ),
        tags$button(
          class = "btn btn-sm btn-outline-primary blockr-wf-row-btn",
          `aria-label` = "Download",
          `data-blockr-tooltip` = "Download",
          onclick = sprintf(
            "Shiny.setInputValue('%s',
              [{id: '%s', version: '%s', user: '%s'}],
              {priority: 'event'});
              setTimeout(function() {
                document.getElementById('%s').click();
              }, 100);",
            ns("ver_selection"), wf$id, v$version, user,
            ns("download_versions")
          ),
          bsicons::bs_icon("download")
        ),
        if (is_current) {
          tags$span(
            class = "btn btn-sm blockr-wf-row-btn blockr-wf-slot-hidden"
          )
        } else {
          tags$button(
            class = "btn btn-sm btn-outline-danger blockr-wf-row-btn",
            `aria-label` = "Delete",
            `data-blockr-tooltip` = "Delete",
            onclick = sprintf(
              "if (confirm('Delete this version?')) {
                Shiny.setInputValue('%s',
                  {id: '%s', user: '%s', version: '%s'},
                  {priority: 'event'});
              }",
              ns("delete_versions"), wf$id, user, v$version
            ),
            bsicons::bs_icon("trash")
          )
        }
      )
    )
  )
}
