# R/sync_participant_global.R

sync_participant_global <- function(
  local_ids,
  input = NULL,
  session = shiny::getDefaultReactiveDomain(),
  global_id = "select_participant_global",
  global_all = c("All Participants", "All"),
  local_all = "All",
  on_no_match = c("empty", "all", "ignore")
) {
  # Supports both:
  #   sync_participant_global("subjectComp")
  #   sync_participant_global(c("subjectComp", "subjectet"))
  #   sync_participant_global(input, session, "subjectComp")  # auto_deselect_all style
  if (inherits(local_ids, "reactivevalues")) {
    orig_input   <- local_ids
    orig_session <- input
    local_ids    <- session
    input        <- orig_input
    session      <- orig_session
  }

  if (is.null(session)) {
    stop("`sync_participant_global()` must be called inside a Shiny server function or module.")
  }
  if (is.null(input)) {
    input <- session$input
  }

  on_no_match <- match.arg(on_no_match)
  local_ids   <- unique(as.character(local_ids))
  dom_ids     <- vapply(local_ids, session$ns, character(1), USE.NAMES = FALSE)

  root_session <- if (!is.null(session$rootScope)) session$rootScope() else session

  # Inject singleton JS bridge once per browser session (no ui.R edits needed)
  if (!isTRUE(root_session$userData$.participant_global_sync_loaded)) {
    root_session$userData$.participant_global_sync_loaded <- TRUE

    js_code <- "
(function() {
  if (window.__participantGlobalSync) return;

  function toArray(x) {
    if (x === null || x === undefined) return [];
    return Array.isArray(x) ? x.map(String) : [String(x)];
  }

  function sameSet(a, b) {
    if (a.length !== b.length) return false;
    var sa = a.slice().sort();
    var sb = b.slice().sort();
    for (var i = 0; i < sa.length; i++) {
      if (sa[i] !== sb[i]) return false;
    }
    return true;
  }

  function applySync(domId, state, fromBound) {
    if (!state) return;
    var el = document.getElementById(domId);
    var isMounted = !!(el && document.body && document.body.contains(el));
    var selected = toArray(state.selected);
    var localAll = String(state.local_all || 'All');

    // 1. Unmounted input (e.g., inactive renderUI / switch tab):
    //    Update Shiny's server-side input directly so plots/tables still react.
    if (!isMounted) {
      if (!window.Shiny || !Shiny.setInputValue) return;
      if (state.mode === 'all') {
        Shiny.setInputValue(domId, [localAll]);
      } else if (state.on_no_match === 'empty') {
        Shiny.setInputValue(domId, selected);
      } else if (state.on_no_match === 'all') {
        Shiny.setInputValue(domId, [localAll]);
      }
      return;
    }

    // 2. Selectize input (default Shiny selectInput / selectizeInput)
    if (el.selectize) {
      var s = el.selectize;
      if (!s._tempGlobalIds) s._tempGlobalIds = [];

      var realIds = Object.keys(s.options).filter(function(k) {
        return !(s.options[k] && s.options[k]._tempGlobal);
      });

      var allToken = realIds.indexOf(localAll) !== -1
        ? localAll
        : (realIds.indexOf('All') !== -1 ? 'All' : localAll);

      var targetVals = [];
      var activeTempIds = [];

      if (state.mode === 'all') {
        targetVals = realIds.indexOf(allToken) !== -1 ? [allToken] : [];
      } else {
        var valid = selected.filter(function(id) {
          return id !== allToken && realIds.indexOf(id) !== -1;
        });

        if (valid.length > 0) {
          targetVals = valid;
        } else if (state.on_no_match === 'empty') {
          var valField = (s.settings && s.settings.valueField) ? s.settings.valueField : 'value';
          var lblField = (s.settings && s.settings.labelField) ? s.settings.labelField : 'text';
          selected.forEach(function(id) {
            if (!s.options[id]) {
              var opt = { value: id, text: id, label: id, _tempGlobal: true };
              opt[valField] = id;
              opt[lblField] = id;
              s.addOption(opt);
            }
            if (s.options[id] && s.options[id]._tempGlobal) {
              activeTempIds.push(id);
            }
          });
          targetVals = selected.slice();
        } else if (state.on_no_match === 'all') {
          targetVals = realIds.indexOf(allToken) !== -1 ? [allToken] : [];
        } else {
          return;
        }
      }

      var currVals = toArray(s.getValue()).filter(function(v) { return v !== ''; });
      var isSingle = !!(s.settings && s.settings.maxItems === 1);
      var desiredVals = (isSingle && targetVals.length > 1) ? [targetVals[0]] : targetVals;

      // Update value BEFORE removing old temp options to prevent transient NULL change events
      if (!sameSet(currVals, desiredVals)) {
        s.setValue(isSingle ? (desiredVals[0] || '') : desiredVals, false);
      } else if (fromBound && window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue(domId, desiredVals);
      }

      s._tempGlobalIds.forEach(function(id) {
        if (activeTempIds.indexOf(id) === -1 && s.options[id] && s.options[id]._tempGlobal) {
          s.removeOption(id);
        }
      });
      s._tempGlobalIds = activeTempIds;
      s.refreshOptions(false);
      return;
    }

    // 3. Native <select> or shinyWidgets::pickerInput fallback
    if (el.tagName === 'SELECT') {
      var opts = Array.prototype.slice.call(el.options);
      var realOptVals = opts
        .filter(function(o) { return o.getAttribute('data-temp-global') !== '1'; })
        .map(function(o) { return o.value; });

      var natAll = realOptVals.indexOf(localAll) !== -1
        ? localAll
        : (realOptVals.indexOf('All') !== -1 ? 'All' : localAll);

      var natTargets = [];
      var keepTemps = [];

      if (state.mode === 'all') {
        natTargets = realOptVals.indexOf(natAll) !== -1 ? [natAll] : [];
      } else {
        var natValid = selected.filter(function(id) {
          return id !== natAll && realOptVals.indexOf(id) !== -1;
        });
        if (natValid.length > 0) {
          natTargets = natValid;
        } else if (state.on_no_match === 'empty') {
          selected.forEach(function(id) {
            var existing = el.querySelector('option[value=\"' + id.replace(/\"/g, '\\\\\"') + '\"]');
            if (!existing) {
              var newOpt = document.createElement('option');
              newOpt.value = id;
              newOpt.text = id;
              newOpt.setAttribute('data-temp-global', '1');
              el.appendChild(newOpt);
            }
            keepTemps.push(id);
          });
          natTargets = selected.slice();
        } else if (state.on_no_match === 'all') {
          natTargets = realOptVals.indexOf(natAll) !== -1 ? [natAll] : [];
        } else {
          return;
        }
      }

      if (!el.multiple && natTargets.length > 1) {
        natTargets = [natTargets[0]];
      }

      Array.prototype.slice.call(el.options).forEach(function(o) {
        o.selected = natTargets.indexOf(o.value) !== -1;
      });

      Array.prototype.slice.call(el.querySelectorAll('option[data-temp-global=\"1\"]')).forEach(function(opt) {
        if (keepTemps.indexOf(opt.value) === -1) {
          opt.parentNode.removeChild(opt);
        }
      });

      if (window.jQuery) {
        var $el = window.jQuery(el);
        if ($el.hasClass('selectpicker') && $el.selectpicker) {
          $el.selectpicker('refresh');
        }
        $el.trigger('change');
      }
    }
  }

  window.__participantGlobalSync = {
    targets: {},
    apply: applySync
  };

  if (window.jQuery) {
    window.jQuery(document).on('shiny:bound.participantGlobalSync', function(event) {
      var id = event.target && event.target.id;
      if (id && window.__participantGlobalSync.targets[id]) {
        setTimeout(function() {
          window.__participantGlobalSync.apply(
            id,
            window.__participantGlobalSync.targets[id],
            true
          );
        }, 0);
      }
    });
  }

  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('sync_participant_global_msg', function(msg) {
      var ids = toArray(msg.dom_ids);
      var state = {
        mode: msg.mode,
        selected: toArray(msg.selected),
        local_all: msg.local_all,
        on_no_match: msg.on_no_match
      };
      ids.forEach(function(domId) {
        window.__participantGlobalSync.targets[domId] = state;
        window.__participantGlobalSync.apply(domId, state, false);
      });
    });
  }
})();
    "

    shiny::insertUI(
      selector  = "head",
      where     = "beforeEnd",
      ui        = shiny::tags$script(shiny::HTML(js_code)),
      immediate = TRUE,
      session   = root_session
    )
  }

  root_input <- root_session$input

  read_global_participants <- shiny::reactive({
    if (shiny::is.reactive(global_id)) {
      global_id()
    } else {
      val <- root_input[[global_id]]
      if (is.null(val)) val <- input[[global_id]]
      val
    }
  })

  push_sync <- function() {
    sel <- shiny::isolate(read_global_participants())
    is_all <- is.null(sel) ||
      length(sel) == 0 ||
      any(sel %in% global_all) ||
      all(!nzchar(trimws(as.character(sel))))

    mode <- if (is_all) "all" else "filter"
    clean_sel <- if (is_all) {
      character(0)
    } else {
      unique(trimws(as.character(sel[!is.na(sel) & nzchar(trimws(as.character(sel)))])))
    }

    root_session$sendCustomMessage(
      "sync_participant_global_msg",
      list(
        dom_ids     = as.list(dom_ids),
        mode        = mode,
        selected    = as.list(clean_sel),
        local_all   = local_all,
        on_no_match = on_no_match
      )
    )
  }

  obs <- shiny::observeEvent(
    read_global_participants(),
    {
      push_sync()
    },
    ignoreNULL = FALSE,
    ignoreInit = FALSE
  )

  invisible(list(
    sync     = push_sync,
    observer = obs
  ))
}
