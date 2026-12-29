# ==============================================================================
# i18n.R
# Interface languages. English texts are written in the code and serve as the
# keys; translations are in translations/<language>.json ("English": "...").
#
# Three kinds of text:
#   1. The page as it is built (labels, buttons, headings, hints) is always in
#      English; the browser replaces the texts found in the dictionary
#      (LANGUAGE_JS), so switching the language keeps all entered values.
#   2. Texts made by the server while the app runs go through tr(). They follow
#      the language of the session: reactives and outputs calling tr() are
#      recalculated when the language changes.
#   3. Results (instructions, warnings) are calculated in every language at
#      once (in_every_language()), so saved results change language as well;
#      localized() picks the version to show.
#
# Texts of the built-in buffer recipes are data the user may edit: tr_data()
# translates them only while they are unchanged. Names of substances, recipes
# and groups, comments and units are never translated.
#
# To add a language: a file in translations/ and an entry in LANGUAGES.
# ==============================================================================

#' Languages: code -> name (also the order of the buttons)
LANGUAGES <- c(en = "English", ru = "\u0420\u0443\u0441\u0441\u043a\u0438\u0439")
DEFAULT_LANGUAGE <- "en"

#' A valid language code, the default one for anything else
valid_language <- function(x) {
  if (is.character(x) && length(x) == 1 && x %in% names(LANGUAGES)) x else DEFAULT_LANGUAGE
}

#' Read translations/<language>.json of every language but English.
#' @param roots where to look for the folder (the app runs from the project
#'   folder, the tests from tests/testthat)
#' @return named list: language -> named character vector (English -> translation)
load_translations <- function(roots = c(".", file.path("..", ".."))) {
  codes <- setdiff(names(LANGUAGES), "en")
  stats::setNames(lapply(codes, function(code) {
    paths <- file.path(roots, "translations", paste0(code, ".json"))
    path <- paths[file.exists(paths)]
    if (length(path) == 0) {
      message("No translation file for language '", code, "'.")
      return(character(0))
    }
    unlist(jsonlite::read_json(path[1]))
  }), codes)
}

TRANSLATIONS <- load_translations()

# --- Language in use ------------------------------------------------------------

# Language set by with_language(); it goes before the one of the session
language_override <- new.env(parent = emptyenv())
language_override$code <- NULL

#' Run code in a given language
with_language <- function(code, expr) {
  old <- language_override$code
  language_override$code <- code
  on.exit(language_override$code <- old)
  force(expr)
}

#' Language of the running session (English outside of one, e.g. when the
#' page is built). Inside a reactive it is a reactive dependency.
current_language <- function() {
  if (!is.null(language_override$code)) return(language_override$code)
  session <- shiny::getDefaultReactiveDomain()
  language <- if (!is.null(session)) session$userData$language
  if (is.null(language)) return(DEFAULT_LANGUAGE)
  tryCatch(language(), error = function(e) shiny::isolate(language()))
}

# --- Translating ------------------------------------------------------------------

#' Translate a text into the language in use.
#' @param text English text (vectorised; names are kept); a text without a
#'   translation is returned as it is
#' @param ... values for the {placeholders} of the text
tr <- function(text, ...) {
  code <- current_language()
  if (code != "en" && length(text) > 0) {
    hit <- unname(TRANSLATIONS[[code]][match(text, names(TRANSLATIONS[[code]]))])
    text[!is.na(hit)] <- hit[!is.na(hit)]
  }
  args <- list(...)
  if (length(args) == 0) text else fill_placeholders(text, args)
}

#' Replace {name} by args$name. All of them in one pass: braces inside a
#' value (e.g. in a name typed by the user) are left alone.
fill_placeholders <- function(text, args) {
  values <- vapply(args, function(a) paste(as.character(a), collapse = ""), character(1))
  found <- gregexpr("\\{[a-z0-9_]+\\}", text)
  regmatches(text, found) <- lapply(regmatches(text, found), function(m) {
    v <- unname(values[gsub("[{}]", "", m)])
    ifelse(is.na(v), m, v)
  })
  text
}

#' Translate the labels of a choices vector (label = value)
tr_choices <- function(choices) {
  names(choices) <- tr(names(choices))
  choices
}

#' Translate the column names of a table
tr_columns <- function(df) {
  names(df) <- tr(names(df))
  df
}

#' Translate a text stored in the database if it is a built-in one
tr_data <- function(text) tr(text)

# --- Results in every language ----------------------------------------------------

#' Calculate a result in every language. The language in use goes first, so
#' that an error is reported in it.
#' @param make function() returning the result (a list)
#' @return the English result with the field `versions` (language -> result)
in_every_language <- function(make) {
  codes <- unique(c(current_language(), names(LANGUAGES)))
  versions <- stats::setNames(lapply(codes, function(code) with_language(code, make())), codes)
  c(versions[["en"]], list(versions = versions))
}

#' A result in the language in use, with the fields added to it later
#' (memory id, time, dilution series)
localized <- function(r) {
  version <- r$versions[[current_language()]]
  if (is.null(version)) return(r)
  c(version, r[setdiff(names(r), c(names(version), "versions"))])
}

# --- Page ---------------------------------------------------------------------------

#' EN | RU buttons for the right end of the navigation bar
language_switch <- function() {
  tags$div(class = "btn-group btn-group-sm language-switch", role = "group",
           title = paste(c("Language", "\u042f\u0437\u044b\u043a"), collapse = " / "),
    lapply(names(LANGUAGES), function(code) {
      tags$button(type = "button", class = "btn btn-outline-light", `data-language` = code,
                  lang = code, `aria-label` = LANGUAGES[[code]], toupper(code))
    }))
}

LANGUAGE_CSS <- "
.navbar > .container-fluid > .language-switch { flex: 0 0 auto; margin-left: 0.5rem; }
.language-switch .btn { padding: 0.1rem 0.45rem; font-size: 0.8rem; }
@media (max-width: 1199.98px) {
  .navbar > .container-fluid > .language-switch { order: 1; margin-left: auto; margin-right: 0.5rem; }
  .navbar > .container-fluid > .navbar-toggler { order: 2; }
  .navbar > .container-fluid > .navbar-collapse { order: 3; }
}
"

#' Put the language buttons at the right end of a navbarPage()
add_language_switch <- function(page) {
  htmltools::tagQuery(page)$find("nav.navbar > .container-fluid")$append(language_switch())$allTags()
}

# Client side. The texts of the page are collected once, before Shiny starts,
# while they are still the English ones from the code; content rendered later
# by the server is translated there. Lists (selectize) keep their options in
# an object of their own, which is updated separately.
LANGUAGE_JS <- "
(function() {
  var DICT = __DICT__, language = 'en';
  var texts = [], attributes = [], lists = [], placeholders = [];

  function key(s) {
    var k = (s || '').replace(/\\s+/g, ' ').trim();
    for (var code in DICT) if (Object.prototype.hasOwnProperty.call(DICT[code], k)) return k;
    return null;
  }
  function translate(k) {
    var d = DICT[language];
    return d && Object.prototype.hasOwnProperty.call(d, k) ? d[k] : k;
  }

  function collect() {
    var walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT), node, k;
    while ((node = walker.nextNode())) {
      if (/^(SCRIPT|STYLE)$/.test(node.parentNode.nodeName)) continue;
      if ((k = key(node.nodeValue)) === null) continue;
      texts.push({node: node, key: k, before: node.nodeValue.match(/^\\s*/)[0],
                  after: node.nodeValue.match(/\\s*$/)[0]});
    }
    ['placeholder', 'title', 'aria-label'].forEach(function(name) {
      document.body.querySelectorAll('[' + name + ']').forEach(function(el) {
        if ((k = key(el.getAttribute(name))) !== null) {
          attributes.push({el: el, name: name, key: k});
        }
      });
    });
    document.body.querySelectorAll('select').forEach(function(el) {
      var list = {el: el, options: {}, empty: null};
      Array.prototype.forEach.call(el.options, function(o) {
        if ((k = key(o.text)) === null) return;
        if (o.value === '') list.empty = k;
        else list.options[o.value] = {key: k, shown: o.text};
      });
      if (list.empty !== null || Object.keys(list.options).length) lists.push(list);
    });
    // placeholders of the lists are in the settings Shiny reads from a script tag
    document.body.querySelectorAll('script[data-for]').forEach(function(el) {
      try { k = key(JSON.parse(el.textContent).placeholder); } catch (e) { k = null; }
      if (k !== null) placeholders.push({el: el, key: k});
    });
  }

  function setPlaceholder(el, k) {
    if (!el || !el.selectize) return;
    el.selectize.settings.placeholder = translate(k);
    el.selectize.updatePlaceholder();
  }

  function apply() {
    texts.forEach(function(t) { t.node.nodeValue = t.before + translate(t.key) + t.after; });
    attributes.forEach(function(a) { a.el.setAttribute(a.name, translate(a.key)); });
    lists.forEach(function(list) {
      var s = list.el.selectize;
      Object.keys(list.options).forEach(function(value) {
        var o = list.options[value], text = translate(o.key);
        // options replaced by the server meanwhile are left alone
        if (s && s.options[value] && s.options[value][s.settings.labelField] === o.shown) {
          var data = Object.assign({}, s.options[value]);
          data[s.settings.labelField] = text;
          s.updateOption(value, data);
        }
        o.shown = text;
      });
      if (list.empty !== null) setPlaceholder(list.el, list.empty);
    });
    placeholders.forEach(function(p) {
      var settings = JSON.parse(p.el.textContent);
      settings.placeholder = translate(p.key);
      p.el.textContent = JSON.stringify(settings);
      setPlaceholder(document.getElementById(p.el.getAttribute('data-for')), p.key);
    });
    document.documentElement.lang = language;
    document.querySelectorAll('[data-language]').forEach(function(b) {
      var on = b.getAttribute('data-language') === language;
      b.classList.toggle('active', on);
      b.setAttribute('aria-pressed', on);
    });
  }

  function report() {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('app_language', language);
  }

  collect();
  language = '__LANGUAGE__';
  apply();
  document.addEventListener('click', function(e) {
    var b = e.target.closest && e.target.closest('[data-language]');
    if (!b) return;
    language = b.getAttribute('data-language');
    apply();
    report();
  });
  $(document).on('shiny:connected', function() { apply(); report(); });
})();
"

#' Script tag translating the page; goes after all other content
#' @param language language to start with
language_script <- function(language = DEFAULT_LANGUAGE) {
  # Texts with placeholders are only used by the server
  dict <- lapply(TRANSLATIONS, function(d) as.list(d[!grepl("\\{[a-z0-9_]+\\}", names(d))]))
  json <- gsub("<", "\\u003c", jsonlite::toJSON(dict, auto_unbox = TRUE), fixed = TRUE)
  js <- sub("__LANGUAGE__", valid_language(language), LANGUAGE_JS, fixed = TRUE)
  tags$script(HTML(sub("__DICT__", json, js, fixed = TRUE)))
}

#' Language of the session: starts with the saved one, follows the buttons
#' and is kept between sessions (settings.json). Call it first in the server.
language_server <- function(input, session, data_dir = "data") {
  language <- reactiveVal(valid_language(load_app_settings(data_dir)$language))
  session$userData$language <- language
  observeEvent(input$app_language, {
    code <- valid_language(input$app_language)
    language(code)
    settings <- load_app_settings(data_dir)
    if (!identical(valid_language(settings$language), code)) {
      settings$language <- code
      tryCatch(save_app_settings(settings, data_dir), error = function(e) {
        message("Could not save the language: ", conditionMessage(e))
      })
    }
  })
  language
}
