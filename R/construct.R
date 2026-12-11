# Internal constructors
#
# S7's constructors check the parent object and validate every property of the
# objects they create, which takes ~100us per object (~250us for a mixtime) and
# dominates the time of operations on short vectors. These internal
# constructors build the same objects directly, for internal code creating
# objects from values it has already checked. User-facing constructors keep
# S7's full validation.
#
# Objects are created by copying the attributes of an empty object of their
# class (its template, made once with the class's S7 constructor) and then
# setting their properties as attributes, which is how S7 stores them. Every
# object made here is identical() to the one S7's constructor would give.

# An object of `class` created by calling its constructor with no arguments,
# made once per class (and again if the class is redefined, e.g. by
# pkgload::load_all()). NULL if the constructor needs arguments.
S7_template <- function(class) {
  key <- paste0(attr(class, "package", exact = TRUE), "::", attr(class, "name", exact = TRUE))
  entry <- .S7_template_cache[[key]]
  if (is.null(entry) || !identical(entry$class, class)) {
    entry <- list(class = class, object = tryCatch(class(), error = function(e) NULL))
    .S7_template_cache[[key]] <- entry
  }
  entry$object
}
.S7_template_cache <- new.env(parent = emptyenv())

# Attributes of an S7 object that identify its class, rather than its data or
# properties.
S7_class_attrs <- c("class", "_S7_version", "_S7_class")

# A time vector (`class`, one of the mt_time classes) of `data` measured in
# `chronon`, and for cyclical classes within `cycle`. This applies the checks
# of the classes' validators, which are cheap, so it can be used wherever
# these are created; only S7's own construction overhead is skipped.
new_mt_time <- function(data = integer(), chronon, cycle = NULL, class = mt_linear) {
  if (!is.numeric(data)) {
    cli::cli_abort("{.var data} must be an integer or double vector.", call = NULL)
  }
  check_time_granule(chronon, "chronon")
  attrs <- attributes(S7_template(class))
  has_cycle <- !is.null(attrs$cycle)
  if (has_cycle) check_time_granule(cycle, "cycle")

  # A free value has no instant to localise, so its granules never carry a tz
  # (as in mt_cyclical_free()'s constructor).
  if (identical(class, mt_cyclical_free)) {
    chronon <- granule_drop_tz(chronon)
    cycle <- granule_drop_tz(cycle)
  }
  attrs$chronon <- chronon
  if (has_cycle) attrs$cycle <- cycle

  # Like S7, keep the other attributes of `data` (e.g. names), but not those of
  # a time vector it may already be.
  data_attrs <- attributes(data)
  data_attrs <- data_attrs[setdiff(names(data_attrs), c(S7_class_attrs, "chronon", "cycle"))]
  attributes(data) <- c(attrs, data_attrs)
  data
}

check_time_granule <- function(x, arg) {
  if (!inherits(x, "mixtime::mt_unit")) {
    cli::cli_abort("{.var {arg}} must be a time granule object, not {.obj_type_friendly {x}}.", call = NULL)
  }
  if (length(attr(x, "n", exact = TRUE)) != 1L) {
    cli::cli_abort("{.var {arg}} must wrap a single time granule (its `@n` must be length 1).", call = NULL)
  }
}

# A time granule of a unit `class` (e.g. a node of a chronon graph) with size
# `n` and, if given, the `calendar` (an mt_calendar, its identifier or NULL).
# Other properties (e.g. `tz`) take their defaults, as with `class(n)`.
new_granule <- function(class, n = 1L, calendar) {
  out <- S7_template(class)
  if (is.null(out)) {
    return(if (missing(calendar)) class(n) else class(n, calendar = calendar))
  }
  attr(out, "n") <- granule_n_normalise(n)
  if (!missing(calendar)) {
    attr(out, "calendar") <- calendar_id(calendar)
  }
  out
}

# A mixtime of the time vectors `x` (a list), ordered by the index `i`. The
# parts must be valid mt_time vectors.
new_mixtime_parts <- function(x = list(), i = seq_len(sum(list_sizes(x)))) {
  vecvec::new_vecvec(x, i, class = class_mixtime)
}
