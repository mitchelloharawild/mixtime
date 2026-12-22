# Package index

## Linear Time Representations

Functions to create and work with linear time

### Linear Time Vectors

The general function for creating linear time representations

- [`linear_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time.md)
  : Linear time points

### Linear Time Helpers

Convenience functions for common linear time representations

- [`year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  [`yearquarter()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  [`yearmonth()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  [`yearweek()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  [`date()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  [`datetime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/linear_time_helpers.md)
  : Linear time helper functions

## Cyclical Time Representations

Functions to create and work with cyclical time

### Cyclical Time Vectors

The general function for creating cyclical time representations

- [`cyclical_time()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time.md)
  : Cyclical time points

### Cyclical Time Helpers

Convenience functions for common cyclical time representations

- [`month_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  [`day_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  [`day_of_month()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  [`time_of_day()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  [`day_of_week()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  [`week_of_year()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/cyclical_time_helpers.md)
  : Cyclical time helpers

## Time Duration Representations

Functions to create and work with time durations

### Time Duration Vectors

The general function for creating time durations

- [`duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration.md)
  : Duration vectors

### Time Duration Helpers

Convenience functions for common time durations

- [`years()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`quarters()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`months()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`weeks()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`days()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`hours()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`minutes()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`seconds()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  [`milliseconds()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/duration_helpers.md)
  : Duration helper functions

## Time Manipulation

Functions for manipulating and transforming time vectors.

- [`seq(`*`<mixtime::mixtime>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/seq.mixtime.md)
  [`seq(`*`<mixtime::mt_time>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/seq.mixtime.md)
  : Generate sequences of mixtime values
- [`time_shift()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_shift.md)
  : Shift time points by a duration
- [`time_gaps()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_gaps.md)
  [`time_is_ordered()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_gaps.md)
  : Find gaps in time
- [`mean(`*`<mixtime::mixtime>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-summary.md)
  [`quantile(`*`<mixtime::mixtime>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-summary.md)
  [`median(`*`<mixtime::mixtime>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-summary.md)
  [`summary(`*`<mixtime::mixtime>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-summary.md)
  : Averages and quantiles of time
- [`time_round()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md)
  [`time_ceiling()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md)
  [`time_floor()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_round.md)
  : Round, floor and ceiling transformations for time objects

### Comparison operators

Methods for comparing time vectors.

- [`` `==`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  [`` `!=`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  [`` `<`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  [`` `<=`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  [`` `>`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  [`` `>=`( ``*`<mt_linear>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_linear-compare.md)
  :

  Comparison operators for linear time (`mt_linear`)

- [`` `==`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  [`` `!=`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  [`` `<`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  [`` `<=`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  [`` `>`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  [`` `>=`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-compare.md)
  :

  Comparison operators for durations (`mt_duration`)

- [`` `==`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  [`` `!=`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  [`` `<`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  [`` `<=`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  [`` `>`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  [`` `>=`( ``*`<mt_cyclical>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical-compare.md)
  :

  Comparison operators for cyclical time (`mt_cyclical`)

- [`` `==`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  [`` `!=`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  [`` `<`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  [`` `<=`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  [`` `>`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  [`` `>=`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-compare.md)
  :

  Comparison operators for underspecified cyclical time
  (`mt_cyclical_free`)

- [`` `%p%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%pi%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%m%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%mi%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%o%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%oi%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%s%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%si%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%d%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%di%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%f%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  [`` `%fi%` ``](https://pkg.mitchelloharawild.com/mixtime/dev/reference/allen-interval-algebra.md)
  : Allen's interval algebra for time vectors

- [`xtfrm()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-order.md)
  [`sort()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime-order.md)
  : Ordering of mixtime vectors

### Arithmetic operators

Methods for shifting time points and combining durations.

- [`` `+`( ``*`<mt_time>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-arithmetic.md)
  [`` `-`( ``*`<mt_time>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-arithmetic.md)
  :

  Arithmetic for time points (`mt_time`)

- [`` `+`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-arithmetic.md)
  [`` `-`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-arithmetic.md)
  [`` `*`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-arithmetic.md)
  [`` `/`( ``*`<mt_duration>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_duration-arithmetic.md)
  :

  Arithmetic for durations (`mt_duration`)

- [`` `+`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-arithmetic.md)
  [`` `-`( ``*`<mt_cyclical_free>`*`)`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_cyclical_free-arithmetic.md)
  :

  Arithmetic for underspecified cyclical time (`mt_cyclical_free`)

### Time Components

Functions for extracting and referring to linear and cyclical components
of time.

- [`time_components()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_components.md)
  : Extract linear and cyclical time components
- [`time_compose()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_compose.md)
  : Compose a linear time vector from linear and cyclical components
- [`lin()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  [`cyc()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  [`dur()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/component_helpers.md)
  : Linear, cyclical and duration component helpers

## Parsing and Formatting Time

Functions for converting between character strings and time vectors.

- [`time_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_parse.md)
  : Parse text into time points or durations
- [`format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/format.mt_time.md)
  : Format mixtime vectors

## Calendar Systems

Calendar systems are composed of their associated time units. These
define how time is divided and measured in different calendar systems.

### Gregorian Calendar System

The standard civil calendar system with years, quarters, months, days,
and sub-day units.

- [`cal_gregorian`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_gregorian.md)
  : Gregorian time unit classes

### ISO 8601 Calendar System

The ISO 8601 week date calendar system with ISO years and weeks.

- [`cal_isoweek`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_isoweek.md)
  : ISO 8601 time unit classes

### Symmetry454 Calendar System

The Symmetry454 calendar system with years, months, weeks, and days.

- [`cal_sym454`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_sym454.md)
  : Symmetry454 time unit classes

### Custom Calendars

Functions for creating custom calendar systems

- [`new_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_calendar.md)
  : Create a new calendar

## Time Systems

Time systems define when the boundary of a day occurs and how a day is
divided into time units. These can be combined with calendar systems to
create custom time representations.

### Civil Time System

The civil time system where each day begins at midnight on the 24-hour
clock in a specific time zone.

- [`cal_time_civil`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_time_civil.md)
  : Civil time unit classes

### Solar Time Systems

Solar time systems where day boundaries are defined by solar events
(sunrise, noon, or sunset) at specific geographic locations.

- [`cal_time_solar_transit`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_time_solar.md)
  [`cal_time_solar`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_time_solar.md)
  : Solar time unit classes

### Lunar Time System

The lunar time system where each month begins at the new moon, with day
boundaries defined by lunar events.

- [`cal_time_lunar_synodic`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_time_lunar.md)
  [`cal_time_lunar`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/calendar_time_lunar.md)
  : Lunar time unit classes

## Time Attributes

Functions for working with attributes of time granules, such as
timezones or locations.

### Timezones

Functions for working with timezones and timezone information

- [`tz_name()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_name.md)
  : Extract timezone from an object
- [`tz_offset()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_offset.md)
  : Get timezone offset
- [`tz_abbreviation()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_abbreviation.md)
  : Get timezone abbreviation
- [`tz_transitions()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/tz_transitions.md)
  : Get timezone transitions

### Locations

Functions for working with geographic locations and their associated
information

- [`loc_latitude()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime_location.md)
  [`loc_longitude()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime_location.md)
  [`loc_altitude()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime_location.md)
  : Extract locations from an object

## Mixtime Objects

Functions for creating and working with mixtime objects that can contain
multiple time granularities.

- [`mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mixtime.md)
  : Create a mixtime vector
- [`new_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_mixtime.md)
  : Constructor for mixtime vectors
- [`class_mixtime`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/class_mixtime.md)
  : Base S7 class for mixtime vector objects
- [`as_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/as_mixtime.md)
  : Convert a time class into a mixtime
- [`is_mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_mixtime.md)
  : Check if an object is a mixtime
- [`time_is_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
  [`time_is_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
  [`time_is_cyclical_free()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
  [`time_is_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/is_time.md)
  : Check the time type of values
- [`time_is_determinate_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_determinate_at.md)
  : Test whether time is determinate at a granule's precision
- [`time_is_complete_at()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_is_complete_at.md)
  : Test whether a granule is completed at a time point
- [`chronon_glb()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  [`chronon_glb.mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  [`chronon_lub()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  [`chronon_lub.mixtime()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  [`chronon_common()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_glb.md)
  **\[deprecated\]** : Find the finest or coarsest common chronon of a
  time object

### Mixtime Accessors

Functions for accessing the components of mixtime objects.

- [`time_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_calendar.md)
  : Obtain the calendar of a time object
- [`time_chronon()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_chronon.md)
  : Obtain the chronon of a time object
- [`time_domain()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md)
  [`time_is_discrete()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md)
  [`time_is_continuous()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_domain.md)
  : Identify the domain of time
- [`time_mode()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_mode.md)
  : Identify the mode of time
- [`time_cycle()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/time_cycle.md)
  : Obtain the cycle of a time object

## Extensibility methods

These low-level functions define the relationships and labels between
time units. Adding S7 methods for them allow the creation of custom time
units and calendars.

### Time units and calendars

- [`new_time_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_time_unit.md)
  : Create a new time unit class
- [`new_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_calendar.md)
  : Create a new calendar
- [`mt_calendar()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_calendar.md)
  : Base S7 class for calendars
- [`mt_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md)
  [`mt_loc_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md)
  [`mt_tz_unit()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_unit.md)
  : Base S7 class for creating new time units
- [`mt_cyclical_free()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/mt_time-class.md)
  : Time vector classes

### Calendar arithmetic

- [`chronon_cardinality()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality.md)
  : Cardinality between time granules
- [`chronon_cardinality_is_fixed()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_cardinality_is_fixed.md)
  : Test whether the cardinality between time granules is fixed
- [`chronon_traverse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_traverse.md)
  : Traverse the graph of time unit relationships
- [`chronon_divmod()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_divmod.md)
  : Convert between chronons of different time granules
- [`chronon_epoch()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_epoch.md)
  : Epoch offset for chronons
- [`circsum()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/circsum.md)
  : Compute circular rolling sums

### Time labels and formatting

- [`unit_scheme()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/unit_scheme.md)
  [`unit_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/unit_scheme.md)
  : Describe a time unit's naming scheme

- [`label_scheme()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  [`linear_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  [`cyclical_labels()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_scheme.md)
  : Describe a granule's label scheme

- [`linear_labels_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)
  [`cyclical_labels_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)
  [`linear_labels_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)
  [`cyclical_labels_parse()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/label_format.md)
  : Render and parse a granule's labels

- [`vocab_table()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/vocab_table.md)
  :

  Build a `vocab` function from a plain name table

- [`chronon_format_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format.md)
  [`chronon_format_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format.md)
  [`chronon_format_duration()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format.md)
  : Default formatting strings for chronons

- [`chronon_format_attr()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_format_attr.md)
  : Default formatting strings for chronon attributes

- [`parse_format()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/parse_format.md)
  : Candidate format strings for parsing time

- [`chronon_parse_linear()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_parse.md)
  [`chronon_parse_cyclical()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/chronon_parse.md)
  : Default parsing format strings for chronons

### Convenience function factories

- [`new_cyclical_time_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_cyclical_time_fn.md)
  : Cyclical time function factory
- [`new_linear_time_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_linear_time_fn.md)
  : Linear time function factory
- [`new_duration_fn()`](https://pkg.mitchelloharawild.com/mixtime/dev/reference/new_duration_fn.md)
  : Duration function factory
