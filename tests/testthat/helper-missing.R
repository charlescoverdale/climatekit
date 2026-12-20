# Most unit tests check an index's arithmetic on a few days of data, which
# the completeness rule (more than 15 missing days in a year, or 3 in a
# month, makes the period NA) would turn into NA. Those tests opt out of
# the rule with this helper; the rule itself is tested in
# test-completeness.R and test-precipitation.R.
local_ignore_missing <- function(env = parent.frame()) {
  withr::local_options(climatekit.missing = "ignore", .local_envir = env)
}
