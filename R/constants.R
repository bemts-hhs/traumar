###___________________________________________________________________________
# Constants within the traumar package for reference in functions as helpers ----
###___________________________________________________________________________

# Identify diagnosis codes ----
# corresponding to long bone fractures included in
# the SEQIC definition for Indicator 14. The regular expression is built from
# ICD-10-CM code stems representing:

#   - Humerus fractures (S42.0, S42.2-S42.4)
#   - Radius and ulna fractures (S52.*)
#   - Femur fractures (S72.0-S72.4, S72.8-S72.9)
#   - Tibia and fibula fractures (S82.1-S82.4, S82.6, S82.9)

# The pattern is anchored at the beginning of the diagnosis code to ensure
# that only fracture codes beginning with one of the approved stems are
# matched.
long_bone_stems <- paste0(
  "^(",
  paste(
    c(
      # Humerus fractures
      "S420",
      "S422",
      "S423",
      "S424",

      # Radius and ulna fractures
      "S52",

      # Femur fractures
      "S720",
      "S721",
      "S722",
      "S723",
      "S724",
      "S728",
      "S729",

      # Tibia and fibula fractures
      "S821",
      "S822",
      "S823",
      "S824",
      "S826",
      "S829"
    ),
    collapse = "|"
  ),
  ")"
)

# Nonlinear interval construction error ----
#
# Used when nonlinear probability-of-survival intervals cannot be generated.
# This typically occurs when the supplied Ps distribution lacks sufficient
# dispersion, does not exceed one or more threshold values, or otherwise
# cannot support the requested nonlinear binning strategy.
#
# This message is intentionally reused across multiple interval-generation
# failure points because the recommended user actions are the same regardless
# of the specific internal failure condition.
interval_error <- c(
  "Unable to construct nonlinear survival-probability intervals.",
  "i" = "The supplied {.var Ps_col} values do not contain sufficient dispersion to support nonlinear binning.",
  "v" = "Examine the distribution of {.var Ps_col}.",
  "v" = "Consider adjusting {.var threshold_1} and {.var threshold_2}.",
  "v" = "Try reducing {.var divisor1} and {.var divisor2} to create fewer, broader bins.",
  "v" = "Increasing the sample size may improve interval construction."
)
