###___________________________________________________________________________
# Constants within the traumar package for reference in functions as helpers ----
###___________________________________________________________________________

# Create a provider group string vector to clean up code, 1ac ----
# For use in seqic_indicator_1
provider_group_1ac <- "^\\s*surgery\\s*/\\s*trauma\\s*$"

# Create a provider group string vector to clean up code, 1de ----
# For use in seqic_indicator_1
provider_group_1de <-
  paste0(
    "^\\s*(?:",
    "surgery\\s*/\\s*trauma|",
    "emergency\\s*medicine|",
    "family\\s*practice|",
    "nurse\\s*practitioner|",
    "physician\\s*assistant|",
    "surgery\\s*senior\\s*resident|",
    "hospitalist|",
    "internal\\s*medicine",
    ")\\s*$"
  )

# Yes and no responses for applicable indicators ----
# Helpful for indicator 4
respond_yes_regex <- "^\\s*yes\\s*$"
respond_no_regex <- "^\\s*no\\s*$"

# Deceased/expired responses ----
# Helpful for indicator 4
deceased_expired_regex <- "^\\s*deceased\\s*/\\s*expired\\s*$"

###___________________________________________________________________________
### Set up drug-related keyword matching via regular expressions ----
###___________________________________________________________________________

# Options are consistent with the National Trauma Data Bank ----
# responses as of the 2025 release
# Define keyword vectors
drug_keywords <- c(
  "alcohol",
  "bzo",
  "benzodiazepine",
  "amp",
  "amphetamine",
  "coc",
  "cocaine",
  "thc",
  "cannabinoid",
  "cannabis",
  "opi",
  "opioid",
  "pcp",
  "phencyclidine",
  "bar",
  "barbiturate",
  "mamp",
  "methamphetamine",
  "mdma",
  "ecstasy",
  "mtd",
  "methadone",
  "tca",
  "tricyclic antidepressant",
  "oxy",
  "oxycodone",
  "none",
  "other"
)

# keywords for a positive test ----
positive_drug_keywords <- setdiff(drug_keywords, "none")

# Collapse into regular expression strings ----
drug_pattern_terms <- stringr::str_c(drug_keywords, collapse = "|")
positive_drug_pattern_terms <- stringr::str_c(
  positive_drug_keywords,
  collapse = "|"
)

# Final patterns (case-insensitive, non-capturing) ----
drug_pattern <- sprintf(
  "^\\s*(?:%s)\\s*$",
  drug_pattern_terms
)
positive_drug_pattern <- sprintf(
  "^\\s*(?:%s)\\s*$",
  positive_drug_pattern_terms
)

# Get vector of transport methods as strings that will not be included ----
# For Indicator 9
excluded_transport_methods <- paste(
  "private vehicle",
  "public vehicle",
  "walk[\\s-]in",
  "not\\s(?:known|recorded|applicable)",
  "other",
  "unknown",
  sep = "|"
)

# Create a regex from `excluded_transport_methods` ----
# For Indicator 9
excluded_transport_methods_regex <- paste0(
  "^\\s*(?:",
  excluded_transport_methods,
  ")\\s*$"
)

# NFTI positive and negative regular expressions ----
# Helpful for Indicator 10
nfti_positive_regex <- paste0(
  "^\\s*(?:",
  "positive|",
  "yes",
  ")\\s*$"
)
nfti_negative_regex <- paste0(
  "^\\s*(?:",
  "negative|",
  "no",
  ")\\s*$"
)

# Identify qualifying open long bone fracture codes ----
#
# Helpful for SEQIC Indicator 14.
#
# Included fracture groups:
#
#   - Humerus fractures: S42.2-S42.4
#   - Radius and ulna fractures: S52.*
#   - Femur fractures: S72.0-S72.4 and S72.8-S72.9
#   - Tibia and fibula fractures: S82.1-S82.6 and S82.9
#
# The regular expression identifies complete ICD-10-CM code tokens. A
# qualifying code must:
#
#   1. Begin at a word boundary,
#   2. Begin with an included long bone fracture stem,
#   3. Contain the required number of characters before the seventh-character
#      extension,
#   4. End in B or C, and
#   5. End at a word boundary.
#
# This permits qualifying codes to occur anywhere in a field containing
# multiple diagnosis codes separated by spaces, commas, semicolons, pipes,
# or other nonalphanumeric delimiters.
long_bone_fracture_pattern <-
  paste0(
    "\\b(?:",

    # Radius and ulna fractures ----
    #
    # S52 is a three-character stem and therefore requires three additional
    # characters before the seventh-character extension.
    "S52[A-Z0-9]{3}",

    "|",

    # All remaining long bone fracture groups ----
    #
    # These are four-character stems and therefore require two additional
    # characters before the seventh-character extension.
    "(?:",
    paste(
      c(
        # Humerus fractures
        "S422",
        "S423",
        "S424",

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
        "S825",
        "S826",
        "S829"
      ),
      collapse = "|"
    ),
    ")[A-Z0-9]{2}",

    # Qualifying open-fracture seventh-character extensions ----
    ")[BC]\\b"
  )

# Identify major traumatic amputation diagnosis codes ----
#
# Helpful for SEQIC Indicator 14.
#
# Included traumatic amputation groups:
#
#   - Shoulder and upper arm: S48.*
#   - Forearm: S58.*
#   - Hip and thigh: S78.*
#   - Lower leg: S88.*
#
# The regular expression identifies complete ICD-10-CM code tokens. A
# qualifying code must:
#
#   1. Begin at a word boundary,
#   2. Begin with S48, S58, S78, or S88,
#   3. Contain three additional alphanumeric characters,
#   4. End in A, indicating an initial encounter, and
#   5. End at a word boundary.
#
# This permits qualifying codes to occur anywhere in a field containing
# multiple diagnosis codes separated by spaces, commas, semicolons, pipes,
# or other nonalphanumeric delimiters.
major_traumatic_amputation_pattern <-
  paste0(
    "\\b(?:",
    paste(
      c(
        # Shoulder and upper arm amputations
        "S48",

        # Forearm amputations
        "S58",

        # Hip and thigh amputations
        "S78",

        # Lower leg amputations
        "S88"
      ),
      collapse = "|"
    ),
    ")[A-Z0-9]{3}A\\b"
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
