################################################################################
# Setup Script - REFINED VERSION (Precise Drug Terms Only)
# UPDATED: Black & white theme, larger font sizes throughout
################################################################################

# Package installation and loading

packages_needed <- c(
  "rentrez", "XML", "dplyr", "tidyr", "stringr", "forcats", "purrr", "tibble",
  "ggplot2", "scales", "tidytext", "ggalluvial", "igraph", "ggraph",
  "RColorBrewer", "textmineR", "topicmodels", "ggrepel", "gt",
  "DiagrammeR", "DiagrammeRsvg", "rsvg"
)

for (package in packages_needed) {
  if (!requireNamespace(package, quietly = TRUE)) {
    install.packages(package)
  }
  library(package, character.only = TRUE)
}

cat("  Packages loaded\n")

# ── Visualization theme: BLACK & WHITE, large fonts ──────────────────────────

theme_pd <- function() {
  theme_classic(base_size = 16) +          # base_size bumped from 14 → 16
    theme(
      # Titles & subtitles
      plot.title    = element_text(face = "bold", size = 22, hjust = 0.5,
                                   colour = "black"),
      plot.subtitle = element_text(size = 15, hjust = 0.5, colour = "grey25"),

      # Axes
      axis.title    = element_text(face = "bold", size = 16, colour = "black"),
      axis.text     = element_text(size = 14, colour = "black"),
      axis.line     = element_line(colour = "black"),
      axis.ticks    = element_line(colour = "black"),

      # Facet strips
      strip.text    = element_text(face = "bold", size = 15, colour = "black"),
      strip.background = element_rect(fill = "grey90", colour = "black"),

      # Legend
      legend.position    = "bottom",
      legend.title       = element_text(face = "bold", size = 14),
      legend.text        = element_text(size = 13),
      legend.key         = element_rect(fill = "white", colour = "black"),

      # Grid & background
      panel.grid.major   = element_line(colour = "grey85"),
      panel.grid.minor   = element_blank(),
      panel.background   = element_rect(fill = "white", colour = NA),
      plot.background    = element_rect(fill = "white", colour = NA)
    )
}

# ── B&W colour palettes (shapes/linetype differentiate instead of hue) ───────

# Study type: distinct greyscale shades
study_colors <- c(
  "Clinical" = "black",
  "In vitro" = "grey55",
  "In vivo"  = "grey20"
)

# Study type line types (for line plots)
study_linetypes <- c(
  "Clinical" = "solid",
  "In vitro" = "dashed",
  "In vivo"  = "dotdash"
)

# Category fills: greyscale
category_colors <- c(
  "drug"        = "grey20",
  "delivery"    = "grey55",
  "formulation" = "grey80"
)

# ── Helper: save plot ─────────────────────────────────────────────────────────

save_plot <- function(plot, filename, width = 10, height = 6) {
  ggsave(
    file.path(OUTPUT_DIR, filename),
    plot,
    width  = width,
    height = height,
    dpi    = 300,
    bg     = "white"
  )
}

# ── Helper: normalize term ────────────────────────────────────────────────────

normalize_term <- function(word) {
  normalization_dict <- c(
    "nanoparticles"  = "nanoparticle",
    "nanocarriers"   = "nanoparticle",
    "nanocapsules"   = "nanocapsule",
    "nanogels"       = "nanoparticle",
    "nanoemulsions"  = "nanoparticle",
    "nanovesicles"   = "nanoparticle",
    "liposomes"      = "liposome",
    "micelles"       = "micelle",
    "microspheres"   = "microsphere",
    "hydrogels"      = "hydrogel",
    "patches"        = "patch",
    "implants"       = "implant",
    "encapsulated"   = "encapsulation",
    "encapsulating"  = "encapsulation",
    "injection"      = "injectable",
    "injections"     = "injectable"
  )
  if (word %in% names(normalization_dict)) {
    return(normalization_dict[word])
  } else {
    return(word)
  }
}

# ── Helper: assign category ───────────────────────────────────────────────────

assign_category <- function(word) {

  drug_terms <- c(
    # Levodopa formulations
    "levodopa", "l-dopa", "carbidopa", "benserazide",
    # COMT inhibitors
    "entacapone", "tolcapone", "opicapone",
    # MAO-B inhibitors
    "rasagiline", "selegiline", "safinamide",
    # Dopamine agonists
    "pramipexole", "ropinirole", "rotigotine", "apomorphine",
    "bromocriptine", "cabergoline", "pergolide", "piribedil",
    # NMDA antagonist
    "amantadine",
    # Anticholinergics
    "trihexyphenidyl", "benztropine", "biperiden",
    # Adenosine A2A antagonist
    "istradefylline",
    # Neurotrophic factors
    "gdnf", "bdnf", "neurturin", "ntn",
    # GLP-1 agonists
    "exenatide", "liraglutide", "semaglutide", "lixisenatide",
    # Antioxidants & neuroprotective
    "coq10", "ubiquinone", "creatine", "urate", "inosine",
    "curcumin", "resveratrol", "melatonin", "glutathione",
    # Gene therapy vectors (specific)
    "aav2", "aav9", "lentiviral",
    # Other experimental
    "nilotinib", "isradipine", "pioglitazone",
    "deferiprone", "deferasirox", "caffeine", "nicotine",
    # Alpha-synuclein targeting
    "prasinezumab", "cinpanemab"
  )

  vague_exclusions <- c(
    "vitamin", "gene", "viral", "vector", "coenzyme", "aav", "glp-1"
  )

  if (word %in% vague_exclusions) return("other")

  delivery_terms <- c(
    "nanoparticle", "liposome", "micelle", "microsphere",
    "hydrogel", "patch", "transdermal", "intranasal", "nasal",
    "inhalation", "oral", "implant", "injectable",
    "buccal", "sublingual", "gel", "spray"
  )

  formulation_terms <- c(
    "controlled", "extended", "sustained", "modified",
    "matrix", "polymeric", "plga", "peg", "chitosan",
    "formulation", "release", "encapsulated", "encapsulation"
  )

  if (word %in% drug_terms)        return("drug")
  else if (word %in% delivery_terms)   return("delivery")
  else if (word %in% formulation_terms) return("formulation")
  else return("other")
}

# ── Helper: drug class lookup (for ABC table annotations) ────────────────────

drug_class_lookup <- c(
  "levodopa"         = "Dopamine precursor",
  "l-dopa"           = "Dopamine precursor",
  "carbidopa"        = "Dopamine precursor",
  "benserazide"      = "Dopamine precursor",
  "entacapone"       = "COMT inhibitor",
  "tolcapone"        = "COMT inhibitor",
  "opicapone"        = "COMT inhibitor",
  "rasagiline"       = "MAO-B inhibitor",
  "selegiline"       = "MAO-B inhibitor",
  "safinamide"       = "MAO-B inhibitor",
  "pramipexole"      = "Dopamine agonist",
  "ropinirole"       = "Dopamine agonist",
  "rotigotine"       = "Dopamine agonist",
  "apomorphine"      = "Dopamine agonist",
  "bromocriptine"    = "Dopamine agonist",
  "cabergoline"      = "Dopamine agonist",
  "pergolide"        = "Dopamine agonist",
  "piribedil"        = "Dopamine agonist",
  "amantadine"       = "NMDA antagonist",
  "trihexyphenidyl"  = "Anticholinergic",
  "benztropine"      = "Anticholinergic",
  "biperiden"        = "Anticholinergic",
  "istradefylline"   = "Adenosine A2A antagonist",
  "gdnf"             = "Neurotrophic factor",
  "bdnf"             = "Neurotrophic factor",
  "neurturin"        = "Neurotrophic factor",
  "exenatide"        = "GLP-1 agonist",
  "liraglutide"      = "GLP-1 agonist",
  "semaglutide"      = "GLP-1 agonist",
  "lixisenatide"     = "GLP-1 agonist",
  "curcumin"         = "Antioxidant/Neuroprotective",
  "resveratrol"      = "Antioxidant/Neuroprotective",
  "melatonin"        = "Antioxidant/Neuroprotective",
  "glutathione"      = "Antioxidant/Neuroprotective",
  "coq10"            = "Antioxidant/Neuroprotective",
  "ubiquinone"       = "Antioxidant/Neuroprotective",
  "creatine"         = "Antioxidant/Neuroprotective",
  "nilotinib"        = "Tyrosine kinase inhibitor",
  "isradipine"       = "Calcium channel blocker",
  "pioglitazone"     = "PPAR-gamma agonist",
  "deferiprone"      = "Iron chelator",
  "deferasirox"      = "Iron chelator",
  "caffeine"         = "Adenosine antagonist",
  "nicotine"         = "Nicotinic receptor agonist",
  "prasinezumab"     = "Anti-alpha-synuclein antibody",
  "cinpanemab"       = "Anti-alpha-synuclein antibody",
  "aav2"             = "Gene therapy vector",
  "aav9"             = "Gene therapy vector",
  "lentiviral"       = "Gene therapy vector"
)

get_drug_class <- function(drug_name) {
  key <- tolower(drug_name)
  if (key %in% names(drug_class_lookup)) {
    return(drug_class_lookup[[key]])
  }
  return("Investigational agent")
}

# ── Helper: delivery system descriptive labels (for ABC table) ───────────────
# Format used in table:  "Intranasal (nose-to-brain route)"

delivery_label_lookup <- c(
  "intranasal"   = "Intranasal (nose-to-brain route)",
  "nasal"        = "Nasal (nose-to-brain route)",
  "nanoparticle" = "Nanoparticle (nanoscale colloidal carrier)",
  "liposome"     = "Liposome (phospholipid vesicle)",
  "micelle"      = "Micelle (amphiphilic self-assembly)",
  "microsphere"  = "Microsphere (micro-scale polymer sphere)",
  "hydrogel"     = "Hydrogel (injectable/implantable gel depot)",
  "patch"        = "Patch (transdermal skin patch)",
  "transdermal"  = "Transdermal (skin permeation route)",
  "inhalation"   = "Inhalation (pulmonary / airway route)",
  "oral"         = "Oral (gastrointestinal route)",
  "implant"      = "Implant (surgically placed depot)",
  "injectable"   = "Injectable (parenteral administration)",
  "buccal"       = "Buccal (oral mucosa absorption)",
  "sublingual"   = "Sublingual (under-tongue absorption)",
  "gel"          = "Gel (semi-solid topical/mucosal carrier)",
  "spray"        = "Spray (aerosolised mucosal delivery)"
)

get_delivery_label <- function(delivery_term) {
  key <- tolower(delivery_term)
  if (key %in% names(delivery_label_lookup)) {
    return(delivery_label_lookup[[key]])
  }
  return(str_to_title(delivery_term))
}

# ── Helper: formulation type descriptive labels (for ABC table) ──────────────
# Format used in table:  "Hydrogel-based formulation"

# Base formulation labels (delivery-agnostic fallback)
# Style follows professor's example: "Hydrogel-based formulation"
formulation_label_lookup <- c(
  # Specific polymer / carrier types — always unambiguous
  "hydrogel"      = "Hydrogel-based formulation",
  "plga"          = "PLGA-based nanoparticle formulation",
  "chitosan"      = "Chitosan-based mucoadhesive formulation",
  "peg"           = "PEGylated nanoparticle formulation",
  "polymeric"     = "Polymeric nanoparticle formulation",
  "liposome"      = "Liposomal vesicle formulation",
  "matrix"        = "Matrix tablet formulation",
  "encapsulation" = "Nanoencapsulated drug formulation",
  "encapsulated"  = "Nanoencapsulated drug formulation",
  "formulation"   = "Optimised solid dispersion formulation",
  # Release-kinetic terms — context-dependent (see get_formulation_label below)
  "controlled"    = "Controlled-release tablet formulation",
  "extended"      = "Extended-release matrix tablet formulation",
  "sustained"     = "Sustained-release microparticle formulation",
  "modified"      = "Modified-release polymer coating formulation",
  "release"       = "Controlled-release polymer formulation"
)

# Delivery-route-specific overrides for release-kinetic terms
# When the delivery route gives us more context, we can be more precise.
# Keys are:  paste0(formulation_term, "|", delivery_term)
formulation_delivery_overrides <- c(
  # oral delivery → tablet / capsule forms
  "controlled|oral"      = "Controlled-release tablet formulation",
  "extended|oral"        = "Extended-release hydrophilic matrix tablet",
  "sustained|oral"       = "Sustained-release lipid matrix tablet",
  "modified|oral"        = "Modified-release enteric-coated capsule",
  "release|oral"         = "Controlled-release polymer matrix tablet",
  "matrix|oral"          = "Hydrophilic matrix tablet formulation",
  "polymeric|oral"       = "Oral polymeric microsphere formulation",

  # intranasal / nasal → mucoadhesive gels, in situ gels
  "controlled|intranasal" = "Mucoadhesive in situ gel formulation",
  "extended|intranasal"   = "Extended-release mucoadhesive gel formulation",
  "sustained|intranasal"  = "Sustained-release thermosensitive gel formulation",
  "modified|intranasal"   = "Modified-release nasal gel formulation",
  "release|intranasal"    = "Controlled-release nasal gel formulation",
  "controlled|nasal"      = "Mucoadhesive in situ gel formulation",
  "sustained|nasal"       = "Sustained-release thermosensitive gel formulation",
  "release|nasal"         = "Controlled-release nasal gel formulation",

  # nanoparticle delivery → nanoparticle-specific forms
  "controlled|nanoparticle" = "Controlled-release polymeric nanoparticle formulation",
  "extended|nanoparticle"   = "Extended-release lipid nanoparticle formulation",
  "sustained|nanoparticle"  = "Sustained-release solid lipid nanoparticle formulation",
  "modified|nanoparticle"   = "Surface-modified nanoparticle formulation",
  "release|nanoparticle"    = "Controlled-release PLGA nanoparticle formulation",
  "polymeric|nanoparticle"  = "PLGA polymeric nanoparticle formulation",

  # transdermal / patch → film / gel / patch forms
  "controlled|transdermal"  = "Controlled-release transdermal film formulation",
  "sustained|transdermal"   = "Sustained-release transdermal gel formulation",
  "extended|transdermal"    = "Extended-release transdermal patch formulation",
  "controlled|patch"        = "Controlled-release drug-in-adhesive patch",
  "sustained|patch"         = "Sustained-release reservoir-type patch",
  "extended|patch"          = "Extended-release matrix-type patch formulation",

  # injectable → microsphere / hydrogel depots
  "controlled|injectable"   = "Controlled-release injectable microsphere depot",
  "sustained|injectable"    = "Sustained-release injectable hydrogel depot",
  "extended|injectable"     = "Extended-release injectable PLGA microsphere",
  "release|injectable"      = "Controlled-release injectable depot formulation",

  # implant
  "controlled|implant"      = "Controlled-release polymeric implant",
  "sustained|implant"       = "Sustained-release subcutaneous implant",
  "extended|implant"        = "Extended-release biodegradable implant",

  # inhalation
  "controlled|inhalation"   = "Controlled-release dry powder inhaler formulation",
  "sustained|inhalation"    = "Sustained-release inhalable microparticle formulation",

  # liposome
  "controlled|liposome"     = "Controlled-release liposomal formulation",
  "sustained|liposome"      = "Sustained-release PEGylated liposomal formulation",

  # buccal / sublingual
  "controlled|buccal"       = "Controlled-release buccal mucoadhesive film",
  "sustained|buccal"        = "Sustained-release buccal mucoadhesive tablet",
  "controlled|sublingual"   = "Controlled-release sublingual fast-dissolving film",
  "sustained|sublingual"    = "Sustained-release sublingual tablet formulation"
)

get_formulation_label <- function(formulation_term, delivery_term = NULL) {
  f_key <- tolower(trimws(formulation_term))
  d_key <- tolower(trimws(delivery_term))

  # 1. Try delivery-specific override first (most precise)
  if (!is.null(delivery_term) && nchar(d_key) > 0) {
    combo <- paste0(f_key, "|", d_key)
    if (combo %in% names(formulation_delivery_overrides)) {
      return(formulation_delivery_overrides[[combo]])
    }
  }

  # 2. Fall back to base lookup
  if (f_key %in% names(formulation_label_lookup)) {
    return(formulation_label_lookup[[f_key]])
  }

  # 3. Generic fallback
  return(paste0(str_to_title(formulation_term), "-based formulation"))
}

# ── Helper: top terms ─────────────────────────────────────────────────────────

get_top_terms <- function(tokens, category_name, n = 9) {
  tokens %>%
    filter(category == category_name) %>%
    count(study_type, term, name = "n") %>%
    group_by(study_type) %>%
    slice_max(n, n = n, with_ties = FALSE) %>%
    ungroup()
}

cat("  Theme (B&W, large font), colors, and functions defined\n")
