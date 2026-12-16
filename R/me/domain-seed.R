# Suggested institution names for well-known e-mail domains. scripts/domain-worklist.R uses them to
# pre-fill new rows of data/reference/domain-institutions.csv; the person maintaining that file
# reviews and edits them there, and the file always wins. A domain also covers its subdomains.
# who.int and personal mail providers are handled in R/me/me-calc.R and are not listed.

domain_institution_seed <- tibble::tribble(
  ~domain,                 ~institution,
  # Public health agencies
  "cdc.gov",               "US Centers for Disease Control and Prevention",
  "nih.gov",               "US National Institutes of Health",
  "africacdc.org",         "Africa CDC",
  "ecdc.europa.eu",        "European Centre for Disease Prevention and Control",
  "ukhsa.gov.uk",          "UK Health Security Agency",
  "rki.de",                "Robert Koch Institute",
  "rivm.nl",               "RIVM",
  "fhi.no",                "Norwegian Institute of Public Health",
  "folkhalsomyndigheten.se", "Public Health Agency of Sweden",
  "phac-aspc.gc.ca",       "Public Health Agency of Canada",
  "pasteur.fr",            "Institut Pasteur",
  "inserm.fr",             "Inserm",
  "fiocruz.br",            "Fiocruz",
  "icddrb.org",            "icddr,b",
  "swisstph.ch",           "Swiss TPH",
  # Universities
  "ox.ac.uk",              "University of Oxford",
  "cam.ac.uk",             "University of Cambridge",
  "imperial.ac.uk",        "Imperial College London",
  "ucl.ac.uk",             "University College London",
  "lshtm.ac.uk",           "London School of Hygiene & Tropical Medicine",
  "ed.ac.uk",              "University of Edinburgh",
  "jhu.edu",               "Johns Hopkins University",
  "jhsph.edu",             "Johns Hopkins University",
  "harvard.edu",           "Harvard University",
  "stanford.edu",          "Stanford University",
  "yale.edu",              "Yale University",
  "columbia.edu",          "Columbia University",
  "upenn.edu",             "University of Pennsylvania",
  "washington.edu",        "University of Washington",
  "emory.edu",             "Emory University",
  "unige.ch",              "University of Geneva",
  "nus.edu.sg",            "National University of Singapore",
  # International organizations and foundations
  "unicef.org",            "UNICEF",
  "undp.org",              "UNDP",
  "fao.org",               "FAO",
  "worldbank.org",         "World Bank",
  "paho.org",              "Pan American Health Organization",
  "gatesfoundation.org",   "Gates Foundation",
  "wellcome.org",          "Wellcome",
  "wellcome.ac.uk",        "Wellcome",
  "msf.org",               "M\u00e9decins Sans Fronti\u00e8res",
  "ifrc.org",              "IFRC"
)
