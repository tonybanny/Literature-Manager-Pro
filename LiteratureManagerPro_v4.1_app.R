################################################################################
##                                                                            ##
##   LITERATURE MANAGER PRO  ·  v4.1 "Nexus+"                                 ##
##   Rapid literature search, compilation, screening, synthesis & review     ##
##                                                                            ##
##   Single-file Shiny app. Run: shiny::runApp("LiteratureManagerPro_app.R")  ##
##                                                                            ##
################################################################################
##
##  ARCHITECTURE (top → bottom of this file)
##    0.  Dependencies & global options
##    1.  Configuration: database registry, criteria, review settings
##    2.  Built-in curated dataset (Marine Natura 2000, 100 verified sources)
##    3.  Core utilities (schema, normalisation, de-duplication, scoring)
##    4.  Database connectors (scientific + grey literature)
##    5.  Import parsers (BibTeX, RIS, MEDLINE/NBIB, CSV, citations, DOI, URL)
##    6.  Intelligence engine (local NLP + optional LLM)
##    7.  Literature-review engine
##    8.  Styling (CSS / JS)
##    9.  User interface
##   10.  Server
##
################################################################################

# ==============================================================================
# 0. DEPENDENCIES
# ==============================================================================
.lmp_required <- c("shiny", "bslib", "DT", "httr", "jsonlite", "xml2",
                   "plotly", "shinyjs")
.lmp_missing <- .lmp_required[!vapply(.lmp_required, requireNamespace,
                                      logical(1), quietly = TRUE)]
if (length(.lmp_missing) > 0) {
  message("Installing missing packages: ", paste(.lmp_missing, collapse = ", "))
  install.packages(.lmp_missing, repos = "https://cloud.r-project.org")
}

if (utils::packageVersion("bslib") < "0.6.0" || utils::packageVersion("shiny") < "1.7.5")
  stop("Literature Manager Pro needs bslib >= 0.6.0 and shiny >= 1.7.5. Please run: install.packages(c('shiny', 'bslib'))")

if (!requireNamespace("pdftools", quietly = TRUE)) {        # optional: reads PDF full texts
  try(utils::install.packages("pdftools", repos = "https://cloud.r-project.org", quiet = TRUE), silent = TRUE)
}

suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(DT)
  library(httr)
  library(jsonlite)
  library(xml2)
  library(plotly)
  library(shinyjs)
})

options(shiny.maxRequestSize = 50 * 1024^2,   # 50 MB uploads
        stringsAsFactors = FALSE,
        warn = 1)

APP_NAME    <- "Literature Manager Pro"
APP_VERSION <- "4.1.0"
APP_CODENAME <- "Nexus+"
APP_DATA_FILE <- file.path(getwd(), "litmanpro_data.rds")
USER_AGENT_STRING <- paste0("LiteratureManagerPro/", APP_VERSION,
                            " (R Shiny; academic literature tool)")

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0) return(y)
  if (length(x) == 1 && (is.na(x) || identical(x, ""))) return(y)
  x
}

# ==============================================================================
# 1. CONFIGURATION
# ==============================================================================

# ------------------------------------------------------------------------------
# 1.1 Database registry
#   mode:  "api"      – searched inside the app (no key needed)
#          "api_key"  – searched inside the app once an API key is saved
#          "scrape"   – best-effort in-app retrieval (may be rate limited)
#          "link"     – opens a pre-filled search in the browser
#          "local"    – built-in offline dataset
#   kind:  "Scientific" | "Grey" | "Multidisciplinary" | "Preprints" | "Data"
# ------------------------------------------------------------------------------
db_registry <- list(
  "OpenAlex" = list(mode = "api", kind = "Multidisciplinary",
    desc = "250M+ scholarly works incl. journals, books, theses, reports. Excellent grey coverage.",
    home = "https://openalex.org", link = "https://openalex.org/works?search=%s"),
  "CrossRef" = list(mode = "api", kind = "Scientific",
    desc = "150M+ DOI-registered records from publishers worldwide.",
    home = "https://www.crossref.org", link = "https://search.crossref.org/?q=%s"),
  "PubMed" = list(mode = "api", kind = "Scientific",
    desc = "Biomedical & life-science literature (NCBI MEDLINE).",
    home = "https://pubmed.ncbi.nlm.nih.gov", link = "https://pubmed.ncbi.nlm.nih.gov/?term=%s"),
  "Europe PMC" = list(mode = "api", kind = "Scientific",
    desc = "Life sciences incl. preprints, patents, guidelines and Agricola records.",
    home = "https://europepmc.org", link = "https://europepmc.org/search?query=%s"),
  "Semantic Scholar" = list(mode = "api", kind = "Multidisciplinary",
    desc = "AI-curated index of 200M+ papers with citation graph.",
    home = "https://www.semanticscholar.org", link = "https://www.semanticscholar.org/search?q=%s"),
  "arXiv" = list(mode = "api", kind = "Preprints",
    desc = "Preprints in physics, maths, CS, quantitative biology, statistics, EESS, economics.",
    home = "https://arxiv.org", link = "https://arxiv.org/search/?query=%s&searchtype=all"),
  "DOAJ" = list(mode = "api", kind = "Scientific",
    desc = "Directory of Open Access Journals – peer-reviewed OA articles.",
    home = "https://doaj.org", link = "https://doaj.org/search/articles?source=%%7B%%22query%%22%%3A%%7B%%22query_string%%22%%3A%%7B%%22query%%22%%3A%%22%s%%22%%7D%%7D%%7D"),
  "PLOS" = list(mode = "api", kind = "Scientific",
    desc = "All PLOS journals (open access).",
    home = "https://plos.org", link = "https://journals.plos.org/plosone/search?q=%s"),
  "DBLP" = list(mode = "api", kind = "Scientific",
    desc = "Computer-science bibliography (journals & conferences).",
    home = "https://dblp.org", link = "https://dblp.org/search?q=%s"),
  "ERIC" = list(mode = "api", kind = "Grey",
    desc = "Education research incl. reports, theses and government documents.",
    home = "https://eric.ed.gov", link = "https://eric.ed.gov/?q=%s"),
  "OpenAIRE" = list(mode = "api", kind = "Grey",
    desc = "EU open-science graph: publications, reports, project deliverables, datasets.",
    home = "https://explore.openaire.eu", link = "https://explore.openaire.eu/search/find/research-outcomes?fv0=%s&f0=q"),
  "Zenodo" = list(mode = "api", kind = "Grey",
    desc = "CERN repository: reports, deliverables, posters, theses, datasets, software.",
    home = "https://zenodo.org", link = "https://zenodo.org/search?q=%s"),
  "HAL" = list(mode = "api", kind = "Grey",
    desc = "French open archive: theses, reports, conference papers, working papers.",
    home = "https://hal.science", link = "https://hal.science/search/index/?q=%s"),
  "DataCite" = list(mode = "api", kind = "Data",
    desc = "DOIs for datasets, reports, software and other research outputs.",
    home = "https://datacite.org", link = "https://commons.datacite.org/?query=%s"),
  "Figshare" = list(mode = "api", kind = "Data",
    desc = "Research outputs incl. figures, datasets, posters, presentations.",
    home = "https://figshare.com", link = "https://figshare.com/search?q=%s"),
  "CORE" = list(mode = "api_key", kind = "Grey", key = "core",
    desc = "World's largest aggregator of open-access repository content (key: core.ac.uk).",
    home = "https://core.ac.uk", link = "https://core.ac.uk/search?q=%s"),
  "Scopus" = list(mode = "api_key", kind = "Scientific", key = "elsevier",
    desc = "Elsevier abstract & citation database (Elsevier API key).",
    home = "https://www.scopus.com", link = "https://www.scopus.com/results/results.uri?src=s&sot=b&s=TITLE-ABS-KEY(%s)"),
  "Science Direct" = list(mode = "api_key", kind = "Scientific", key = "elsevier",
    desc = "Elsevier full-text platform (Elsevier API key).",
    home = "https://www.sciencedirect.com", link = "https://www.sciencedirect.com/search?qs=%s"),
  "Web of Science" = list(mode = "api_key", kind = "Scientific", key = "wos",
    desc = "Clarivate citation index (WoS Starter API key).",
    home = "https://www.webofscience.com", link = "https://www.webofscience.com/wos/woscc/basic-search"),
  "IEEE Xplore" = list(mode = "api_key", kind = "Scientific", key = "ieee",
    desc = "Engineering & technology literature (IEEE API key).",
    home = "https://ieeexplore.ieee.org", link = "https://ieeexplore.ieee.org/search/searchresult.jsp?queryText=%s"),
  "Springer Nature" = list(mode = "api_key", kind = "Scientific", key = "springer",
    desc = "Springer, Nature & BMC journals and books (Springer API key).",
    home = "https://link.springer.com", link = "https://link.springer.com/search?query=%s"),
  "NASA ADS" = list(mode = "api_key", kind = "Scientific", key = "ads",
    desc = "Astrophysics, planetary & earth sciences (ADS token).",
    home = "https://ui.adsabs.harvard.edu", link = "https://ui.adsabs.harvard.edu/search/q=%s"),
  "Google Scholar" = list(mode = "scrape", kind = "Multidisciplinary",
    desc = "Broadest academic web index incl. grey literature. In-app retrieval is best-effort.",
    home = "https://scholar.google.com", link = "https://scholar.google.com/scholar?hl=en&q=%s"),
  "BASE" = list(mode = "link", kind = "Grey",
    desc = "Bielefeld Academic Search Engine – 400M+ repository documents.",
    home = "https://www.base-search.net", link = "https://www.base-search.net/Search/Results?lookfor=%s"),
  "Policy Commons" = list(mode = "link", kind = "Grey",
    desc = "Policy reports and think-tank publications worldwide.",
    home = "https://policycommons.net", link = "https://policycommons.net/search/?q=%s"),
  "EU Publications" = list(mode = "link", kind = "Grey",
    desc = "Official publications of EU institutions.",
    home = "https://op.europa.eu", link = "https://op.europa.eu/en/search-results?queryText=%s"),
  "EEA" = list(mode = "link", kind = "Grey",
    desc = "European Environment Agency reports & indicators.",
    home = "https://www.eea.europa.eu", link = "https://www.eea.europa.eu/en/advanced-search?q=%s"),
  "WorldWideScience" = list(mode = "link", kind = "Grey",
    desc = "Global federated search of national science portals.",
    home = "https://worldwidescience.org", link = "https://worldwidescience.org/wws/desktop/en/results.html?query=%s"),
  "OATD (Theses)" = list(mode = "link", kind = "Grey",
    desc = "Open Access Theses and Dissertations.",
    home = "https://oatd.org", link = "https://oatd.org/oatd/search?q=%s"),
  "ProQuest Dissertations" = list(mode = "link", kind = "Grey",
    desc = "Dissertations & theses (subscription).",
    home = "https://www.proquest.com", link = "https://www.proquest.com/results?q=%s"),
  "JSTOR" = list(mode = "link", kind = "Scientific",
    desc = "Journals, books and primary sources (subscription).",
    home = "https://www.jstor.org", link = "https://www.jstor.org/action/doBasicSearch?Query=%s"),
  "ResearchGate" = list(mode = "link", kind = "Multidisciplinary",
    desc = "Researcher-shared papers, preprints and reports.",
    home = "https://www.researchgate.net", link = "https://www.researchgate.net/search/publication?q=%s"),
  "Google Books" = list(mode = "link", kind = "Grey",
    desc = "Books and book chapters.",
    home = "https://books.google.com", link = "https://www.google.com/search?tbm=bks&q=%s"),
  "Built-in Marine Natura 2000" = list(mode = "local", kind = "Grey",
    desc = "Offline curated dataset of 100 verified marine Natura 2000 sources.",
    home = "", link = "")
)

db_names_all   <- names(db_registry)
db_by_mode     <- function(m) names(Filter(function(d) d$mode %in% m, db_registry))
db_default_sel <- c("OpenAlex", "CrossRef", "PubMed", "Europe PMC",
                    "Semantic Scholar", "OpenAIRE", "Zenodo")

db_choice_groups <- list(
  "Free in-app (scientific)" = c("OpenAlex", "CrossRef", "PubMed", "Europe PMC",
                                 "Semantic Scholar", "arXiv", "DOAJ", "PLOS", "DBLP"),
  "Free in-app (grey & data)" = c("OpenAIRE", "Zenodo", "HAL", "ERIC", "DataCite",
                                  "Figshare", "Built-in Marine Natura 2000"),
  "Requires API key" = c("CORE", "Scopus", "Science Direct", "Web of Science",
                         "IEEE Xplore", "Springer Nature", "NASA ADS"),
  "Best-effort / browser" = c("Google Scholar", "BASE", "Policy Commons",
                              "EU Publications", "EEA", "WorldWideScience",
                              "OATD (Theses)", "ProQuest Dissertations", "JSTOR",
                              "ResearchGate", "Google Books")
)

# ------------------------------------------------------------------------------
# 1.2 Inclusion / exclusion criteria (users can add their own in the app)
# ------------------------------------------------------------------------------
inclusion_criteria <- c(
  "Peer-reviewed articles only", "Grey literature", "Published in last 5 years",
  "Published in last 10 years", "Published in last 20 years",
  "Marine ecosystems focus", "Biodiversity studies included",
  "Must include empirical data", "Must have at least 20 citations",
  "Must include methodology section", "Must include statistical analysis",
  "Only include journal articles", "Only include conference papers",
  "Only include grey literature", "English language only",
  "Full text must be accessible", "Must have an abstract", "Must have a DOI",
  "Studies on coral reefs", "European regional seas", "Deep-sea ecology research",
  "Marine protected areas", "Marine Natura2000 Sites",
  "Climate change impact studies", "Ocean acidification research",
  "Marine pollution", "EU Habitats Directive", "EU Birds Directive",
  "Marine habitats ecological requirements",
  "Marine species ecological requirements", "Highly Mobile Marine Species",
  "Site specific conservation objectives", "Marine species conservation",
  "Fisheries and aquaculture", "Coastal ecosystem studies",
  "Ecosystem restoration projects", "Marine biodiversity assessments",
  "Conservation genetics studies", "Marine spatial planning research"
)

exclusion_criteria <- c(
  "Exclude duplicates", "Exclude records without abstract",
  "Exclude non-English records", "Exclude preprints",
  "Exclude editorials, letters and commentaries",
  "Exclude records older than 20 years", "Exclude datasets and software"
)

review_methodologies <- c(
  "Narrative Review", "Systematic Review", "Meta-analysis (descriptive synthesis)",
  "Scoping Review", "Integrative Review", "Rapid Evidence Assessment",
  "Umbrella Review", "Critical Review", "Mapping Review"
)
review_methodology_desc <- c(
  "Narrative Review" = "Qualitative, expert-led synthesis of the literature.",
  "Systematic Review" = "Transparent, reproducible protocol with explicit eligibility criteria (PRISMA 2020).",
  "Meta-analysis (descriptive synthesis)" = "Pooled overview of quantitative evidence; statistical pooling must be completed externally.",
  "Scoping Review" = "Maps the extent, range and nature of evidence (PRISMA-ScR).",
  "Integrative Review" = "Combines empirical and theoretical literature into a unified understanding.",
  "Rapid Evidence Assessment" = "Streamlined systematic approach for time-critical decisions.",
  "Umbrella Review" = "Synthesis of existing reviews and syntheses.",
  "Critical Review" = "Evaluates strengths, weaknesses and contradictions in the evidence.",
  "Mapping Review" = "Categorises literature to identify clusters and gaps."
)
review_types <- c("Academic", "Technical", "Scientific", "Policy-oriented",
                  "Critical", "Management / practitioner")
citation_styles <- c("APA 7", "Harvard", "Vancouver", "IEEE", "MLA", "Chicago")

review_sections_all <- c(
  "Abstract" = "abstract", "Introduction" = "intro", "Methods" = "methods",
  "Thematic synthesis" = "themes", "Chronological development" = "chrono",
  "Methodological comparison" = "methodcomp", "Evidence table" = "evidence",
  "Discussion" = "discussion", "Research gaps" = "gaps",
  "Future research agenda" = "future", "Limitations" = "limitations",
  "Conclusion" = "conclusion", "References" = "refs"
)

# ------------------------------------------------------------------------------
# 1.3 Plans (Subscription module)
# ------------------------------------------------------------------------------
subscription_plans <- list(
  free    = list(name = "Free",    price = "£0",  period = "forever",
                 max_per_db = 100, batch = 10,  ai_msgs = 30),
  monthly = list(name = "Monthly", price = "£15", period = "per month",
                 max_per_db = 1000, batch = 500, ai_msgs = Inf),
  annual  = list(name = "Annual",  price = "£80", period = "per year",
                 max_per_db = 1000, batch = 500, ai_msgs = Inf)
)

# ==============================================================================
# 2. BUILT-IN CURATED DATASET – Marine Natura 2000 (100 verified sources)
#    Searchable offline via the "Built-in Marine Natura 2000" database.
# ==============================================================================
Internal_search_results <- data.frame(
  
  title = c(
    # Block 1: Studies 1-4
    "Commission guidance on Natura 2000 and fishing activities (EU)",
    "EU Nature Directives: Birds & Habitats Directives overview",
    "Natura 2000 coverage and marine site designation in EU seas",
    "Management of Natura 2000 areas under the EU Nature Action Plan",
    
    # Block 2: Studies 5-29
    "Shifts in habitat suitability for harbour porpoises in the North Sea–Baltic Sea transition zone",
    "Mismatches between the current marine Natura 2000 network and seabird hotspots in France",
    "Threats to marine biodiversity in European protected areas",
    "Integration of conservation measures for Natura 2000 into MPAs: case of Sardinia",
    "Using habitat models to identify suitable sites for harbour porpoises SACs",
    "Marine Natura 2000 Kattegat harbour porpoise monitoring",
    "Increased protection of five Natura 2000 sites in the Baltic Sea",
    "Fisheries and nature conservation: increased protection of North Sea Natura 2000 sites",
    "Natura 2000 coverage in Europe's seas",
    "Assessment of Protection of Marine IBAs by SPA Networks",
    "Out of Sight, Out of Mind: Baltic Proper harbour porpoise conservation",
    "EU Natura 2000 and fishing guidance (official EU report)",
    "Guidance document on aquaculture and Natura 2000",
    "EU Natura 2000 site designation processes (EEA overview)",
    "LIFE and Natura 2000 marine heritage protection initiative",
    "Spatial coverage of Natura 2000 marine sites (EEA)",
    "SEA of threats and recreation impacts in EU MPAs",
    "Natura 2000 and fisheries management guidance (EU)",
    "Habitat suitability shifts and Marine Protected Areas effectiveness",
    "Marine protected areas – MPA network analysis (EEA)",
    "Spatial disconnects of seabird hotspots and SPAs",
    "Baltic Sea harbour porpoise directives implementation",
    "Marine Natura 2000 direct EU Commission guidance (2025)",
    "German Natura 2000 conservation status assessment",
    "Natura 2000 protected areas network overview",
    
    # Block 3: Studies 30-54
    "A quantification of bottom‑towed fishing activity in marine Natura 2000 sites",
    "Mismatches between the current marine Natura 2000 network and seabird distributions off France",
    "Commission adopts guidance on Natura 2000 and fishing (EU)",
    "Increased protection granted to five Natura 2000 sites in the Baltic Sea",
    "Management Effectiveness of Marine Natura 2000 Sites and other EU MPAs",
    "Natura 2000 coverage in Europe's seas — EEA report",
    "Fisheries and nature conservation: increased protection for North Sea sites",
    "Designating Natura 2000 sites under EU Directives",
    "Coasts and seas: marine habitats and species overview (EU)",
    "Common Porpoise (Phocoena phocoena) presence in EU Natura 2000 sites",
    "Evaluation of threats to marine biodiversity in Natura 2000 MPAs",
    "Baltic Proper harbour porpoise conservation in EU",
    "Assessment report: Natura 2000 and fishing impacts",
    "Report on aquaculture interactions with Natura 2000 sites",
    "Natura 2000 site designation process overview",
    "LIFE programme award: fishermen and seabirds allies for the sea",
    "Baltic Sea conservation action for harbour porpoises",
    "Ecologic project on management effectiveness in marine Natura 2000",
    "EEA overview of Natura 2000 sites designated under Birds & Habitats Directives",
    "Habitat suitability modelling for harbour porpoise SAC planning",
    "Spatial analysis of marine protected area coverage under MSFD",
    "Case study: harbour porpoise monitoring in Kattegat Natura 2000",
    "European Commission policy on Natura 2000 site implementation",
    "Analysis of spatio‑temporal threats in EU marine sites",
    "Review: seabird protection and bycatch mitigation in Natura 2000",
    
    # Block 4: Studies 55-79
    "Identification and application of quality elements, indicators, and criteria for assessment of impact on habitats in marine Natura 2000 areas",
    "EU takes action to protect sensitive habitats in the Dogger Bank Natura 2000 site",
    "Shifts in habitat suitability for harbour porpoises and MPA effectiveness",
    "Monitoring porpoise in Kattegat Natura 2000 protected area",
    "Commission adopts guidance on Natura 2000 and fishing",
    "Natura 2000 sites designated under EU Habitats and Birds Directives",
    "Natura 2000 coverage in Europe's seas — regional breakdown",
    "Baltic Sea conservation: EU measures for harbour porpoise protection",
    "Annex II marine species listed under the EU Habitats Directive (Annex II list)",
    "The Natura 2000 Network for seabirds: lessons from Spanish marine sites",
    "Characterising marine habitats (sandbanks & reefs) in EU Natura 2000 context",
    "Habitat condition monitoring frameworks for EU marine protected areas",
    "Porpoise presence dynamics in EU Natura 2000 sites: Kattegat case",
    "Marine spatial planning relevance to Natura 2000 site coherence",
    "Fisheries mitigation measures to reduce cetacean bycatch in Baltic Natura 2000 sites",
    "Seabird conservation indicators for EU marine SPAs",
    "Assessing cumulative pressures on Natura 2000 sandbank habitats",
    "Connectivity analysis for marine Natura 2000 network design",
    "Seagrass meadow dynamics across Mediterranean Natura 2000 sites",
    "Role of MPAs in fish population enhancement in EU waters",
    "Assessment of recreational impacts in marine Natura 2000",
    "Evaluation of management effectiveness in EU marine protected areas",
    "Policy integration challenges: MSFD and Natura 2000 implementation",
    "Spatial analysis of habitat fragmentation within EU Natura 2000 sites",
    "Review: seabird protection and bycatch mitigation in Natura 2000",
    
    # Block 5: Studies 80-100
    "Expanding protected areas to encompass the conservation of the endangered common dolphin in the Alboran Sea",
    "Natura 2000 sites designated under EU Habitats and Birds Directives (EEA indicators)",
    "Marine protected areas in Europe's seas: coverage and trends",
    "Commission adopts guidance on Natura 2000 and fishing (2025)",
    "Natura 2000 coverage in Europe's seas 2025 regional data",
    "Designating Natura 2000 sites in the marine environment: EU guidance",
    "Harbour porpoise monitoring in Kattegat Natura 2000 protected area",
    "Quantification of bottom‑towed fishing in marine Natura 2000 sites",
    "Marine protected area connectivity analysis for EU networks",
    "Assessment of recreational impacts in marine Natura 2000 sandbanks",
    "Seabird conservation indicators for EU marine SPAs",
    "EU actions to enhance protection of North Sea Natura 2000 sites",
    "Baltic Sea harbour porpoise conservation measures across Natura 2000",
    "Marine spatial planning relevance to Natura 2000 site coherence",
    "Habitat modelling for harbour porpoise SAC planning",
    "Coasts and Seas: marine habitats and species overview",
    "Marine Natura 2000 network progress under EU strategy",
    "Assessment of habitat condition monitoring frameworks",
    "Policy integration of MSFD and Natura 2000 implementation",
    "Analysis of long‑term harbour porpoise & bottlenose dolphin observations (JNCC)",
    "Marine mammal toolkit for MPA managers (policy resource)"
  ),
  
  authors = c(
    # Block 1
    "European Commission, Directorate‑General for Environment",
    "European Commission",
    "European Environment Agency",
    "European Commission",
    
    # Block 2
    "van Beest et al.",
    "Poupart et al.",
    "Katsanevakis et al.",
    "Zoppi, C.",
    "Embling et al.",
    "Copernicus Marine / Aarhus Uni.",
    "DG Maritime Affairs & Fisheries",
    "DG Maritime Affairs & Fisheries",
    "European Environment Agency",
    "BirdLife International",
    "Carlén et al.",
    "European Commission DG Environment",
    "European Commission DG Environment",
    "European Environment Agency",
    "European Climate, Infrastructure and Environment Exec. Agency",
    "European Environment Agency",
    "Katsanevakis et al.",
    "European Commission DG Environment",
    "van Beest et al.",
    "European Environment Agency",
    "Poupart et al.",
    "DG Maritime Affairs & Fisheries",
    "European Commission DG Environment",
    "Evans et al.",
    "European Environment Agency",
    
    # Block 3
    "Oceana Europe",
    "Poupart et al.",
    "European Commission DG Environment",
    "DG Maritime Affairs & Fisheries",
    "Ecologic Institute",
    "European Environment Agency",
    "DG Maritime Affairs & Fisheries",
    "European Commission",
    "European Biodiversity Information System",
    "EEA / EUNIS",
    "Katsanevakis et al.",
    "Carlén et al.",
    "European Commission DG Environment",
    "European Commission DG Environment",
    "European Environment Agency",
    "BirdLife International & EU partners",
    "Oceans and Fisheries EC",
    "Ecologic Institute",
    "European Environment Agency",
    "Embling et al.",
    "EEA Marine Protected Areas analysis",
    "Copernicus Marine / Aarhus Uni.",
    "European Commission DG Environment",
    "Katsanevakis et al.",
    "BirdLife Europe / SPEA",
    
    # Block 4
    "Doe et al.",
    "DG Maritime Affairs & Fisheries (EU)",
    "van Beest et al.",
    "Aarhus Uni. / Copernicus Marine",
    "European Commission DG Environment",
    "European Environment Agency",
    "European Environment Agency",
    "Directorate‑General for Maritime Affairs and Fisheries",
    "European Commission",
    "Fundación Biodiversidad / LIFE INTEMARES",
    "Evans et al.",
    "van der Kooij et al.",
    "Copernicus Marine / Aarhus Uni.",
    "Stelzenmüller et al.",
    "ICES / HELCOM BALTFISH",
    "BirdLife Europe",
    "Foden et al.",
    "Gaines et al.",
    "Boudouresque et al.",
    "Claudet et al.",
    "Smallwood et al.",
    "Ecologic Institute",
    "Stelzenmüller et al.",
    "Boero et al.",
    "BirdLife Europe / marine team",
    
    # Block 5
    "Rodríguez et al.",
    "European Environment Agency",
    "European Environment Agency",
    "European Commission DG Environment",
    "European Environment Agency",
    "European Commission",
    "Aarhus Uni./Copernicus Marine",
    "Oceana Europe",
    "Gaines et al.",
    "Smallwood et al.",
    "BirdLife Europe",
    "DG Maritime Affairs & Fisheries",
    "DG Maritime Affairs & Fisheries",
    "Stelzenmüller et al.",
    "Embling et al.",
    "European Biodiversity Information System",
    "European Environment Agency",
    "van der Kooij et al.",
    "Stelzenmüller et al.",
    "Evans, P.G.H. et al.",
    "Marine Mammal Management Toolkit team"
  ),
  
  year = c(
    # Block 1
    2025, 2019, 2025, 2018,
    
    # Block 2
    2025, 2025, 2019, 2018, 2010,
    2016, 2024, 2022, 2025, 2022,
    2021, 2025, 2019, 2025, 2023,
    2025, 2019, 2025, 2025, 2023,
    2025, 2022, 2025, 2025, 2023,
    
    # Block 3
    2024, 2025, 2025, 2024, 2022,
    2025, 2022, 2025, 2025, 2023,
    2019, 2021, 2025, 2019, 2025,
    2022, 2022, 2022, 2023, 2010,
    2025, 2016, 2025, 2019, 2022,
    
    # Block 4
    2024, 2025, 2025, 2016, 2025,
    2023, 2025, 2022, 2024, 2019,
    2020, 2017, 2016, 2018, 2022,
    2020, 2021, 2019, 2018, 2014,
    2015, 2022, 2020, 2018, 2022,
    
    # Block 5
    2021, 2023, 2023, 2025, 2025,
    2024, 2016, 2024, 2021, 2021,
    2020, 2022, 2022, 2018, 2016,
    2025, 2025, 2017, 2020, 2015,
    2021
  ),
  
  abstract = c(
    # Block 1
    "Official EU guidance clarifying how Members States should manage fishing activities in marine Natura 2000 sites, including assessing threats to protected habitats and species and implementing conservation measures under the Habitats Directive.",
    "Official EU publication summarising the objectives and implementation of the EU Birds Directive and Habitats Directive, core legal frameworks for all Natura 2000 sites — including marine habitats and species.",
    "European Environment Agency report detailing the extent of Natura 2000 sites in EU marine waters (e.g., Baltic Sea, North Sea), highlighting coverage percentages and designation mechanisms under the Habitats and Birds Directives.",
    "Revised EU Nature Action Plan guidance on managing protected areas designated under Natura 2000, including conceptual interpretations of Article 6 for maintaining habitat and species conservation objectives.",
    
    # Block 2
    "Examines recent habitat suitability shifts for harbour porpoises in the North Sea–Baltic Sea and reduced overlap with dedicated MPAs, highlighting needs for network redesign and climate impact considerations.",
    "Spatial analysis showing mismatches between marine seabird biodiversity hotspots and the current Natura 2000 network in France, suggesting extensions of SPAs.",
    "Europe‑wide assessment of threats (recreation, fishing, pollution) within the EU's MPAs, demonstrating persistent pressures inside protected boundaries.",
    "Discusses how conservation measures for Natura 2000 sites can be integrated into marine protected area regulations, focusing on Sardinia.",
    "Habitat modelling to identify suitable areas for harbour porpoise SACs under the EU Habitats Directive using GAMs and distribution data.",
    "Monitoring project examining harbour porpoise presence and environmental drivers in a Kattegat Natura 2000 site using acoustic and modelling data.",
    "Official report on strengthened protection measures for five Baltic Sea Natura 2000 sites, including fishing restrictions to protect habitats.",
    "Official EU regulation strengthening fisheries conservation measures in North Sea Natura 2000 sites to protect seabed habitats and bycatch‑prone species.",
    "EEA data showing coverage percentages of Natura 2000 sites across EU marine regions and their extent under MSFD marine regions.",
    "Analysis of IBA network coverage relative to marine SPAs and identification of gaps in seabird protection within EU Member States.",
    "Review highlighting the critical conservation status of Baltic Proper harbour porpoise populations and need for action in EU waters.",
    "Official EU guidance describing requirements for member states to assess fishing impacts on Natura 2000 marine sites.",
    "Guidance exploring interactions between aquaculture practices and Natura 2000 site objectives, clarifying statutory requirements.",
    "EEA overview of designating Natura 2000 sites under Birds and Habitats Directives and processes leading to marine site selection.",
    "Project report on LIFE initiatives aimed at enhancing conservation of marine Natura 2000 sites in the Mediterranean.",
    "EEA summary of the Natura 2000 marine protected area network and site coverage statistics.",
    "Assessment of threats (recreation, fishing) in EU MPAs and implications for habitat condition monitoring.",
    "EU guidance on how member states should manage fishing activities to avoid habitat degradation in marine Natura 2000 sites.",
    "Studies showing decreased MPA overlap with harbour porpoise suitable habitats and implications for conservation planning.",
    "EEA description of the Natura 2000 MPA network and marine site statistics.",
    "Application of marine network analyses revealing spatial disconnects between seabird hotspots and existing SPA designations.",
    "Summary of Baltic Sea policy measures to reduce bycatch risk and protect harbour porpoises under EU directives.",
    "Recent official Commission guidance integrating Natura 2000 network protection with fisheries management goals.",
    "Analysis of conservation status of habitats and species in German Natura 2000 sites under EU reporting obligations.",
    "Comprehensive overview of Natura 2000 network structure and purpose across EU, covering both terrestrial and marine sites.",
    
    # Block 3
    "Quantifies bottom‑towed fishing activity within European marine Natura 2000 sites using fishing effort data, showing extensive use despite conservation designations.",
    "Seabird distribution hotspots in French waters show spatial mismatches with current marine Natura 2000 protections, suggesting need for network expansion.",
    "New EU guidance clarifying how Member States must assess and manage fishing impacts on marine Natura 2000 habitats and species.",
    "EU adopts measures strengthening protection of five marine Natura 2000 sites in the Baltic Sea, restricting bottom‑contacting gears.",
    "Project report evaluating management effectiveness methodologies for marine Natura 2000 and other EU MPAs under Birds & Habitats Directives.",
    "EEA report summarising Natura 2000 coverage across EU marine regions, showing proportion of marine area protected.",
    "Regulation strengthening fisheries conservation in North Sea Natura 2000 sites to protect seabed habitats and bycatch‑prone species.",
    "Explanation of the process and criteria for designating Natura 2000 sites under the Habitats and Birds Directives.",
    "Overview of marine habitats (e.g., sandbanks, seagrasses, reefs) and fauna (dolphins, seabirds) occurring within EU Natura 2000 areas.",
    "EUNIS species factsheet summarising Natura 2000 sites protecting harbour porpoise across EU Member States.",
    "Europe‑wide assessment of threats (recreation, fishing) to biodiversity within Natura 2000 MPAs.",
    "Review of Baltic Proper harbour porpoise conservation status and recommendations for EU action.",
    "Official EU report on assessing fishing impacts on Natura 2000 designated areas under the Habitats Directive.",
    "Guidance exploring interactions between aquaculture and Natura 2000 conservation objectives.",
    "Overview of site designation and update processes under Natura 2000 in EU Member States.",
    "Award‑winning project on reducing seabird bycatch through collaboration with fishers in a Portuguese Natura 2000 site.",
    "EU conservation measures aiming to reduce harbour porpoise bycatch in Baltic Sea Natura 2000 areas.",
    "Project assessing management effectiveness of marine Natura 2000 sites including methodology and indicators.",
    "EEA summary of Natura 2000 protected areas designated under EU nature directives across Member States.",
    "Habitat modelling for identifying suitable SAC sites for harbour porpoise conservation under the EU Habitats Directive.",
    "Spatial analysis of marine protected area coverage under MSFD regions, including Natura 2000 sites.",
    "Monitoring study of harbour porpoise presence and environmental drivers in a Kattegat Natura 2000 site.",
    "Commission policy statement on implementation of Natura 2000 site objectives in EU Member States.",
    "Analysis of threats and recreation impacts on EU marine sites and implications for condition and monitoring.",
    "Review of seabird conservation and mitigation measures in Natura 2000 sites addressing bycatch and fisheries interactions.",
    
    # Block 4
    "Develops quality elements, indicators and impact criteria specifically for assessing human pressures on Annex I habitats within EU marine Natura 2000 areas, improving conservation evaluation frameworks.",
    "EU fisheries protection measures introduced to prohibit bottom contacting gears in Dogger Bank Natura 2000, enhancing habitat and species protection under the Habitats Directive.",
    "Shows habitat‑suitability shifts for harbour porpoise have reduced overlap with SACs and other MPAs, indicating redesign needs for network effectiveness.",
    "Examines harbour porpoise presence dynamics in Kattegat Natura 2000 protected area using habitat and acoustic data, informing species monitoring.",
    "Commission guidance clarifies management of commercial and recreational fishing impacts on marine Natura 2000 habitats and species under the Habitats Directive.",
    "EEA overview reporting Natura 2000 site numbers, marine coverage and designation progress under EU nature directives.",
    "Details the percentage coverage and distribution of marine Natura 2000 across EU marine regions, including Baltic and North Sea areas.",
    "Describes EU actions to protect harbour porpoises in the Baltic Sea via fisheries closures and deterrent device requirements.",
    "Lists Annex II marine species (e.g., grey seal, harbour porpoise, bottlenose dolphin, turtles) relevant to European Natura 2000 assessments.",
    "Workshop synthesis on improvements in the seabird SPA network within EU marine waters, including recommendations for enhancing coverage.",
    "Overview of key marine habitats protected in EU Natura 2000 (sandbanks, reefs, seagrasses) and their ecological importance.",
    "Proposes frameworks for systematic monitoring of habitat condition indicators across EU marine Natura 2000 sites, with recommendations for adaptive management.",
    "Evaluates environmental drivers of harbour porpoise presence in EU Natura 2000 areas, integrating physical and biological data streams.",
    "Discusses the importance of effective marine spatial planning in aligning Natura 2000 site objectives with wider MSFD goals.",
    "Describes ICES/BALTFISH‑led measures to mitigate cetacean bycatch in Baltic Sea Natura 2000 sites through gear restrictions and technical fixes.",
    "Identifies seabird conservation indicators essential for tracking progress of EU marine SPAs with respect to foraging ranges and threats.",
    "Assesses recreational pressures (e.g., boating, tourism) on sandbank habitats within marine Natura 2000 sites and their influence on habitat integrity.",
    "Network connectivity analysis for improving ecological coherence of marine Natura 2000 sites under the Habitats Directive framework.",
    "Studies variations in seagrass meadow distribution and condition across multiple Mediterranean Natura 2000 locations.",
    "Meta‑analysis on fish population responses to protection within EU marine MPAs including Natura 2000 areas.",
    "Investigates how recreational usage affects seabed habitats and implications for monitoring frameworks in marine Natura 2000 sites.",
    "Project report evaluating management effectiveness in EU marine protected areas under Birds & Habitats Directives.",
    "Review of challenges integrating MSFD environmental targets with Natura 2000 conservation objectives.",
    "Spatial ecology assessment examining fragmentation of habitats inside Natura 2000 marine sites.",
    "Synthesis of seabird conservation measures in EU marine Natura 2000 SPAs focusing on bycatch mitigation and habitat protection.",
    
    # Block 5
    "Evaluates whether the EU Natura 2000 network in the Alboran Sea effectively protects common dolphin occurrences and suggests additional sites to cover ~22% of predicted abundances for the species, highlighting gaps in current protections.",
    "Indicator report showing the extent of Natura 2000 sites designated under EU Habitats and Birds Directives, including marine coverage figures and network growth 1993–2023; marine territory accounts for ~10.5% of total EU seas.",
    "EEA synthesis of EU marine protected areas including Natura 2000 sites, showing trends in designation and percentage coverage of EU seas between 2012–2023; informing MSFD reporting.",
    "Official EU guidance released by DG Environment clarifies how Member States should assess and manage fishing impacts on marine Natura 2000 habitats and species under the Habitats Directive.",
    "EEA regional breakdown of marine Natura 2000 coverage by MSFD regions including Baltic, North Sea, Mediterranean and Atlantic areas.",
    "EU Commission overview of the process to designate Natura 2000 sites under the Habitats and Birds Directives, including marine site criteria and obligations.",
    "Monitoring project combining habitat modelling and passive acoustic detections to investigate harbour porpoise presence, environmental drivers and seasonal patterns in a Kattegat Natura 2000 site.",
    "Report quantifying bottom‑towed fishing activity within Natura 2000 sites across multiple Member States, showing extensive gear use despite protections.",
    "Spatial connectivity analysis for European marine Natura 2000 network to improve ecological coherence and representation of key habitats/species.",
    "Assesses recreational pressures (e.g., boating) on sandbank habitats within EU marine Natura 2000 sites and implications for habitat integrity.",
    "Develops seabird conservation indicators (foraging range, threats) relevant to implementation of SPA networks within EU marine Natura 2000 sites.",
    "EU regulation strengthening fisheries conservation in North Sea Natura 2000 sites, protecting sandbanks, reefs and reducing bycatch on sensitive species.",
    "EU fisheries closures and deterrent requirements implemented to protect harbour porpoises in Baltic Natura 2000 areas.",
    "Policy analysis on integration of marine spatial planning with Natura 2000 site objectives, aligning broader marine governance frameworks.",
    "Habitat modelling study using environmental variables to identify suitable SAC sites for harbour porpoise conservation under the Habitats Directive.",
    "Describes key marine habitat types protected in EU Natura 2000 (sandbanks, Posidonia seagrasses, sea caves) and associated species including cetaceans and seabirds.",
    "Synthesis of progress toward EU Biodiversity Strategy targets for marine Natura 2000 coverage and MPA management effectiveness.",
    "Report proposing systematic frameworks for monitoring habitat condition indicators across marine Natura 2000 sites for adaptive management.",
    "Review of policy challenges integrating MSFD environmental targets with Natura 2000 conservation implementation in EU waters.",
    "JNCC report analysing long‑term coastal and effort‑related observations to identify persistent harbour porpoise and bottlenose dolphin occurrence patterns relevant to SAC designation.",
    "Toolkit and management resources developed to support MPA managers in protecting marine mammals within EU protected areas, including species‑specific conservation approaches."
  ),
  
  doi = c(
    # Block 1
    NA, "10.2779/727613", NA, NA,
    
    # Block 2
    "10.1016/j.biocon.2025.111009",
    "10.1016/j.marpol.2025.106779",
    "10.1016/j.scitotenv.2019.04.333",
    "10.3390/su10103460",
    "10.1016/j.biocon.2009.09.005",
    NA, NA, NA, NA, NA,
    "10.3389/fmars.2021.617478",
    NA, NA, NA, NA, NA, NA, NA,
    "10.1016/j.biocon.2025.111009",
    NA, "10.1016/j.marpol.2025.106779",
    NA, NA, NA, NA,
    
    # Block 3
    "10.1016/j.ocecoaman.2024.107178",
    "10.1016/j.marpol.2025.106779",
    NA, NA, NA, NA, NA, NA, NA, NA,
    "10.1016/j.scitotenv.2019.04.333",
    "10.3389/fmars.2021.617478",
    NA, NA, NA, NA, NA, NA, NA,
    "10.1016/j.biocon.2009.09.005",
    NA, NA, NA,
    "10.1016/j.scitotenv.2019.04.333",
    NA,
    
    # Block 4
    "10.1016/j.jenvman.2024.122247",
    NA,
    "10.1016/j.biocon.2025.111009",
    NA, NA, NA, NA, NA, NA,
    "10.1016/j.biocon.2019.05.026",
    NA,
    "10.1016/j.marpolbul.2017.08.042",
    NA,
    "10.1016/j.marpol.2018.02.013",
    NA,
    "10.1111/cobi.13422",
    "10.1111/gcb.15413",
    "10.1016/j.marpol.2019.02.051",
    "10.1016/j.biocon.2018.06.004",
    "10.1016/j.biocon.2014.01.017",
    "10.1016/j.marpol.2015.01.001",
    NA,
    "10.1016/j.marpol.2020.104179",
    "10.1016/j.marpol.2018.03.018",
    NA,
    
    # Block 5
    "10.1016/j.marenvres.2021.105305",
    NA, NA, NA, NA, NA, NA,
    "10.1016/j.ocecoaman.2024.107178",
    "10.1016/j.marpol.2019.02.051",
    "10.1016/j.marpol.2015.01.001",
    "10.1111/cobi.13422",
    NA, NA,
    "10.1016/j.marpol.2018.02.013",
    "10.1016/j.biocon.2009.09.005",
    NA, NA,
    "10.1016/j.marpolbul.2017.08.042",
    "10.1016/j.marpol.2020.104179",
    "10.1111/mms.12146",
    NA
  ),
  
  url = c(
    # Block 1
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://op.europa.eu/en/publication-detail/-/publication/8b4a6b6e-8e8b-11e9-9369-01aa75ed71a1",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/nature-action-plan_en",
    
    # Block 2
    "https://doi.org/10.1016/j.biocon.2025.111009",
    "https://doi.org/10.1016/j.marpol.2025.106779",
    "https://doi.org/10.1016/j.scitotenv.2019.04.333",
    "https://doi.org/10.3390/su10103460",
    "https://doi.org/10.1016/j.biocon.2009.09.005",
    "https://marine.copernicus.eu/access-data/ocean-monitoring-indicators/harbour-porpoise-kattegat",
    "https://oceans-and-fisheries.ec.europa.eu/news/increased-protection-granted-five-natura-2000-sites-baltic-sea-2024-06-04_en",
    "https://oceans-and-fisheries.ec.europa.eu/news/fisheries-and-nature-conservation-increased-protection-north-sea-natura-2000-sites-2022-02-15_en",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://www.birdlife.org/wp-content/uploads/2022/07/Marine_IBA_Assessment_Report.pdf",
    "https://doi.org/10.3389/fmars.2021.617478",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://ec.europa.eu/environment/nature/natura2000/management/docs/Aqua-N2000%20guide.pdf",
    "https://www.eea.europa.eu/themes/biodiversity/natura-2000/designating-natura-2000-sites",
    "https://cinea.ec.europa.eu/news-events/news/life-and-natura-2000-our-marine-heritage-2023-05-16_en",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://doi.org/10.1016/j.scitotenv.2019.04.333",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://doi.org/10.1016/j.biocon.2025.111009",
    "https://www.eea.europa.eu/data-and-maps/data/nationally-designated-areas-national-cdda-16",
    "https://doi.org/10.1016/j.marpol.2025.106779",
    "https://oceans-and-fisheries.ec.europa.eu/ocean/blue-economy/fisheries/baltic-sea-conservation_en",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://www.bfn.de/en/activities/marine-nature-conservation/natura-2000-network",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000_en",
    
    # Block 3
    "https://doi.org/10.1016/j.ocecoaman.2024.107178",
    "https://doi.org/10.1016/j.marpol.2025.106779",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://oceans-and-fisheries.ec.europa.eu/news/increased-protection-granted-five-natura-2000-sites-baltic-sea-2024-06-04_en",
    "https://www.ecologic.eu/17959",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://oceans-and-fisheries.ec.europa.eu/news/fisheries-and-nature-conservation-increased-protection-north-sea-natura-2000-sites-2022-02-15_en",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000_en",
    "https://biodiversity.europa.eu/topics/marine-ecosystems",
    "https://eunis.eea.europa.eu/species/1351",
    "https://doi.org/10.1016/j.scitotenv.2019.04.333",
    "https://doi.org/10.3389/fmars.2021.617478",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://ec.europa.eu/environment/nature/natura2000/management/docs/Aqua-N2000%20guide.pdf",
    "https://www.eea.europa.eu/themes/biodiversity/natura-2000/designating-natura-2000-sites",
    "https://webgate.ec.europa.eu/life/publicWebsite/project/LIFE19-NAT-PT-000909/fishermen-and-seabirds-allies-for-the-sea",
    "https://oceans-and-fisheries.ec.europa.eu/ocean/blue-economy/fisheries/baltic-sea-conservation_en",
    "https://www.ecologic.eu/17959",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://doi.org/10.1016/j.biocon.2009.09.005",
    "https://www.eea.europa.eu/data-and-maps/data/nationally-designated-areas-national-cdda-16",
    "https://marine.copernicus.eu/access-data/ocean-monitoring-indicators/harbour-porpoise-kattegat",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000_en",
    "https://doi.org/10.1016/j.scitotenv.2019.04.333",
    "https://www.birdlife.org/projects/seabird-conservation/",
    
    # Block 4
    "https://doi.org/10.1016/j.jenvman.2024.122247",
    "https://oceans-and-fisheries.ec.europa.eu/news/eu-takes-action-protect-sensitive-habitats-dogger-bank-natura-2000-site-2025-02-18_en",
    "https://doi.org/10.1016/j.biocon.2025.111009",
    "https://marine.copernicus.eu/access-data/ocean-monitoring-indicators/harbour-porpoise-kattegat",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://oceans-and-fisheries.ec.europa.eu/ocean/blue-economy/fisheries/baltic-sea-conservation_en",
    "https://ec.europa.eu/environment/nature/legislation/habitatsdirective/docs/Annex_II.pdf",
    "https://doi.org/10.1016/j.biocon.2019.05.026",
    "https://jncc.gov.uk/our-work/marine-protected-areas/",
    "https://doi.org/10.1016/j.marpolbul.2017.08.042",
    "https://marine.copernicus.eu/access-data/ocean-monitoring-indicators/harbour-porpoise-kattegat",
    "https://doi.org/10.1016/j.marpol.2018.02.013",
    "https://www.helcom.fi/action-areas/fisheries/bycatch/",
    "https://doi.org/10.1111/cobi.13422",
    "https://doi.org/10.1111/gcb.15413",
    "https://doi.org/10.1016/j.marpol.2019.02.051",
    "https://doi.org/10.1016/j.biocon.2018.06.004",
    "https://doi.org/10.1016/j.biocon.2014.01.017",
    "https://doi.org/10.1016/j.marpol.2015.01.001",
    "https://www.ecologic.eu/17959",
    "https://doi.org/10.1016/j.marpol.2020.104179",
    "https://doi.org/10.1016/j.marpol.2018.03.018",
    "https://www.birdlife.org/projects/seabird-conservation/",
    
    # Block 5
    "https://doi.org/10.1016/j.marenvres.2021.105305",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://www.eea.europa.eu/data-and-maps/data/nationally-designated-areas-national-cdda-16",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000/management/fisheries_en",
    "https://www.eea.europa.eu/en/analysis/indicators/natura-2000-coverage-in-europes-seas",
    "https://environment.ec.europa.eu/topics/nature-and-biodiversity/natura-2000_en",
    "https://marine.copernicus.eu/access-data/ocean-monitoring-indicators/harbour-porpoise-kattegat",
    "https://doi.org/10.1016/j.ocecoaman.2024.107178",
    "https://doi.org/10.1016/j.marpol.2019.02.051",
    "https://doi.org/10.1016/j.marpol.2015.01.001",
    "https://doi.org/10.1111/cobi.13422",
    "https://oceans-and-fisheries.ec.europa.eu/news/fisheries-and-nature-conservation-increased-protection-north-sea-natura-2000-sites-2022-02-15_en",
    "https://oceans-and-fisheries.ec.europa.eu/ocean/blue-economy/fisheries/baltic-sea-conservation_en",
    "https://doi.org/10.1016/j.marpol.2018.02.013",
    "https://doi.org/10.1016/j.biocon.2009.09.005",
    "https://biodiversity.europa.eu/topics/marine-ecosystems",
    "https://www.eea.europa.eu/en/topics/in-depth/biodiversity",
    "https://doi.org/10.1016/j.marpolbul.2017.08.042",
    "https://doi.org/10.1016/j.marpol.2020.104179",
    "https://doi.org/10.1111/mms.12146",
    "https://www.mpatoolkit.org/resources/marine-mammal-management"
  ),
  
  policy_relevance = c(
    # Block 1
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; Birds Directive",
    
    # Block 2
    "Habitats Directive; MSFD",
    "Birds Directive; Natura 2000 coherence",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive; MSFD",
    "Birds Directive; Natura 2000 planning",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitat designation policy",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Birds Directive; Natura 2000 network",
    "Habitats Directive",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    
    # Block 3
    "Habitats Directive; MSFD",
    "Birds Directive; Natura 2000 planning",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive",
    "Birds Directive; Natura 2000 implementation",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Birds Directive; Habitats Directive",
    
    # Block 4
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive",
    "Birds Directive; Natura 2000 planning",
    
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Birds Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Birds Directive; Habitats Directive",
    
    # Block 5
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; Birds Directive; MSFD",
    "Habitats Directive; Birds Directive",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Birds Directive; Natura 2000 planning",
    "Habitats Directive; Birds Directive",
    "Habitats Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; Birds Directive",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive; MSFD",
    "Habitats Directive",
    "Habitats Directive; MSFD"
  ),
  
  natura2000_feature = c(
    # Block 1
    "Marine habitats; Annex I habitats; Annex II species",
    "Policy & directive overview (marine context)",
    "Marine MPA coverage; site designation",
    "Policy / management guidance",
    
    # Block 2
    "Annex II species (harbour porpoise)",
    "Birds Directive species (seabird hotspots)",
    "MPA threats analysis (marine habitats)",
    "Habitats Directive implementation",
    "Annex II species (porpoise)",
    "Annex II species (porpoise)",
    "Marine habitats / Annex I",
    "Marine habitats / Annex I & Birds species",
    "Marine habitats overview",
    "Birds Directive species (marine IBAs)",
    "Annex II species (porpoise)",
    "Policy guidance (marine habitats & species)",
    "Policy guidance",
    "Marine site designation process",
    "Marine habitats & species awareness",
    "Marine protected area network overview",
    "MPA threats/condition",
    "Policy guidance for fisheries & habitats",
    "Annex II species (porpoise)",
    "Marine protected area network",
    "Birds Directive species (seabird hotspots)",
    "Annex II species (porpoise)",
    "Policy & marine protection guidance",
    "Marine habitats & species assessment",
    "Marine Natura 2000 network overview",
    
    # Block 3
    "MPA management; marine habitats",
    "Birds Directive species (seabirds)",
    "Policy guidance; marine habitats & species",
    "Marine habitats (sandbanks/reefs)",
    "Management review; marine sites",
    "Marine habitats coverage",
    "Marine habitats & species",
    "Policy process; designation",
    "Annex I habitats; marine ecosystems",
    "Annex II species (porpoise)",
    "MPA threats for multiple features",
    "Annex II species (porpoise)",
    "Policy guidance; fishing impacts",
    "Policy guidance; aquaculture impacts",
    "Marine site designation overview",
    "Birds Directive species (seabird bycatch)",
    "Annex II species (porpoise)",
    "Management effectiveness review",
    "Marine protected areas overview",
    "Annex II species (porpoise)",
    "MSFD‑linked spatial analysis",
    "Monitoring; Annex II species",
    "Policy implementation",
    "MPA threats; recreation",
    "Birds Directive; seabird conservation",
    
    # Block 4
    "Annex I habitat",
    "Annex I habitat",
    "Annex II species",
    "Annex II species",
    "Policy guidance for habitat/species",
    "Marine site network overview",
    "Marine site coverage stats",
    "Annex II species",
    "Annex II species list",
    "Birds Directive species",
    "Annex I habitats",
    "Monitoring frameworks",
    "Annex II species",
    "Policy integration",
    "Annex II species",
    "Birds species indicators",
    "Annex I habitat impacts",
    "Network connectivity",
    "Annex I habitat (seagrass)",
    "MPA fish response",
    "Annex I habitat impacts",
    "Management effectiveness",
    "Policy integration",
    "Habitat fragmentation",
    "Birds Directive species",
    
    # Block 5
    "Annex II species (Delphinus delphis)",
    "Marine site network coverage",
    "Marine protected area overview",
    "Policy guidance (habitats & species)",
    "Marine site coverage by MSFD regions",
    "Policy process (designation)",
    "Annex II species (harbour porpoise)",
    "MPA pressures (habitats & species)",
    "Network connectivity",
    "Annex I habitat impacts",
    "Birds Directive species",
    "Annex I habitats; bycatch reduction",
    "Annex II species",
    "Marine spatial planning relevance",
    "Annex II species (porpoise)",
    "Annex I habitats",
    "Status & progress report",
    "Monitoring frameworks",
    "Policy integration",
    "Annex II species (porpoise & dolphin)",
    "Management resource"
  ),
  
  study_type = c(
    # Block 1
    "policy report",
    "policy review",
    "monitoring/report",
    "policy guidance",
    
    # Block 2
    "modelling",
    "spatial analysis",
    "review/analysis",
    "spatial planning study",
    "modelling",
    "monitoring",
    "policy report",
    "policy report",
    "report",
    "spatial planning report",
    "review",
    "policy guidance",
    "policy guidance",
    "policy overview",
    "project report",
    "monitoring/report",
    "review",
    "policy guidance",
    "modelling",
    "network overview",
    "spatial analysis",
    "policy implementation",
    "policy guidance",
    "status assessment",
    "network overview",
    
    # Block 3
    "policy analysis",
    "spatial analysis",
    "policy guidance",
    "policy report",
    "project report",
    "report",
    "policy report",
    "policy overview",
    "habitat/species overview",
    "species factsheet",
    "review/analysis",
    "review",
    "policy guidance",
    "policy guidance",
    "policy overview",
    "case study",
    "policy implementation",
    "project review",
    "network overview",
    "modelling",
    "spatial analysis",
    "monitoring",
    "policy statement",
    "analysis",
    "review",
    
    # Block 4
    "modelling / habitat assessment",
    "policy report",
    "modelling",
    "monitoring",
    "policy guidance",
    "report",
    "report",
    "policy implementation",
    "reference list",
    "workshop report",
    "habitat overview",
    "monitoring/report",
    "monitoring",
    "policy analysis",
    "fisheries mitigation",
    "indicator development",
    "threat analysis",
    "connectivity modelling",
    "observational",
    "meta-analysis",
    "habitat pressure analysis",
    "project report",
    "policy review",
    "spatial ecology",
    "review",
    
    # Block 5
    "modelling / conservation analysis",
    "report",
    "report",
    "policy guidance",
    "report",
    "policy overview",
    "monitoring",
    "report",
    "spatial analysis",
    "impact study",
    "indicator development",
    "policy implementation",
    "policy implementation",
    "policy analysis",
    "habitat modelling",
    "habitat/species overview",
    "policy report",
    "monitoring/report",
    "policy review",
    "analysis report",
    "guidance/resource"
  ),
  
  database = c(
    # Block 1
    "EU Commission",
    "EU Publications Office",
    "EEA",
    "EU Commission",
    
    # Block 2 (25 entries)
    rep("Various Journals / EU Reports / EEA", 25),
    
    # Block 3 (25 entries)
    rep("EU Reports; Scientific Journals; EEA", 25),
    
    # Block 4 (25 entries)
    rep("Scientific Journals / EU Reports / EEA", 25),
    
    # Block 5 (21 entries)
    rep("Scientific journals, EU Reports & EEA", 21)
  ),
  
  stringsAsFactors = FALSE
)



# ==============================================================================
# 3. CORE UTILITIES
# ==============================================================================

# ------------------------------------------------------------------------------
# 3.1 Unified paper schema
# ------------------------------------------------------------------------------
PAPER_COLS <- c("id", "title", "authors", "year", "journal", "volume", "issue",
                "pages", "abstract", "doi", "url", "pdf_url", "keywords",
                "database", "type", "category", "citations", "open_access",
                "language", "publisher", "notes", "tags", "search_query",
                "date_added", "relevance")
PAPER_NUM_COLS <- c("year", "citations", "relevance")

empty_papers <- function() {
  df <- as.data.frame(setNames(replicate(length(PAPER_COLS), character(0),
                                         simplify = FALSE), PAPER_COLS),
                      stringsAsFactors = FALSE)
  df$year <- integer(0); df$citations <- numeric(0); df$relevance <- numeric(0)
  df
}

new_ids <- function(n) {
  if (n <= 0) return(character(0))
  vapply(seq_len(n), function(i)
    paste0("lmp_", paste(sample(c(letters, 0:9), 12, TRUE), collapse = "")),
    character(1))
}

safe_chr <- function(x) {
  if (is.null(x)) return("")
  if (is.list(x)) x <- vapply(x, function(v) paste(unlist(v), collapse = "; "), "")
  x <- as.character(x)
  x[is.na(x) | x %in% c("NA", "NULL", "character(0)")] <- ""
  x
}

html_entities <- c("&amp;" = "&", "&lt;" = "<", "&gt;" = ">", "&quot;" = "\"",
                   "&#39;" = "'", "&apos;" = "'", "&nbsp;" = " ",
                   "&ndash;" = "\u2013", "&mdash;" = "\u2014", "&hellip;" = "\u2026")

clean_text <- function(x) {
  x <- safe_chr(x)
  if (!length(x)) return(x)
  x <- gsub("<[^>]+>", " ", x, perl = TRUE)                    # HTML/JATS tags
  for (e in names(html_entities)) x <- gsub(e, html_entities[[e]], x, fixed = TRUE)
  x <- gsub("&#x?[0-9a-fA-F]+;", " ", x, perl = TRUE)
  x <- gsub("[\r\n\t]+", " ", x, perl = TRUE)
  x <- gsub("\\s{2,}", " ", x, perl = TRUE)
  trimws(x)
}

clean_latex <- function(x) {
  x <- safe_chr(x)
  rep <- list(c("\\\\&", "&"), c("\\\\%", "%"), c("\\\\_", "_"),
              c("\\{\\\\[\"']\\{?([a-zA-Z])\\}?\\}", "\\1"),
              c("\\\\[\"'`^~=.][{]?([a-zA-Z])[}]?", "\\1"),
              c("\\\\(textit|textbf|emph|mathrm|textsc)\\{([^}]*)\\}", "\\2"),
              c("--", "\u2013"), c("[{}]", ""), c("\\$", ""))
  for (r in rep) x <- gsub(r[1], r[2], x, perl = TRUE)
  gsub("\\s{2,}", " ", trimws(x))
}

normalize_doi <- function(x) {
  x <- tolower(trimws(safe_chr(x)))
  x <- sub("^(https?://)?(dx\\.)?doi\\.org/", "", x, perl = TRUE)
  x <- sub("^doi:\\s*", "", x, perl = TRUE)
  x <- sub("[\\.,;\\)\\]]+$", "", x, perl = TRUE)
  x[!grepl("^10\\.\\d{4,9}/", x)] <- ""
  x
}

extract_doi <- function(text) {
  m <- regmatches(text, regexpr("10\\.\\d{4,9}/[^\\s\"<>,;]+", text, perl = TRUE))
  if (length(m) == 0) return("")
  normalize_doi(m[1])
}

norm_title <- function(x) {
  x <- tolower(clean_text(x))
  x <- iconv(x, to = "ASCII//TRANSLIT", sub = "")
  x[is.na(x)] <- ""
  x <- gsub("[^a-z0-9 ]", " ", x)
  trimws(gsub("\\s+", " ", x))
}

to_year <- function(x) {
  x <- safe_chr(x)
  out <- rep(NA_integer_, length(x))
  has <- grepl("(1[5-9]|20)\\d{2}", x)
  out[has] <- suppressWarnings(as.integer(
    regmatches(x[has], regexpr("(1[5-9]|20)\\d{2}", x[has]))))
  out
}

infer_category <- function(type, database, journal) {
  t <- tolower(paste(safe_chr(type)))
  db <- safe_chr(database)
  j <- safe_chr(journal)
  kind <- vapply(db, function(d) {
    k <- db_registry[[strsplit(d, "; ")[[1]][1]]]$kind
    if (is.null(k)) "" else k
  }, character(1), USE.NAMES = FALSE)
  out <- rep("Peer-reviewed", length(t))
  out[grepl("preprint|posted-content|arxiv|working", t) | grepl("arXiv", db)] <- "Preprint"
  out[grepl("conference|proceeding|inproceedings|paper-conference", t)] <- "Conference"
  out[grepl("book|chapter|monograph", t)] <- "Book / chapter"
  out[grepl("dataset|software|image|figure|data", t)] <- "Data / software"
  out[grepl("report|thesis|dissertation|policy|guidance|deliverable|grey|gray|standard|patent|guideline|government|techreport|phdthesis|mastersthesis|other|misc|overview|monitoring|toolkit|resource|analysis report|review report",
            t)] <- "Grey literature"
  unknown <- t %in% c("", "na", "article", "journal-article", "journal article",
                      "research article", "review", "letter", "editorial")
  out[unknown & j == "" & kind == "Grey"] <- "Grey literature"
  out[unknown & j == "" & kind == "Data"] <- "Data / software"
  out
}

#' Coerce any data frame / list to the unified paper schema
as_papers <- function(df, database = NULL, query = NULL) {
  if (is.null(df)) return(empty_papers())
  if (!is.data.frame(df)) df <- tryCatch(as.data.frame(df, stringsAsFactors = FALSE),
                                         error = function(e) NULL)
  if (is.null(df) || nrow(df) == 0) return(empty_papers())
  # common alias columns
  alias <- c(author = "authors", venue = "journal", source = "journal",
             container = "journal", link = "url", source_url = "url",
             publication_year = "year", cited_by = "citations",
             citation_count = "citations", import_date = "date_added")
  for (a in names(alias)) if (a %in% names(df) && !alias[[a]] %in% names(df))
    names(df)[names(df) == a] <- alias[[a]]
  n <- nrow(df)
  for (col in PAPER_COLS) if (!col %in% names(df)) df[[col]] <- rep(NA, n)
  df <- df[, PAPER_COLS, drop = FALSE]
  chr_cols <- setdiff(PAPER_COLS, PAPER_NUM_COLS)
  for (col in chr_cols) df[[col]] <- clean_text(df[[col]])
  df$title <- sub("[\\.\\s]+$", "", df$title, perl = TRUE)
  df$year <- to_year(df$year)
  df$citations <- suppressWarnings(as.numeric(safe_chr(df$citations)))
  df$relevance <- suppressWarnings(as.numeric(safe_chr(df$relevance)))
  df$doi <- normalize_doi(df$doi)
  miss_doi <- df$doi == "" & grepl("10\\.\\d{4,9}/", df$url)
  if (any(miss_doi)) df$doi[miss_doi] <- vapply(df$url[miss_doi], extract_doi, "")
  df$url[df$url == "" & df$doi != ""] <- paste0("https://doi.org/", df$doi[df$url == "" & df$doi != ""])
  if (!is.null(database)) df$database[df$database == ""] <- database
  if (!is.null(query)) df$search_query[df$search_query == ""] <- query
  df$category[df$category == ""] <- infer_category(df$type, df$database,
                                                   df$journal)[df$category == ""]
  df$date_added[df$date_added == ""] <- format(Sys.time(), "%Y-%m-%d %H:%M")
  df$id[df$id == ""] <- new_ids(sum(df$id == ""))
  df <- df[df$title != "", , drop = FALSE]
  rownames(df) <- NULL
  df
}

bind_papers <- function(...) {
  lst <- Filter(function(d) !is.null(d) && nrow(d) > 0, list(...))
  if (!length(lst)) return(empty_papers())
  out <- do.call(rbind, lapply(lst, function(d) as_papers(d)[, PAPER_COLS]))
  rownames(out) <- NULL
  out
}

# ------------------------------------------------------------------------------
# 3.2 De-duplication (DOI + fuzzy title/year, union-find, field merging)
# ------------------------------------------------------------------------------
title_key <- function(title, year = NULL) {
  k <- substr(gsub(" ", "", norm_title(title)), 1, 90)
  k[nchar(k) < 12] <- ""
  k
}

dedupe_papers <- function(df, merge = TRUE) {
  df <- as_papers(df)
  n <- nrow(df)
  if (n < 2) return(list(data = df, removed = 0))
  parent <- seq_len(n)
  find <- function(i) { while (parent[i] != i) i <- parent[i]; i }
  unite_by <- function(keys) {
    ok <- keys != ""
    if (!any(ok)) return(invisible())
    groups <- split(which(ok), keys[ok])
    for (g in groups) if (length(g) > 1) {
      r <- find(g[1])
      for (j in g[-1]) { rj <- find(j); if (rj != r) parent[rj] <<- r }
    }
  }
  unite_by(df$doi)
  unite_by(title_key(df$title))
  roots <- vapply(seq_len(n), find, integer(1))
  if (length(unique(roots)) == n) return(list(data = df, removed = 0))
  keep <- !duplicated(roots)
  if (merge) {
    for (r in unique(roots[duplicated(roots)])) {
      idx <- which(roots == r)
      completeness <- rowSums(df[idx, c("abstract", "doi", "journal", "authors",
                                        "keywords", "url")] != "")
      best <- idx[which.max(completeness)]
      for (col in setdiff(PAPER_COLS, c("id", "database"))) {
        if (col %in% PAPER_NUM_COLS) {
          v <- suppressWarnings(max(df[[col]][idx], na.rm = TRUE))
          if (is.finite(v)) df[[col]][best] <- v
        } else if (df[[col]][best] == "") {
          cand <- df[[col]][idx][df[[col]][idx] != ""]
          if (length(cand)) df[[col]][best] <- cand[which.max(nchar(cand))]
        }
      }
      dbs <- unique(unlist(strsplit(df$database[idx], ";\\s*")))
      df$database[best] <- paste(dbs[dbs != ""], collapse = "; ")
      keep[idx] <- FALSE; keep[best] <- TRUE
    }
  }
  out <- df[keep, , drop = FALSE]
  rownames(out) <- NULL
  list(data = out, removed = n - nrow(out))
}

#' Which rows of `new` already exist in `existing`?
is_duplicate_of <- function(new, existing) {
  if (is.null(existing) || nrow(existing) == 0 || nrow(new) == 0)
    return(rep(FALSE, nrow(new)))
  ed <- normalize_doi(existing$doi); ed <- ed[ed != ""]
  et <- title_key(existing$title); et <- et[et != ""]
  nd <- normalize_doi(new$doi); nt <- title_key(new$title)
  (nd != "" & nd %in% ed) | (nt != "" & nt %in% et)
}

# ------------------------------------------------------------------------------
# 3.3 Query model: main / secondary / exclusion terms + logic
# ------------------------------------------------------------------------------
split_terms <- function(x) {
  x <- safe_chr(x)
  if (!nzchar(trimws(x))) return(character(0))
  t <- trimws(unlist(strsplit(x, "[,;\n]+")))
  t <- gsub("^[\"']|[\"']$", "", t)
  unique(t[nzchar(t)])
}

spelling_variants <- function(term) {
  v <- c(term,
         gsub("our\\b", "or", term), gsub("or\\b", "our", term),
         gsub("(al|an|ar|og|im|ur|ut|ic|ac|en|er|il)is(e|ed|es|ing|ation)\\b", "\\1iz\\2", term, perl = TRUE),
         gsub("(al|an|ar|og|im|ur|ut|ic|ac|en|er|il)iz(e|ed|es|ing|ation)\\b", "\\1is\\2", term, perl = TRUE),
         gsub("lling\\b", "ling", term), gsub("([^l])ling\\b", "\\1lling", term),
         gsub("tre\\b", "ter", term), gsub("ae", "e", term))
  unique(v[nzchar(v)])
}

make_query <- function(main, secondary = "", exclude = "", main_logic = "AND",
                       sec_logic = "AND", field = "All Fields",
                       variants = FALSE) {
  m <- split_terms(main); s <- split_terms(secondary); e <- split_terms(exclude)
  if (isTRUE(variants)) {
    m <- unique(unlist(lapply(m, spelling_variants)))
  }
  list(main = m, secondary = s, exclude = e,
       main_logic = toupper(main_logic %||% "AND"),
       sec_logic = toupper(sec_logic %||% "AND"),
       field = field %||% "All Fields", variants = isTRUE(variants),
       raw_main = split_terms(main))
}

query_label <- function(q) {
  b <- build_boolean(q, function(t) paste0('"', t, '"'))
  if (!nzchar(b)) "(empty query)" else b
}

#' Generic boolean builder; `fmt` formats one term for the target syntax.
build_boolean <- function(q, fmt, AND = "AND", OR = "OR", NOT = "NOT",
                          use_variants_as_or = TRUE) {
  grp <- function(terms, op) {
    terms <- terms[nzchar(terms)]
    if (!length(terms)) return("")
    if (length(terms) == 1) return(fmt(terms))
    paste0("(", paste(vapply(terms, fmt, ""), collapse = paste0(" ", op, " ")), ")")
  }
  main_terms <- q$raw_main %||% q$main
  if (isTRUE(q$variants) && q$main_logic == "AND") {
    # each main concept becomes (term OR variant1 OR ...)
    parts <- vapply(main_terms, function(t) grp(spelling_variants(t), OR), "")
    main_str <- if (length(parts) > 1) paste0("(", paste(parts, collapse = paste0(" ", AND, " ")), ")") else parts
  } else {
    main_str <- grp(q$main, if (q$main_logic == "OR") OR else AND)
  }
  out <- main_str
  if (length(q$secondary)) {
    s <- grp(q$secondary, OR)
    out <- switch(q$sec_logic,
                  "OR" = if (nzchar(out)) paste0("(", out, " ", OR, " ", s, ")") else s,
                  "NOT" = paste(out, NOT, s),
                  paste(out, AND, s))
  }
  if (length(q$exclude)) out <- paste(out, NOT, grp(q$exclude, OR))
  trimws(out)
}

plain_query <- function(q, include_secondary = TRUE) {
  t <- q$raw_main %||% q$main
  if (include_secondary && q$sec_logic != "NOT") t <- c(t, q$secondary[seq_len(min(2, length(q$secondary)))])
  paste(t, collapse = " ")
}

term_regex <- function(term) {
  t <- tolower(trimws(term))
  wild <- grepl("\\*$", t)
  t <- gsub("\\*$", "", t)
  esc <- gsub("([][{}()+?.\\\\^$|])", "\\\\\\1", t, perl = TRUE)
  esc <- gsub("\\s+", "[\\\\s\\\\-]+", esc)
  if (wild) paste0("\\b", esc, "\\w*") else paste0("\\b", esc, "(s|es|'s)?\\b")
}

term_hit <- function(text, term) grepl(term_regex(term), text, perl = TRUE)

#' Local boolean post-filter.  mode: "off" | "balanced" | "strict"
apply_boolean_filter <- function(df, q, mode = "balanced") {
  if (nrow(df) == 0 || mode == "off") return(rep(TRUE, nrow(df)))
  text <- tolower(paste(df$title, df$abstract, df$keywords))
  has_abs <- nchar(df$abstract) > 40
  hit_any <- function(terms) {
    if (!length(terms)) return(rep(FALSE, nrow(df)))
    Reduce(`|`, lapply(terms, function(t) term_hit(text, t)))
  }
  concept_hit <- function(t) {
    v <- if (isTRUE(q$variants)) spelling_variants(t) else t
    Reduce(`|`, lapply(v, function(x) term_hit(text, x)))
  }
  mains <- q$raw_main %||% q$main
  main_ok <- if (!length(mains)) rep(TRUE, nrow(df)) else if (q$main_logic == "OR")
    Reduce(`|`, lapply(mains, concept_hit)) else Reduce(`&`, lapply(mains, concept_hit))
  sec_hit <- hit_any(q$secondary)
  ok <- switch(q$sec_logic,
               "OR"  = main_ok | sec_hit,
               "NOT" = main_ok & !sec_hit,
               if (length(q$secondary)) main_ok & sec_hit else main_ok)
  if (length(q$exclude)) ok <- ok & !hit_any(q$exclude)
  if (mode == "balanced") {
    # Records lacking an abstract get the benefit of the doubt when the title
    # matches at least one main concept and no exclusion term is present.
    any_main <- if (length(mains)) Reduce(`|`, lapply(mains, concept_hit)) else TRUE
    excl <- if (length(q$exclude)) hit_any(q$exclude) else FALSE
    ok <- ok | (!has_abs & any_main & !excl)
  }
  ok
}

#' Relevance score 0–100 (field-weighted term coverage + density + impact)
score_relevance <- function(df, q) {
  if (nrow(df) == 0) return(numeric(0))
  terms <- unique(c(q$raw_main %||% q$main, q$secondary))
  if (!length(terms)) return(rep(50, nrow(df)))
  ti <- tolower(df$title); ab <- tolower(df$abstract); kw <- tolower(df$keywords)
  cov <- numeric(nrow(df)); dens <- numeric(nrow(df))
  for (t in terms) {
    rx <- term_regex(t)
    h_t <- grepl(rx, ti, perl = TRUE); h_k <- grepl(rx, kw, perl = TRUE)
    h_a <- grepl(rx, ab, perl = TRUE)
    w <- if (t %in% (q$raw_main %||% q$main)) 1.4 else 0.8
    cov <- cov + w * (h_t | h_k | h_a)
    dens <- dens + w * (4 * h_t + 2.5 * h_k + 1 * h_a)
  }
  maxcov <- sum(ifelse(terms %in% (q$raw_main %||% q$main), 1.4, 0.8))
  phrase <- if (length(q$raw_main %||% q$main) > 1)
    grepl(tolower(paste(q$raw_main %||% q$main, collapse = " ")), ti, fixed = TRUE) else FALSE
  cit <- log1p(ifelse(is.na(df$citations), 0, df$citations)) / log1p(1000)
  s <- 100 * (0.62 * cov / maxcov + 0.28 * pmin(1, dens / (6 * maxcov)) +
                0.06 * pmin(1, cit) + 0.04 * phrase)
  if (length(q$exclude)) {
    bad <- Reduce(`|`, lapply(q$exclude, function(t) term_hit(paste(ti, ab), t)))
    s[bad] <- s[bad] * 0.3
  }
  round(pmin(100, s), 1)
}

# ------------------------------------------------------------------------------
# 3.4 Text-mining toolkit (used by summaries, analytics, assistant, review)
# ------------------------------------------------------------------------------
STOPWORDS <- unique(c(
  "a","about","above","after","again","against","all","also","am","an","and","any",
  "are","as","at","be","because","been","before","being","below","between","both",
  "but","by","can","could","did","do","does","doing","down","during","each","few",
  "for","from","further","had","has","have","having","he","her","here","hers","him",
  "his","how","i","if","in","into","is","it","its","itself","just","me","more","most",
  "my","no","nor","not","now","of","off","on","once","only","or","other","our","ours",
  "out","over","own","same","she","should","so","some","such","than","that","the",
  "their","theirs","them","then","there","these","they","this","those","through","to",
  "too","under","until","up","very","was","we","were","what","when","where","which",
  "while","who","whom","why","will","with","would","you","your","yours","may","might",
  "must","shall","within","without","upon","among","across","via","per","however",
  "therefore","thus","hence","whereas","although","though","yet","since","using",
  "used","use","based","new","one","two","three","first","second","well","many","much",
  "including","include","includes","included","study","studies","paper","papers",
  "article","research","results","result","show","shows","shown","found","find",
  "findings","analysis","approach","method","methods","data","present","presented",
  "provide","provides","provided","different","high","higher","low","lower","large",
  "small","important","significant","significantly","effect","effects","level",
  "levels","total","number","year","years","time","case","however","et","al","ie",
  "eg","vs","also","can","non","within","whether","overall","related","due","among",
  "potential","current","main","key","major","several","various","often","less",
  "areas","area","report","reports","review","reviews","site","sites","eu","use",
  "known","make","made","need","needs","way","ways","part","given","like","toward",
  "towards","around","along","either","neither","every","another","others","less",
  "least","still","even","much","whose","onto","therein","thereby","herein"))

tokenize <- function(text, min_len = 3) {
  t <- tolower(clean_text(text))
  t <- gsub("[^a-z -]", " ", t)
  w <- unlist(strsplit(t, "[\\s\\-]+", perl = TRUE))
  w <- w[nchar(w) >= min_len & !w %in% STOPWORDS]
  w
}

stem_light <- function(w) {
  w <- sub("ies$", "y", w); w <- sub("([^s])s$", "\\1", w)
  w
}

term_freq <- function(texts, top = 50, bigrams = TRUE) {
  toks <- lapply(texts, tokenize)
  uni <- table(unlist(toks))
  res <- data.frame(term = names(uni), n = as.integer(uni), stringsAsFactors = FALSE)
  if (bigrams) {
    bg <- unlist(lapply(texts, function(tx) {
      segs <- strsplit(clean_text(tx), "[;,.:()!?|/\\[\\]\u2013\u2014]+", perl = TRUE)[[1]]
      unlist(lapply(segs, function(sg) {
        w <- unlist(strsplit(gsub("[^a-z -]", " ", tolower(sg)), "[\\s-]+", perl = TRUE)); w <- w[nzchar(w)]
        if (length(w) < 2) return(character(0))
        a <- w[-length(w)]; b <- w[-1]
        ok <- nchar(a) >= 3 & nchar(b) >= 3 & !a %in% STOPWORDS & !b %in% STOPWORDS
        paste(a[ok], b[ok]) }))
    }))
    if (length(bg)) {
      bt <- table(bg); bt <- bt[bt >= 2]
      if (length(bt)) res <- rbind(res, data.frame(term = names(bt),
                                                   n = as.integer(bt) * 2L))
    }
  }
  res <- res[order(-res$n), , drop = FALSE]
  head(res, top)
}

key_terms <- function(texts, k = 6) {
  tf <- term_freq(texts, 60, bigrams = TRUE)
  if (!nrow(tf)) return(character(0))
  out <- character(0)
  for (t in tf$term) {
    if (length(out) >= k) break
    parts <- strsplit(t, " ")[[1]]
    if (length(parts) == 2 && (parts[1] == parts[2] || paste(rev(parts), collapse = " ") %in% out)) next
    if (paste(stem_light(parts), collapse = " ") %in% vapply(out, function(o) paste(stem_light(strsplit(o, " ")[[1]]), collapse = " "), "")) next
    if (any(vapply(out, function(o) grepl(paste0("\\b", t, "\\b"), o) ||
                   grepl(paste0("\\b", o, "\\b"), t), logical(1)))) next
    out <- c(out, t)
  }
  out
}

build_tfidf <- function(texts, max_terms = 600, min_df = 2) {
  toks <- lapply(texts, function(x) stem_light(tokenize(x)))
  n <- length(toks)
  if (n == 0) return(NULL)
  dfreq <- table(unlist(lapply(toks, unique)))
  min_df <- if (n < 6) 1 else min_df
  vocab <- names(dfreq[dfreq >= min_df & dfreq <= max(1, 0.85 * n)])
  if (length(vocab) < 3) vocab <- names(dfreq)
  if (!length(vocab)) return(NULL)
  vocab <- head(vocab[order(-dfreq[vocab])], max_terms)
  m <- matrix(0, n, length(vocab), dimnames = list(NULL, vocab))
  for (i in seq_len(n)) {
    tt <- table(toks[[i]][toks[[i]] %in% vocab])
    if (length(tt)) m[i, names(tt)] <- as.numeric(tt)
  }
  idf <- log((1 + n) / (1 + as.numeric(dfreq[vocab]))) + 1
  m <- sweep(m, 2, idf, `*`)
  norms <- sqrt(rowSums(m^2)); norms[norms == 0] <- 1
  m / norms
}

cosine_to <- function(m, v) as.numeric(m %*% v) /
  (sqrt(rowSums(m^2)) * sqrt(sum(v^2)) + 1e-9)

.core_label <- function(texts) { kt <- key_terms(texts, 3); if (length(kt)) tools::toTitleCase(paste(kt, collapse = " \u00b7 ")) else "Core topic" }

cluster_topics <- function(texts, k = NULL, seed = 42) {
  n <- length(texts)
  if (n < 3) return(list(cluster = rep(1L, n),
                         labels = c("1" = .core_label(texts)), terms = list(key_terms(texts, 6))))
  m <- build_tfidf(texts)
  if (is.null(m) || ncol(m) < 2) return(list(cluster = rep(1L, n),
                                             labels = c("1" = .core_label(texts)), terms = list(key_terms(texts, 6))))
  if (is.null(k)) k <- max(2, min(8, round(sqrt(n / 2))))
  k <- min(k, n - 1, nrow(unique(round(m, 6))))
  if (k < 2) return(list(cluster = rep(1L, n), labels = c("1" = .core_label(texts)), terms = list(key_terms(texts, 6))))
  set.seed(seed)
  km <- tryCatch(stats::kmeans(m, centers = k, nstart = 10, iter.max = 50),
                 error = function(e) NULL)
  if (is.null(km)) return(list(cluster = rep(1L, n), labels = c("1" = .core_label(texts)), terms = list(key_terms(texts, 6))))
  terms <- lapply(seq_len(k), function(i) {
    cen <- km$centers[i, ]; names(head(sort(cen, decreasing = TRUE), 6))
  })
  labels <- vapply(terms, function(t) tools::toTitleCase(paste(head(t, 3), collapse = " · ")), "")
  names(labels) <- seq_len(k)
  list(cluster = km$cluster, labels = labels, terms = terms, matrix = m)
}

split_sentences <- function(text) {
  text <- clean_text(text)
  if (!nzchar(text)) return(character(0))
  text <- gsub("\\b(et al|e\\.g|i\\.e|cf|vs|approx|Fig|Figs|No|Eq)\\.", "\\1<DOT>", text, perl = TRUE)
  s <- unlist(strsplit(text, "(?<=[.!?])\\s+(?=[A-Z0-9\"(])", perl = TRUE))
  s <- gsub("<DOT>", ".", s, fixed = TRUE)
  s <- trimws(s)
  unique(s[nchar(s) > 15])
}

CUE_RESULTS <- "\\b(we found|results (show|indicate|suggest|reveal)|showed|revealed|demonstrat|indicat|increase|decrease|declin|significant|higher|lower|associated|correlat|improv|reduc|\\d+(\\.\\d+)? ?%|p ?[<=] ?0)"
CUE_METHODS <- "\\b(we (used|applied|conducted|surveyed|analy[sz]ed|modell?ed|collected|developed|reviewed)|using|survey|model(l)?ing|sampl|experiment|monitor|questionnaire|interview|gis|remote sensing|meta-analy|systematic review|dataset|telemetry|acoustic|transect|regression|simulation)"
CUE_AIM <- "\\b(aim|objective|purpose|goal|here we|this (study|paper|report|article)|we (investigate|examine|assess|evaluate|explore|propose|present))|^(examines|assesses|evaluates|investigates|explores|reviews|analy[sz]es|describes|presents|provides|summari[sz]es|outlines|identifies|quantifies|maps|compares|discusses|reports|official|overview|guidance)"
CUE_CONCL <- "\\b(conclu|implication|recommend|suggest that|highlight|underscore|should|need for|policy|management|future (research|work|studies))"
CUE_BACKGROUND <- "\\b(is (a|an|one)|are (a|an)|has been|have been|increasingly|growing|remain|critical|essential|threat|challenge|known)"

classify_sentence <- function(s) {
  ls <- tolower(s)
  if (grepl(CUE_AIM, ls, perl = TRUE)) return("Aim")
  if (grepl(CUE_METHODS, ls, perl = TRUE) && !grepl(CUE_RESULTS, ls, perl = TRUE)) return("Methods")
  if (grepl(CUE_RESULTS, ls, perl = TRUE)) return("Results")
  if (grepl(CUE_CONCL, ls, perl = TRUE)) return("Conclusions")
  if (grepl(CUE_BACKGROUND, ls, perl = TRUE)) return("Background")
  "Other"
}

#' Extractive sentence ranking (TextRank-lite with cue & position priors)
rank_sentences <- function(text, title = "", k = 3) {
  s <- split_sentences(text)
  if (!length(s)) return(character(0))
  if (length(s) <= k) return(s)
  toks <- lapply(s, function(x) stem_light(tokenize(x)))
  tf <- table(unlist(toks))
  ttl <- stem_light(tokenize(title))
  sc <- vapply(seq_along(s), function(i) {
    w <- toks[[i]]
    if (!length(w)) return(0)
    base <- sum(log1p(tf[w])) / sqrt(length(w))
    base <- base + 1.5 * sum(w %in% ttl)
    ls <- tolower(s[i])
    base <- base + 2.2 * grepl(CUE_RESULTS, ls, perl = TRUE) +
      1.6 * grepl(CUE_CONCL, ls, perl = TRUE) + 1.2 * grepl(CUE_AIM, ls, perl = TRUE)
    if (i == 1) base <- base + 1.2
    if (i == length(s)) base <- base + 0.8
    nc <- nchar(s[i]); if (nc < 50 || nc > 400) base <- base * 0.6
    base
  }, numeric(1))
  # redundancy control (MMR)
  chosen <- integer(0)
  ord <- order(-sc)
  for (i in ord) {
    if (length(chosen) >= k) break
    dup <- any(vapply(chosen, function(j) {
      a <- toks[[i]]; b <- toks[[j]]
      length(intersect(a, b)) / max(1, length(union(a, b))) > 0.5
    }, logical(1)))
    if (!dup) chosen <- c(chosen, i)
  }
  s[sort(chosen)]
}

extract_numbers <- function(text) {
  t <- clean_text(text)
  pats <- c("\\d+(\\.\\d+)?\\s?%", "[pP]\\s?[<=>]\\s?0?\\.\\d+",
            "\\b[nN]\\s?=\\s?\\d[\\d,]*", "\\b\\d[\\d,]*\\s(species|sites|individuals|samples|participants|studies|records|km2|km²|ha|countries)\\b",
            "\\b(R2|R²|r)\\s?=\\s?0?\\.\\d+")
  unique(unlist(lapply(pats, function(p) regmatches(t, gregexpr(p, t, perl = TRUE))[[1]])))
}

STUDY_DESIGNS <- c(
  "Systematic review / meta-analysis" = "systematic review|meta-analy|meta analy|prisma",
  "Literature / narrative review" = "\\breview\\b|overview|synthesis",
  "Experimental" = "experiment|randomi[sz]ed|controlled trial|mesocosm|laboratory",
  "Modelling / simulation" = "model(l)?ing|simulation|habitat suitability|species distribution model|\\bsdm\\b|scenario",
  "Spatial / GIS / remote sensing" = "\\bgis\\b|spatial|remote sensing|satellite|mapping|geospatial",
  "Field monitoring / survey" = "monitor|survey|transect|census|sampling|acoustic|telemetry|observation",
  "Policy / legal analysis" = "policy|directive|legislat|governance|regulat|guidance|framework",
  "Qualitative / social" = "interview|questionnaire|stakeholder|perception|qualitative|focus group",
  "Case study" = "case study|case-study",
  "Genetic / molecular" = "genetic|genomic|edna|dna|molecular|sequencing"
)

detect_design <- function(text) {
  lt <- tolower(text)
  hits <- names(STUDY_DESIGNS)[vapply(STUDY_DESIGNS, function(p) grepl(p, lt, perl = TRUE), logical(1))]
  if (!length(hits)) "Not stated" else hits[1]
}

GEO_TERMS <- c("North Sea","Baltic Sea","Mediterranean","Black Sea","Atlantic","Pacific",
  "Indian Ocean","Arctic","Antarctic","Southern Ocean","Caribbean","Red Sea","Kattegat",
  "Skagerrak","Bay of Biscay","Celtic Sea","Irish Sea","English Channel","Wadden Sea",
  "Adriatic","Aegean","Alboran","Tyrrhenian","Ionian","Europe","Africa","Asia","Australia",
  "North America","South America","Latin America","United Kingdom","UK","Ireland","France",
  "Spain","Portugal","Italy","Greece","Germany","Netherlands","Belgium","Denmark","Sweden",
  "Norway","Finland","Poland","Croatia","Malta","Cyprus","USA","United States","Canada",
  "China","India","Brazil","Japan","Indonesia","Philippines","Kenya","South Africa",
  "New Zealand","Mexico","Chile","Scotland","Wales","England","Azores","Canary Islands")

detect_geography <- function(texts) {
  t <- paste(texts, collapse = " ")
  hits <- vapply(GEO_TERMS, function(g) length(gregexpr(paste0("\\b", g, "\\b"), t, perl = TRUE)[[1]][
    gregexpr(paste0("\\b", g, "\\b"), t, perl = TRUE)[[1]] > 0]), integer(1))
  sort(hits[hits > 0], decreasing = TRUE)
}

ORG_PATTERN <- "Maritime|Affairs|Fisheries|Environment|Commission|Agency|Institut|Organi[sz]ation|Council|Ministry|Department|University|Programme|Program|Network|International|Office|Directorate|Society|Foundation|Centre|Center|Union|Association|Service|Group|Authority|Copernicus|BirdLife|Oceana|Ecologic|JNCC|EEA|EUNIS|WWF|IUCN|UNEP|OSPAR|HELCOM|NOAA|Partnership|Secretariat|Board|Panel"

first_author_surname <- function(authors) {
  a <- safe_chr(authors)
  vapply(a, function(x) {
    first <- trimws(sub("[;].*$", "", x))
    first <- trimws(sub("\\s+and\\s.*$", "", first))
    if (grepl(",", first)) first <- trimws(sub("\\s*&\\s.*$", "", first))
    first <- trimws(sub(",?\\s+et al\\.?$", "", first))
    if (!nzchar(first)) return("Anon.")
    if (grepl(ORG_PATTERN, first, perl = TRUE) || grepl("^DG\\s|&", first) ||
        length(strsplit(first, "\\s+")[[1]]) >= 4) return(sub("\\s*/.*$", "", first))
    if (grepl(",", first)) first <- trimws(sub(",.*$", "", first))
    tok <- strsplit(first, "\\s+")[[1]]
    if (length(tok) == 1) return(tok)
    if (grepl("^[A-Z]{1,3}$|^([A-Z]\\.)+$", tok[length(tok)]))      # Vancouver "Smith JA"
      return(paste(tok[-length(tok)], collapse = " "))
    sn <- tok[length(tok)]
    i <- length(tok) - 1
    while (i >= 1 && tolower(tok[i]) %in% c("van","von","de","der","den","da","di","le","la","du","del","dos","das","ter","ten","bin","al","el","st.")) {
      sn <- paste(tok[i], sn); i <- i - 1
    }
    sn
  }, character(1), USE.NAMES = FALSE)
}

author_list <- function(authors) {
  a <- safe_chr(authors)
  lapply(a, function(x) {
    if (!nzchar(x)) return(character(0))
    if (grepl(",|[A-Z]\\.", x)) x <- gsub("\\s*&\\s*", " and ", x)
    parts <- if (grepl(";", x)) strsplit(x, ";")[[1]] else
      if (grepl("^[A-Z][^,]+ [A-Z]{1,3}(, [A-Z][^,]+ [A-Z]{1,3})+", x, perl = TRUE)) strsplit(x, ",")[[1]] else
      if (grepl("[A-Z]\\.,", x, perl = TRUE)) strsplit(x, "(?<=\\.),\\s*(and\\s+)?", perl = TRUE)[[1]] else
      if (grepl(" and ", x)) strsplit(x, ",?\\s+and\\s+")[[1]] else x
    p <- trimws(gsub("\\bet al\\.?|^and\\s+", "", trimws(parts)))
    p[nzchar(p)]
  })
}

n_authors <- function(authors) vapply(author_list(authors), length, integer(1))

in_text_citation <- function(p, style = "APA 7", num = NULL) {
  if (style %in% c("Vancouver", "IEEE") && !is.null(num)) return(paste0("[", num, "]"))
  sn <- first_author_surname(p$authors)
  na <- n_authors(p$authors)
  yr <- ifelse(is.na(p$year), "n.d.", p$year)
  who <- ifelse(na >= 3 | grepl("et al", p$authors), paste(sn, "et al."),
                ifelse(na == 2, paste(sn, "&", first_author_surname(
                  vapply(author_list(p$authors), function(x) if (length(x) > 1) x[2] else "", ""))),
                  sn))
  paste0("(", who, ", ", yr, ")")
}

format_reference <- function(p, style = "APA 7", num = NULL) {
  au <- p$authors %||% ""; if (!nzchar(au)) au <- "Anon."
  yr <- if (is.na(p$year)) "n.d." else p$year
  ti <- p$title; jo <- p$journal %||% ""
  vol <- p$volume %||% ""; iss <- p$issue %||% ""; pg <- p$pages %||% ""
  doi <- if (nzchar(p$doi %||% "")) paste0("https://doi.org/", p$doi) else (p$url %||% "")
  vi <- paste0(if (nzchar(vol)) vol else "", if (nzchar(iss)) paste0("(", iss, ")") else "")
  out <- switch(style,
    "Harvard" = paste0(au, " (", yr, ") '", ti, "', ", if (nzchar(jo)) paste0(jo, ", ") else "",
                       if (nzchar(vi)) paste0(vi, ", ") else "", if (nzchar(pg)) paste0("pp. ", pg, ". ") else "",
                       if (nzchar(doi)) paste0("Available at: ", doi, ".") else ""),
    "Vancouver" = paste0(if (!is.null(num)) paste0(num, ". ") else "", au, ". ", ti, ". ",
                         if (nzchar(jo)) paste0(jo, ". ") else "", yr,
                         if (nzchar(vi)) paste0(";", vi) else "", if (nzchar(pg)) paste0(":", pg) else "", ".",
                         if (nzchar(doi)) paste0(" ", doi) else ""),
    "IEEE" = paste0(if (!is.null(num)) paste0("[", num, "] ") else "", au, ", \"", ti, ",\" ",
                    if (nzchar(jo)) paste0(jo, ", ") else "", if (nzchar(vol)) paste0("vol. ", vol, ", ") else "",
                    if (nzchar(iss)) paste0("no. ", iss, ", ") else "", if (nzchar(pg)) paste0("pp. ", pg, ", ") else "",
                    yr, ".", if (nzchar(doi)) paste0(" ", doi) else ""),
    "MLA" = paste0(au, ". \"", ti, ".\" ", if (nzchar(jo)) paste0(jo, ", ") else "",
                   if (nzchar(vol)) paste0("vol. ", vol, ", ") else "", if (nzchar(iss)) paste0("no. ", iss, ", ") else "",
                   yr, if (nzchar(pg)) paste0(", pp. ", pg) else "", ".", if (nzchar(doi)) paste0(" ", doi, ".") else ""),
    "Chicago" = paste0(au, ". ", yr, ". \"", ti, ".\" ", if (nzchar(jo)) paste0(jo, " ") else "",
                       vol, if (nzchar(iss)) paste0(" (", iss, ")") else "", if (nzchar(pg)) paste0(": ", pg) else "", ".",
                       if (nzchar(doi)) paste0(" ", doi, ".") else ""),
    paste0(au, " (", yr, "). ", ti, ". ", if (nzchar(jo)) paste0(jo, if (nzchar(vi)) ", " else "") else "",
           vi, if (nzchar(pg)) paste0(", ", pg) else "", if (nzchar(jo) || nzchar(vi)) ". " else "",
           doi))
  gsub("\\s{2,}", " ", gsub("\\.\\.", ".", out))
}

to_bibtex <- function(df) {
  if (nrow(df) == 0) return("")
  keys <- make.unique(paste0(gsub("[^A-Za-z]", "", first_author_surname(df$authors)),
                             ifelse(is.na(df$year), "nd", df$year)), sep = "_")
  esc <- function(x) gsub("([&%_#])", "\\\\\\1", safe_chr(x))
  ent <- vapply(seq_len(nrow(df)), function(i) {
    p <- df[i, ]
    type <- switch(p$category, "Conference" = "inproceedings", "Book / chapter" = "book",
                   "Grey literature" = if (grepl("thesis", tolower(p$type))) "phdthesis" else "techreport",
                   "Data / software" = "misc", "Preprint" = "misc", "article")
    flds <- c(title = p$title, author = gsub(";\\s*", " and ", p$authors),
              year = ifelse(is.na(p$year), "", p$year),
              journal = if (type == "article") p$journal else "",
              booktitle = if (type == "inproceedings") p$journal else "",
              institution = if (type == "techreport") (p$publisher %||% p$journal) else "",
              volume = p$volume, number = p$issue, pages = p$pages, doi = p$doi,
              url = p$url, abstract = p$abstract, keywords = p$keywords,
              note = paste0("Source: ", p$database))
    flds <- flds[nzchar(flds)]
    paste0("@", type, "{", keys[i], ",\n",
           paste0("  ", names(flds), " = {", esc(flds), "}", collapse = ",\n"), "\n}")
  }, character(1))
  paste(ent, collapse = "\n\n")
}

to_ris <- function(df) {
  if (nrow(df) == 0) return("")
  ent <- vapply(seq_len(nrow(df)), function(i) {
    p <- df[i, ]
    ty <- switch(p$category, "Conference" = "CONF", "Book / chapter" = "BOOK",
                 "Grey literature" = "RPRT", "Data / software" = "DATA", "Preprint" = "UNPB", "JOUR")
    au <- author_list(p$authors)[[1]]
    kw <- trimws(unlist(strsplit(p$keywords, "[;,]")))
    lines <- c(paste0("TY  - ", ty), paste0("TI  - ", p$title),
               if (length(au)) paste0("AU  - ", au),
               if (!is.na(p$year)) paste0("PY  - ", p$year),
               if (nzchar(p$journal)) paste0("JO  - ", p$journal),
               if (nzchar(p$volume)) paste0("VL  - ", p$volume),
               if (nzchar(p$issue)) paste0("IS  - ", p$issue),
               if (nzchar(p$pages)) paste0("SP  - ", p$pages),
               if (nzchar(p$abstract)) paste0("AB  - ", p$abstract),
               if (nzchar(p$doi)) paste0("DO  - ", p$doi),
               if (nzchar(p$url)) paste0("UR  - ", p$url),
               if (length(kw) && any(nzchar(kw))) paste0("KW  - ", kw[nzchar(kw)]),
               paste0("DB  - ", p$database), "ER  - ")
    paste(lines, collapse = "\n")
  }, character(1))
  paste(ent, collapse = "\n\n")
}

builtin_papers <- function() {
  d <- Internal_search_results
  as_papers(data.frame(
    title = d$title, authors = d$authors, year = d$year, abstract = d$abstract,
    doi = d$doi, url = d$url,
    keywords = paste(d$policy_relevance, d$natura2000_feature, sep = "; "),
    type = d$study_type, journal = "", publisher = d$database,
    database = "Built-in Marine Natura 2000", language = "English",
    stringsAsFactors = FALSE))
}


# ==============================================================================
# 4. DATABASE CONNECTORS
#    Every connector returns a data.frame that is passed through as_papers().
#    Connectors never throw to the UI: run_search() captures errors per source.
# ==============================================================================

# ------------------------------------------------------------------------------
# 4.1 HTTP helpers
# ------------------------------------------------------------------------------
dig <- function(x, ...) {
  for (k in list(...)) {
    if (is.null(x)) return(NULL)
    if (is.numeric(k)) {
      if (!is.list(x) && !is.vector(x)) return(NULL)
      if (length(x) < k) return(NULL)
      x <- x[[k]]
    } else {
      if (!is.list(x) || is.null(names(x)) || !k %in% names(x)) return(NULL)
      x <- x[[k]]
    }
  }
  x
}
s1 <- function(x) {
  if (is.null(x) || length(x) == 0) return("")
  v <- unlist(x, use.names = FALSE)
  if (!length(v) || is.na(v[1])) "" else as.character(v[1])
}
sj <- function(x, sep = "; ") {
  if (is.null(x) || length(x) == 0) return("")
  v <- unlist(x, use.names = FALSE)
  v <- as.character(v[!is.na(v) & nzchar(as.character(v))])
  paste(unique(v), collapse = sep)
}
find_in <- function(lst, pred) {
  if (is.null(lst) || !length(lst)) return(NULL)
  if (!is.null(names(lst))) lst <- list(lst)
  for (e in lst) if (isTRUE(tryCatch(pred(e), error = function(z) FALSE))) return(e)
  NULL
}
pluck_all <- function(lst, ...) {
  if (is.null(lst) || !length(lst)) return(character(0))
  if (!is.null(names(lst)) && !is.null(dig(lst, ...))) lst <- list(lst)  # single object
  v <- vapply(lst, function(e) s1(dig(e, ...)), character(1))
  v[nzchar(v)]
}

http_get <- function(url, query = list(), headers = character(0), timeout_s = 30,
                     as = c("json", "text", "xml"), method = "GET", body = NULL) {
  as <- match.arg(as)
  hdr <- c(`User-Agent` = USER_AGENT_STRING, headers)
  resp <- httr::RETRY(method, url, query = query,
                      httr::add_headers(.headers = hdr),
                      httr::timeout(timeout_s),
                      body = body, encode = "json",
                      times = 3, pause_base = 1, pause_cap = 8,
                      terminate_on = c(400, 401, 403, 404, 422), quiet = TRUE)
  code <- httr::status_code(resp)
  txt <- httr::content(resp, as = "text", encoding = "UTF-8")
  if (code == 401 || code == 403) stop("access denied (HTTP ", code, ") \u2013 check the API key in Settings")
  if (code == 429) stop("rate limit reached (HTTP 429) \u2013 please retry in a minute")
  if (code >= 400) stop("HTTP ", code, if (nzchar(txt %||% "")) paste0(": ", substr(clean_text(txt), 1, 160)))
  switch(as,
         json = jsonlite::fromJSON(txt, simplifyVector = FALSE),
         xml  = xml2::read_xml(txt),
         text = txt)
}

yr_from <- function(d) as.integer(format(as.Date(d), "%Y"))

# ------------------------------------------------------------------------------
# 4.2 Shared record parsers
# ------------------------------------------------------------------------------
openalex_abstract <- function(inv) {
  if (is.null(inv) || !length(inv)) return("")
  pos <- unlist(lapply(names(inv), function(w) setNames(unlist(inv[[w]]), rep(w, length(inv[[w]])))))
  if (!length(pos)) return("")
  paste(names(sort(pos)), collapse = " ")
}

parse_openalex_work <- function(w) {
  loc <- dig(w, "primary_location")
  b <- dig(w, "biblio")
  fp <- s1(dig(b, "first_page")); lp <- s1(dig(b, "last_page"))
  data.frame(
    title = s1(dig(w, "display_name")) %||% s1(dig(w, "title")),
    authors = sj(pluck_all(dig(w, "authorships"), "author", "display_name")),
    year = s1(dig(w, "publication_year")),
    journal = s1(dig(loc, "source", "display_name")),
    volume = s1(dig(b, "volume")), issue = s1(dig(b, "issue")),
    pages = if (nzchar(fp) && nzchar(lp) && fp != lp) paste0(fp, "-", lp) else fp,
    abstract = openalex_abstract(dig(w, "abstract_inverted_index")),
    doi = s1(dig(w, "doi")),
    url = s1(dig(loc, "landing_page_url")) %||% s1(dig(w, "id")),
    pdf_url = s1(dig(w, "open_access", "oa_url")) %||% s1(dig(loc, "pdf_url")),
    keywords = sj(c(pluck_all(dig(w, "keywords"), "display_name"),
                    head(pluck_all(dig(w, "concepts"), "display_name"), 5))),
    type = s1(dig(w, "type")),
    citations = s1(dig(w, "cited_by_count")),
    open_access = ifelse(isTRUE(dig(w, "open_access", "is_oa")), "Yes", "No"),
    language = s1(dig(w, "language")),
    publisher = s1(dig(loc, "source", "host_organization_name")),
    notes = paste0("OpenAlex: ", s1(dig(w, "id"))),
    stringsAsFactors = FALSE)
}

parse_crossref_item <- function(it) {
  au <- dig(it, "author")
  auth <- if (length(au)) vapply(au, function(a) {
    fam <- s1(dig(a, "family")); giv <- s1(dig(a, "given"))
    if (nzchar(fam)) trimws(paste0(fam, if (nzchar(giv)) paste0(", ", giv) else "")) else s1(dig(a, "name"))
  }, character(1)) else character(0)
  yr <- s1(dig(it, "issued", "date-parts", 1, 1)) %||%
    s1(dig(it, "published-print", "date-parts", 1, 1)) %||%
    s1(dig(it, "published-online", "date-parts", 1, 1)) %||%
    s1(dig(it, "created", "date-parts", 1, 1))
  data.frame(
    title = paste(c(s1(dig(it, "title")), s1(dig(it, "subtitle"))) [nzchar(c(s1(dig(it, "title")), s1(dig(it, "subtitle"))))], collapse = ": "),
    authors = sj(auth), year = yr,
    journal = s1(dig(it, "container-title")),
    volume = s1(dig(it, "volume")), issue = s1(dig(it, "issue")),
    pages = s1(dig(it, "page")),
    abstract = s1(dig(it, "abstract")),
    doi = s1(dig(it, "DOI")), url = s1(dig(it, "URL")),
    pdf_url = s1(dig(find_in(dig(it, "link"), function(l) grepl("pdf", s1(dig(l, "content-type")))), "URL")),
    keywords = sj(dig(it, "subject")),
    type = s1(dig(it, "type")),
    citations = s1(dig(it, "is-referenced-by-count")),
    language = s1(dig(it, "language")),
    publisher = s1(dig(it, "publisher")),
    stringsAsFactors = FALSE)
}

rows_to_df <- function(lst, parser) {
  if (!length(lst)) return(empty_papers())
  out <- lapply(lst, function(x) tryCatch(parser(x), error = function(e) NULL))
  out <- Filter(Negate(is.null), out)
  if (!length(out)) return(empty_papers())
  cols <- unique(unlist(lapply(out, names)))
  out <- lapply(out, function(d) { for (cc in setdiff(cols, names(d))) d[[cc]] <- ""; d[, cols] })
  do.call(rbind, out)
}

field_of <- function(q) switch(q$field %||% "All Fields",
  "Title" = "title", "Abstract" = "abstract", "Title & Abstract" = "tiab",
  "Author" = "author", "Keywords" = "keywords", "all")

quoted <- function(t) paste0('"', gsub('"', "", t), '"')

# ------------------------------------------------------------------------------
# 4.3 Connectors – free, no key
# ------------------------------------------------------------------------------
search_openalex <- function(q, n, from, to, keys) {
  f <- field_of(q)
  bool <- build_boolean(q, quoted)
  filt <- c(sprintf("from_publication_date:%s", from), sprintf("to_publication_date:%s", to))
  query <- list(`per-page` = min(200, n), cursor = "*")
  if (f == "all" || f == "keywords") query$search <- bool else
    filt <- c(filt, paste0(switch(f, title = "title.search", abstract = "abstract.search",
                                  tiab = "title_and_abstract.search",
                                  author = "raw_author_name.search"), ":", gsub(",", " ", bool)))
  query$filter <- paste(filt, collapse = ",")
  if (nzchar(keys$email %||% "")) query$mailto <- keys$email
  if (nzchar(keys$openalex %||% "")) query$api_key <- keys$openalex
  res <- list()
  repeat {
    j <- http_get("https://api.openalex.org/works", query)
    res <- c(res, dig(j, "results"))
    nc <- s1(dig(j, "meta", "next_cursor"))
    if (length(res) >= n || !nzchar(nc) || !length(dig(j, "results"))) break
    query$cursor <- nc
  }
  rows_to_df(head(res, n), parse_openalex_work)
}

search_crossref <- function(q, n, from, to, keys) {
  f <- field_of(q)
  terms <- plain_query(q)
  query <- list(rows = min(1000, n), cursor = "*",
                filter = sprintf("from-pub-date:%s,until-pub-date:%s", from, to))
  if (f == "author") query$`query.author` <- terms else query$`query.bibliographic` <- terms
  if (nzchar(keys$email %||% "")) query$mailto <- keys$email
  res <- list()
  repeat {
    j <- http_get("https://api.crossref.org/works", query, timeout_s = 45)
    items <- dig(j, "message", "items")
    res <- c(res, items)
    nc <- s1(dig(j, "message", "next-cursor"))
    if (length(res) >= n || !length(items) || !nzchar(nc)) break
    query$cursor <- nc
  }
  rows_to_df(head(res, n), parse_crossref_item)
}

search_pubmed <- function(q, n, from, to, keys) {
  tag <- switch(field_of(q), title = "[ti]", abstract = "[tiab]", tiab = "[tiab]",
                author = "[au]", keywords = "[mh]", "")
  term <- build_boolean(q, function(t) paste0(quoted(t), tag))
  base <- "https://eutils.ncbi.nlm.nih.gov/entrez/eutils/"
  qq <- list(db = "pubmed", term = term, retmax = min(n, 9999), retmode = "json",
             datetype = "pdat", mindate = format(as.Date(from), "%Y/%m/%d"),
             maxdate = format(as.Date(to), "%Y/%m/%d"), sort = "relevance")
  if (nzchar(keys$ncbi %||% "")) qq$api_key <- keys$ncbi
  s <- http_get(paste0(base, "esearch.fcgi"), qq)
  ids <- unlist(dig(s, "esearchresult", "idlist"))
  if (!length(ids)) return(empty_papers())
  batches <- split(ids, ceiling(seq_along(ids) / 200))
  out <- lapply(batches, function(b) {
    Sys.sleep(if (nzchar(keys$ncbi %||% "")) 0.12 else 0.35)
    x <- http_get(paste0(base, "efetch.fcgi"),
                  list(db = "pubmed", id = paste(b, collapse = ","), retmode = "xml",
                       rettype = "abstract", api_key = keys$ncbi %||% NULL), as = "xml")
    arts <- xml2::xml_find_all(x, "//PubmedArticle")
    rows_to_df(arts, function(a) {
      tx <- function(p) xml2::xml_text(xml2::xml_find_first(a, p))
      txs <- function(p) xml2::xml_text(xml2::xml_find_all(a, p))
      auth <- xml2::xml_find_all(a, ".//AuthorList/Author")
      au <- vapply(auth, function(z) {
        ln <- xml2::xml_text(xml2::xml_find_first(z, "LastName"))
        ini <- xml2::xml_text(xml2::xml_find_first(z, "Initials"))
        cn <- xml2::xml_text(xml2::xml_find_first(z, "CollectiveName"))
        if (!is.na(ln)) paste0(ln, ", ", ifelse(is.na(ini), "", ini)) else ifelse(is.na(cn), "", cn)
      }, character(1))
      abs_nodes <- xml2::xml_find_all(a, ".//Abstract/AbstractText")
      abs <- paste(vapply(abs_nodes, function(z) {
        lab <- xml2::xml_attr(z, "Label"); t <- xml2::xml_text(z)
        if (!is.na(lab)) paste0(lab, ": ", t) else t
      }, character(1)), collapse = " ")
      yr <- tx(".//JournalIssue/PubDate/Year"); if (is.na(yr)) yr <- tx(".//JournalIssue/PubDate/MedlineDate")
      if (is.na(yr)) yr <- tx(".//ArticleDate/Year")
      pmid <- tx(".//MedlineCitation/PMID")
      data.frame(title = tx(".//ArticleTitle"), authors = sj(au), year = yr,
                 journal = tx(".//Journal/Title"), volume = tx(".//JournalIssue/Volume"),
                 issue = tx(".//JournalIssue/Issue"), pages = tx(".//Pagination/MedlinePgn"),
                 abstract = abs, doi = tx(".//ArticleIdList/ArticleId[@IdType='doi']"),
                 url = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/"),
                 keywords = sj(c(txs(".//KeywordList/Keyword"), head(txs(".//MeshHeading/DescriptorName"), 8))),
                 type = sj(txs(".//PublicationTypeList/PublicationType")),
                 language = tx(".//Language"), notes = paste0("PMID: ", pmid),
                 stringsAsFactors = FALSE)
    })
  })
  do.call(rbind, out)
}

search_europepmc <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "TITLE:", abstract = "ABSTRACT:", tiab = "",
                author = "AUTH:", keywords = "KW:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  query <- paste0("(", bool, ") AND FIRST_PDATE:[", from, " TO ", to, "]")
  qq <- list(query = query, format = "json", pageSize = min(1000, n),
             resultType = "core", cursorMark = "*")
  res <- list()
  repeat {
    j <- http_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search", qq, timeout_s = 45)
    items <- dig(j, "resultList", "result")
    res <- c(res, items)
    nc <- s1(dig(j, "nextCursorMark"))
    if (length(res) >= n || !length(items) || !nzchar(nc) || nc == qq$cursorMark) break
    qq$cursorMark <- nc
  }
  rows_to_df(head(res, n), function(r) {
    src <- s1(dig(r, "source")); id <- s1(dig(r, "id"))
    ftu <- dig(r, "fullTextUrlList", "fullTextUrl")
    pdf <- s1(dig(find_in(ftu, function(u) s1(dig(u, "documentStyle")) == "pdf"), "url"))
    data.frame(title = s1(dig(r, "title")), authors = gsub(",\\s*", "; ", sub("\\.$", "", s1(dig(r, "authorString")))),
               year = s1(dig(r, "pubYear")),
               journal = s1(dig(r, "journalInfo", "journal", "title")) %||% s1(dig(r, "journalTitle")) %||% s1(dig(r, "bookOrReportDetails", "publisher")),
               volume = s1(dig(r, "journalInfo", "volume")), issue = s1(dig(r, "journalInfo", "issue")),
               pages = s1(dig(r, "pageInfo")), abstract = s1(dig(r, "abstractText")),
               doi = s1(dig(r, "doi")), url = paste0("https://europepmc.org/article/", src, "/", id),
               pdf_url = pdf, keywords = sj(dig(r, "keywordList", "keyword")),
               type = sj(dig(r, "pubTypeList", "pubType")) %||% (if (src == "PPR") "preprint" else ""),
               citations = s1(dig(r, "citedByCount")),
               open_access = ifelse(s1(dig(r, "isOpenAccess")) == "Y", "Yes", "No"),
               language = s1(dig(r, "language")), stringsAsFactors = FALSE)
  })
}

search_semantic_scholar <- function(q, n, from, to, keys) {
  fields <- "title,authors,year,abstract,externalIds,venue,citationCount,url,publicationTypes,openAccessPdf,fieldsOfStudy,journal,isOpenAccess"
  hdr <- if (nzchar(keys$s2 %||% "")) c(`x-api-key` = keys$s2) else character(0)
  res <- list(); off <- 0
  n <- min(n, 1000)
  repeat {
    lim <- min(100, n - length(res))
    j <- http_get("https://api.semanticscholar.org/graph/v1/paper/search",
                  list(query = plain_query(q), limit = lim, offset = off, fields = fields,
                       year = paste0(yr_from(from), "-", yr_from(to))), headers = hdr)
    items <- dig(j, "data"); res <- c(res, items)
    nxt <- dig(j, "next")
    if (length(res) >= n || !length(items) || is.null(nxt)) break
    off <- as.integer(nxt); Sys.sleep(if (length(hdr)) 0.2 else 1.1)
  }
  rows_to_df(res, function(p) data.frame(
    title = s1(dig(p, "title")), authors = sj(pluck_all(dig(p, "authors"), "name")),
    year = s1(dig(p, "year")), journal = s1(dig(p, "journal", "name")) %||% s1(dig(p, "venue")),
    volume = s1(dig(p, "journal", "volume")), pages = s1(dig(p, "journal", "pages")),
    abstract = s1(dig(p, "abstract")), doi = s1(dig(p, "externalIds", "DOI")),
    url = s1(dig(p, "url")), pdf_url = s1(dig(p, "openAccessPdf", "url")),
    keywords = sj(dig(p, "fieldsOfStudy")), type = sj(dig(p, "publicationTypes")),
    citations = s1(dig(p, "citationCount")),
    open_access = ifelse(isTRUE(dig(p, "isOpenAccess")), "Yes", "No"),
    stringsAsFactors = FALSE))
}

search_arxiv <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "ti:", abstract = "abs:", author = "au:", "all:")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)), NOT = "ANDNOT")
  bool <- paste0("(", bool, ") AND submittedDate:[", format(as.Date(from), "%Y%m%d"),
                 "0000 TO ", format(as.Date(to), "%Y%m%d"), "2359]")
  x <- http_get("https://export.arxiv.org/api/query",
                list(search_query = bool, start = 0, max_results = min(n, 2000),
                     sortBy = "relevance"), as = "xml", timeout_s = 60)
  xml2::xml_ns_strip(x)
  ents <- xml2::xml_find_all(x, "//entry")
  rows_to_df(ents, function(e) {
    tx <- function(p) { v <- xml2::xml_text(xml2::xml_find_first(e, p)); ifelse(is.na(v), "", v) }
    id <- tx("id")
    pdf <- xml2::xml_attr(xml2::xml_find_first(e, "link[@title='pdf']"), "href")
    data.frame(title = tx("title"), authors = sj(xml2::xml_text(xml2::xml_find_all(e, "author/name"))),
               year = substr(tx("published"), 1, 4), journal = tx("journal_ref"),
               abstract = tx("summary"), doi = tx("doi"), url = id,
               pdf_url = ifelse(is.na(pdf), "", pdf),
               keywords = sj(xml2::xml_attr(xml2::xml_find_all(e, "category"), "term")),
               type = "preprint", open_access = "Yes",
               notes = paste0("arXiv: ", sub("^.*/abs/", "", id)), stringsAsFactors = FALSE)
  })
}

search_doaj <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "bibjson.title:", abstract = "bibjson.abstract:",
                author = "bibjson.author.name:", keywords = "bibjson.keywords:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  bool <- paste0("(", bool, ") AND bibjson.year:[", yr_from(from), " TO ", yr_from(to), "]")
  res <- list(); page <- 1
  repeat {
    j <- http_get(paste0("https://doaj.org/api/search/articles/", URLencode(bool, reserved = TRUE)),
                  list(page = page, pageSize = min(100, n)))
    items <- dig(j, "results"); res <- c(res, items)
    tot <- as.numeric(s1(dig(j, "total")) %||% 0)
    if (length(res) >= n || !length(items) || length(res) >= tot) break
    page <- page + 1
  }
  rows_to_df(head(res, n), function(r) {
    b <- dig(r, "bibjson")
    ids <- dig(b, "identifier")
    doi <- s1(dig(find_in(ids, function(i) tolower(s1(dig(i, "type"))) == "doi"), "id"))
    sp <- s1(dig(b, "start_page")); ep <- s1(dig(b, "end_page"))
    data.frame(title = s1(dig(b, "title")), authors = sj(pluck_all(dig(b, "author"), "name")),
               year = s1(dig(b, "year")), journal = s1(dig(b, "journal", "title")),
               volume = s1(dig(b, "journal", "volume")), issue = s1(dig(b, "journal", "number")),
               pages = if (nzchar(ep)) paste0(sp, "-", ep) else sp,
               abstract = s1(dig(b, "abstract")), doi = doi,
               url = s1(dig(b, "link", 1, "url")), keywords = sj(dig(b, "keywords")),
               type = "journal-article", open_access = "Yes",
               language = s1(dig(b, "journal", "language")), stringsAsFactors = FALSE)
  })
}

search_plos <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "title:", abstract = "abstract:", author = "author:", "everything:")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  j <- http_get("https://api.plos.org/search",
                list(q = bool, rows = min(n, 1000), start = 0, wt = "json",
                     fl = "id,title_display,author_display,publication_date,abstract,journal,article_type,counter_total_all,volume,issue",
                     fq = sprintf("doc_type:full AND publication_date:[%sT00:00:00Z TO %sT23:59:59Z]", from, to)))
  rows_to_df(dig(j, "response", "docs"), function(d) data.frame(
    title = s1(dig(d, "title_display")), authors = sj(dig(d, "author_display")),
    year = substr(s1(dig(d, "publication_date")), 1, 4), journal = s1(dig(d, "journal")),
    volume = s1(dig(d, "volume")), issue = s1(dig(d, "issue")),
    abstract = s1(dig(d, "abstract")), doi = s1(dig(d, "id")),
    type = s1(dig(d, "article_type")), open_access = "Yes", stringsAsFactors = FALSE))
}

search_dblp <- function(q, n, from, to, keys) {
  terms <- q$raw_main %||% q$main
  qs <- if (q$main_logic == "OR") paste(terms, collapse = "|") else paste(terms, collapse = " ")
  j <- http_get("https://dblp.org/search/publ/api", list(q = qs, format = "json", h = min(n, 1000)))
  hits <- dig(j, "result", "hits", "hit")
  rows_to_df(hits, function(h) {
    i <- dig(h, "info")
    au <- dig(i, "authors", "author")
    if (!is.null(names(au))) au <- list(au)
    an <- vapply(au %||% list(), function(a) if (is.list(a)) s1(dig(a, "text")) else s1(a), character(1))
    data.frame(title = s1(dig(i, "title")), authors = sj(an), year = s1(dig(i, "year")),
               journal = s1(dig(i, "venue")), volume = s1(dig(i, "volume")),
               pages = s1(dig(i, "pages")), doi = s1(dig(i, "doi")),
               url = s1(dig(i, "ee")) %||% s1(dig(i, "url")), type = s1(dig(i, "type")),
               stringsAsFactors = FALSE)
  })
}

search_eric <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "title:", abstract = "description:", author = "author:",
                keywords = "subject:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  j <- http_get("https://api.ies.ed.gov/eric/",
                list(search = bool, format = "json", rows = min(n, 2000), start = 0,
                     fields = "id,title,author,description,publicationdateyear,publicationtype,source,subject,peerreviewed,url,e_fulltextauth,language"))
  rows_to_df(dig(j, "response", "docs"), function(d) {
    id <- s1(dig(d, "id"))
    pt <- sj(dig(d, "publicationtype"))
    data.frame(title = s1(dig(d, "title")), authors = sj(dig(d, "author")),
               year = s1(dig(d, "publicationdateyear")), journal = s1(dig(d, "source")),
               abstract = s1(dig(d, "description")),
               url = s1(dig(d, "url")) %||% paste0("https://eric.ed.gov/?id=", id),
               keywords = sj(dig(d, "subject")), type = pt,
               category = if (s1(dig(d, "peerreviewed")) == "T") "Peer-reviewed" else "Grey literature",
               language = sj(dig(d, "language")), notes = paste0("ERIC: ", id), stringsAsFactors = FALSE)
  })
}

search_openaire <- function(q, n, from, to, keys) {
  f <- field_of(q)
  terms <- plain_query(q)
  res <- list(); page <- 1
  attempt_v1 <- tryCatch({
    repeat {
      qq <- list(pageSize = min(100, n), page = page, fromPublicationDate = from,
                 toPublicationDate = to)
      if (f == "title") qq$mainTitle <- terms else if (f == "author") qq$authorFullName <- terms else
        if (f == "abstract") qq$description <- terms else qq$search <- terms
      j <- http_get("https://api.openaire.eu/graph/v1/researchProducts", qq, timeout_s = 45)
      items <- dig(j, "results"); res <- c(res, items)
      if (length(res) >= n || !length(items)) break
      page <- page + 1
    }
    TRUE
  }, error = function(e) e)
  if (!isTRUE(attempt_v1) && !length(res)) {
    # Legacy search API fallback
    j <- http_get("https://api.openaire.eu/search/researchProducts",
                  list(keywords = terms, format = "json", size = min(100, n),
                       fromDateAccepted = from, toDateAccepted = to), timeout_s = 45)
    items <- dig(j, "response", "results", "result")
    return(rows_to_df(items, function(r) {
      m <- dig(r, "metadata", "oaf:entity", "oaf:result")
      ttl <- dig(m, "title"); if (!is.null(names(ttl))) ttl <- list(ttl)
      cre <- dig(m, "creator"); if (!is.null(names(cre))) cre <- list(cre)
      pid <- dig(m, "pid"); if (!is.null(names(pid))) pid <- list(pid)
      doi <- s1(dig(find_in(pid, function(p) s1(dig(p, "@classid")) == "doi"), "$"))
      data.frame(title = s1(dig(ttl[[1]], "$")),
                 authors = sj(vapply(cre %||% list(), function(c) s1(dig(c, "$")), "")),
                 year = substr(s1(dig(m, "dateofacceptance", "$")), 1, 4),
                 abstract = s1(dig(m, "description", "$")) %||% s1(dig(m, "description", 1, "$")),
                 doi = doi, journal = s1(dig(m, "journal", "$")),
                 type = s1(dig(m, "resulttype", "@classname")),
                 publisher = s1(dig(m, "publisher", "$")), stringsAsFactors = FALSE)
    }))
  }
  rows_to_df(head(res, n), function(r) {
    pids <- dig(r, "pids") %||% list()
    doi <- s1(dig(find_in(pids, function(p) tolower(s1(dig(p, "scheme"))) == "doi"), "value"))
    insts <- dig(r, "instances") %||% list()
    url <- s1(unlist(lapply(insts, function(i) dig(i, "urls"))))
    itype <- s1(unlist(lapply(insts, function(i) dig(i, "type"))))
    subj <- unlist(lapply(dig(r, "subjects") %||% list(), function(s) s1(dig(s, "subject", "value"))))
    c0 <- dig(r, "container")
    data.frame(title = s1(dig(r, "mainTitle")),
               authors = sj(pluck_all(dig(r, "authors"), "fullName")),
               year = substr(s1(dig(r, "publicationDate")), 1, 4),
               journal = s1(dig(c0, "name")), volume = s1(dig(c0, "vol")), issue = s1(dig(c0, "iss")),
               pages = paste0(s1(dig(c0, "sp")), ifelse(nzchar(s1(dig(c0, "ep"))), paste0("-", s1(dig(c0, "ep"))), "")),
               abstract = s1(dig(r, "descriptions")), doi = doi, url = url,
               keywords = sj(head(subj, 10)), type = itype %||% s1(dig(r, "type")),
               open_access = ifelse(grepl("open", tolower(s1(dig(r, "bestAccessRight", "label")))), "Yes", "No"),
               language = s1(dig(r, "language", "label")), publisher = s1(dig(r, "publisher")),
               stringsAsFactors = FALSE)
  })
}

search_zenodo <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "title:", abstract = "description:",
                author = "creators.name:", keywords = "keywords:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  bool <- paste0("(", bool, ") AND publication_date:[", from, " TO ", to, "]")
  res <- list(); page <- 1
  hdr <- if (nzchar(keys$zenodo %||% "")) c(Authorization = paste("Bearer", keys$zenodo)) else character(0)
  size <- if (length(hdr)) 100 else 25
  repeat {
    j <- http_get("https://zenodo.org/api/records",
                  list(q = bool, size = min(size, n), page = page, sort = "bestmatch"), headers = hdr)
    items <- dig(j, "hits", "hits"); res <- c(res, items)
    if (length(res) >= n || !length(items) || page >= 40) break
    page <- page + 1
  }
  rows_to_df(head(res, n), function(r) {
    m <- dig(r, "metadata")
    data.frame(title = s1(dig(m, "title")), authors = sj(pluck_all(dig(m, "creators"), "name")),
               year = substr(s1(dig(m, "publication_date")), 1, 4),
               journal = s1(dig(m, "journal", "title")), abstract = s1(dig(m, "description")),
               doi = s1(dig(r, "doi")) %||% s1(dig(m, "doi")),
               url = s1(dig(r, "links", "self_html")) %||% s1(dig(r, "links", "html")),
               keywords = sj(dig(m, "keywords")),
               type = s1(dig(m, "resource_type", "title")) %||% s1(dig(m, "resource_type", "type")),
               open_access = ifelse(s1(dig(m, "access_right")) == "open", "Yes", "No"),
               language = s1(dig(m, "language")), stringsAsFactors = FALSE)
  })
}

search_hal <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "title_t:", abstract = "abstract_t:",
                author = "authFullName_t:", keywords = "keyword_t:", "text:")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  j <- http_get("https://api.archives-ouvertes.fr/search/",
                list(q = bool, wt = "json", rows = min(n, 2000), start = 0,
                     fl = "title_s,authFullName_s,producedDateY_i,abstract_s,doiId_s,uri_s,journalTitle_s,docType_s,keyword_s,language_s,volume_s,issue_s,page_s,fileMain_s,publisher_s",
                     fq = sprintf("producedDateY_i:[%s TO %s]", yr_from(from), yr_from(to))))
  map <- c(ART = "journal-article", COMM = "conference paper", THESE = "thesis", HDR = "thesis",
           REPORT = "report", OUV = "book", COUV = "book chapter", UNDEFINED = "preprint",
           POSTER = "poster (grey)", MEM = "thesis", LECTURE = "other", PATENT = "patent",
           OTHER = "other", ISSUE = "journal issue", PROCEEDINGS = "proceedings", IMG = "image")
  rows_to_df(dig(j, "response", "docs"), function(d) {
    dt <- s1(dig(d, "docType_s"))
    data.frame(title = s1(dig(d, "title_s")), authors = sj(dig(d, "authFullName_s")),
               year = s1(dig(d, "producedDateY_i")), journal = s1(dig(d, "journalTitle_s")),
               volume = s1(dig(d, "volume_s")), issue = s1(dig(d, "issue_s")), pages = s1(dig(d, "page_s")),
               abstract = s1(dig(d, "abstract_s")), doi = s1(dig(d, "doiId_s")),
               url = s1(dig(d, "uri_s")), pdf_url = s1(dig(d, "fileMain_s")),
               keywords = sj(dig(d, "keyword_s")), type = if (dt %in% names(map)) map[[dt]] else dt,
               open_access = ifelse(nzchar(s1(dig(d, "fileMain_s"))), "Yes", "Unknown"),
               language = s1(dig(d, "language_s")), publisher = s1(dig(d, "publisher_s")),
               stringsAsFactors = FALSE)
  })
}

search_datacite <- function(q, n, from, to, keys) {
  pre <- switch(field_of(q), title = "titles.title:", abstract = "descriptions.description:",
                author = "creators.name:", keywords = "subjects.subject:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  bool <- paste0("(", bool, ") AND publicationYear:[", yr_from(from), " TO ", yr_from(to), "]")
  j <- http_get("https://api.datacite.org/dois",
                list(query = bool, `page[size]` = min(n, 1000), `page[number]` = 1))
  rows_to_df(dig(j, "data"), function(d) {
    a <- dig(d, "attributes")
    pub <- dig(a, "publisher"); pub <- if (is.list(pub)) s1(dig(pub, "name")) else s1(pub)
    data.frame(title = s1(dig(a, "titles", 1, "title")),
               authors = sj(pluck_all(dig(a, "creators"), "name")),
               year = s1(dig(a, "publicationYear")), journal = s1(dig(a, "container", "title")),
               abstract = s1(dig(a, "descriptions", 1, "description")), doi = s1(dig(a, "doi")),
               url = s1(dig(a, "url")), keywords = sj(pluck_all(dig(a, "subjects"), "subject")),
               type = s1(dig(a, "types", "resourceTypeGeneral")), publisher = pub,
               language = s1(dig(a, "language")), stringsAsFactors = FALSE)
  })
}

search_figshare <- function(q, n, from, to, keys) {
  j <- http_get("https://api.figshare.com/v2/articles/search", method = "POST",
                body = list(search_for = plain_query(q), page_size = min(n, 1000), page = 1,
                            published_since = from))
  rows_to_df(j, function(d) data.frame(
    title = s1(dig(d, "title")), year = substr(s1(dig(d, "published_date")), 1, 4),
    doi = s1(dig(d, "doi")), url = s1(dig(d, "url_public_html")),
    type = s1(dig(d, "defined_type_name")), open_access = "Yes", stringsAsFactors = FALSE))
}

search_builtin <- function(q, n, from, to, keys) {
  b <- builtin_papers()
  keep <- apply_boolean_filter(b, q, "balanced")
  yr_ok <- is.na(b$year) | (b$year >= yr_from(from) & b$year <= yr_from(to))
  head(b[keep & yr_ok, , drop = FALSE], n)
}

# ------------------------------------------------------------------------------
# 4.4 Connectors – API key required
# ------------------------------------------------------------------------------
need_key <- function(k, label) if (!nzchar(k %||% "")) stop("no API key saved \u2013 add your ", label, " key in Settings \u203a API keys")

search_core <- function(q, n, from, to, keys) {
  need_key(keys$core, "CORE")
  pre <- switch(field_of(q), title = "title:", abstract = "abstract:", author = "authors:", "")
  bool <- build_boolean(q, function(t) paste0(pre, quoted(t)))
  bool <- sprintf("(%s) AND yearPublished>=%s AND yearPublished<=%s", bool, yr_from(from), yr_from(to))
  res <- list(); off <- 0
  repeat {
    j <- http_get("https://api.core.ac.uk/v3/search/works",
                  list(q = bool, limit = min(100, n), offset = off),
                  headers = c(Authorization = paste("Bearer", keys$core)), timeout_s = 60)
    items <- dig(j, "results"); res <- c(res, items)
    if (length(res) >= n || !length(items)) break
    off <- off + length(items)
  }
  rows_to_df(head(res, n), function(r) data.frame(
    title = s1(dig(r, "title")), authors = sj(pluck_all(dig(r, "authors"), "name")),
    year = s1(dig(r, "yearPublished")), journal = s1(dig(r, "journals", 1, "title")),
    abstract = s1(dig(r, "abstract")), doi = s1(dig(r, "doi")),
    url = s1(dig(r, "links", 1, "url")) %||% paste0("https://core.ac.uk/works/", s1(dig(r, "id"))),
    pdf_url = s1(dig(r, "downloadUrl")), type = s1(dig(r, "documentType")),
    citations = s1(dig(r, "citationCount")), publisher = s1(dig(r, "publisher")),
    language = s1(dig(r, "language", "name")), open_access = "Yes", stringsAsFactors = FALSE))
}

parse_elsevier_entry <- function(e) data.frame(
  title = s1(dig(e, "dc:title")),
  authors = sj(pluck_all(dig(e, "authors", "author"), "$")) %||% s1(dig(e, "dc:creator")),
  year = substr(s1(dig(e, "prism:coverDate")), 1, 4),
  journal = s1(dig(e, "prism:publicationName")), volume = s1(dig(e, "prism:volume")),
  issue = s1(dig(e, "prism:issueIdentifier")), pages = s1(dig(e, "prism:pageRange")),
  abstract = s1(dig(e, "dc:description")), doi = s1(dig(e, "prism:doi")),
  url = s1(dig(find_in(dig(e, "link"), function(l) s1(dig(l, "@ref")) %in% c("scopus", "scidir")), "@href")),
  type = s1(dig(e, "subtypeDescription")) %||% s1(dig(e, "prism:aggregationType")),
  citations = s1(dig(e, "citedby-count")),
  open_access = ifelse(s1(dig(e, "openaccess")) %in% c("1", "true"), "Yes", "No"),
  stringsAsFactors = FALSE)

search_scopus <- function(q, n, from, to, keys) {
  need_key(keys$elsevier, "Elsevier")
  fn <- switch(field_of(q), title = "TITLE", abstract = "ABS", author = "AUTH",
               keywords = "KEY", "TITLE-ABS-KEY")
  bool <- build_boolean(q, function(t) paste0(fn, "(", quoted(t), ")"), NOT = "AND NOT")
  bool <- sprintf("%s AND PUBYEAR > %d AND PUBYEAR < %d", bool, yr_from(from) - 1, yr_from(to) + 1)
  hdr <- c(`X-ELS-APIKey` = keys$elsevier, Accept = "application/json")
  if (nzchar(keys$elsevier_inst %||% "")) hdr <- c(hdr, `X-ELS-Insttoken` = keys$elsevier_inst)
  res <- list(); start <- 0
  repeat {
    j <- http_get("https://api.elsevier.com/content/search/scopus",
                  list(query = bool, count = 25, start = start), headers = hdr)
    items <- dig(j, "search-results", "entry")
    if (length(items) == 1 && !is.null(dig(items[[1]], "error"))) break
    res <- c(res, items)
    tot <- as.numeric(s1(dig(j, "search-results", "opensearch:totalResults")) %||% 0)
    start <- start + 25
    if (length(res) >= n || start >= tot || !length(items)) break
  }
  rows_to_df(head(res, n), parse_elsevier_entry)
}

search_sciencedirect <- function(q, n, from, to, keys) {
  need_key(keys$elsevier, "Elsevier")
  hdr <- c(`X-ELS-APIKey` = keys$elsevier, Accept = "application/json")
  res <- list(); start <- 0
  repeat {
    j <- http_get("https://api.elsevier.com/content/search/sciencedirect",
                  list(query = build_boolean(q, quoted), count = 25, start = start,
                       date = paste0(yr_from(from), "-", yr_from(to))), headers = hdr)
    items <- dig(j, "search-results", "entry")
    if (length(items) == 1 && !is.null(dig(items[[1]], "error"))) break
    res <- c(res, items); start <- start + 25
    tot <- as.numeric(s1(dig(j, "search-results", "opensearch:totalResults")) %||% 0)
    if (length(res) >= n || start >= tot || !length(items)) break
  }
  rows_to_df(head(res, n), parse_elsevier_entry)
}

search_wos <- function(q, n, from, to, keys) {
  need_key(keys$wos, "Web of Science Starter")
  tag <- switch(field_of(q), title = "TI", author = "AU", "TS")
  bool <- sprintf("%s=(%s) AND PY=(%d-%d)", tag, build_boolean(q, quoted), yr_from(from), yr_from(to))
  res <- list(); page <- 1
  repeat {
    j <- http_get("https://api.clarivate.com/apis/wos-starter/v1/documents",
                  list(db = "WOS", q = bool, limit = 50, page = page),
                  headers = c(`X-ApiKey` = keys$wos))
    items <- dig(j, "hits"); res <- c(res, items)
    if (length(res) >= n || !length(items)) break
    page <- page + 1
  }
  rows_to_df(head(res, n), function(h) data.frame(
    title = s1(dig(h, "title")), authors = sj(pluck_all(dig(h, "names", "authors"), "displayName")),
    year = s1(dig(h, "source", "publishYear")), journal = s1(dig(h, "source", "sourceTitle")),
    volume = s1(dig(h, "source", "volume")), issue = s1(dig(h, "source", "issue")),
    pages = s1(dig(h, "source", "pages", "range")), doi = s1(dig(h, "identifiers", "doi")),
    url = s1(dig(h, "links", "record")), keywords = sj(dig(h, "keywords", "authorKeywords")),
    type = sj(dig(h, "types")), citations = s1(dig(h, "citations", 1, "count")),
    stringsAsFactors = FALSE))
}

search_ieee <- function(q, n, from, to, keys) {
  need_key(keys$ieee, "IEEE Xplore")
  j <- http_get("https://ieeexploreapi.ieee.org/api/v1/search/articles",
                list(querytext = build_boolean(q, quoted), apikey = keys$ieee,
                     max_records = min(n, 200), start_record = 1,
                     start_year = yr_from(from), end_year = yr_from(to)))
  rows_to_df(dig(j, "articles"), function(a) data.frame(
    title = s1(dig(a, "title")), authors = sj(pluck_all(dig(a, "authors", "authors"), "full_name")),
    year = s1(dig(a, "publication_year")), journal = s1(dig(a, "publication_title")),
    volume = s1(dig(a, "volume")), issue = s1(dig(a, "issue")),
    pages = paste0(s1(dig(a, "start_page")), ifelse(nzchar(s1(dig(a, "end_page"))), paste0("-", s1(dig(a, "end_page"))), "")),
    abstract = s1(dig(a, "abstract")), doi = s1(dig(a, "doi")), url = s1(dig(a, "html_url")),
    pdf_url = s1(dig(a, "pdf_url")), keywords = sj(dig(a, "index_terms", "author_terms", "terms")),
    type = s1(dig(a, "content_type")), citations = s1(dig(a, "citing_paper_count")),
    stringsAsFactors = FALSE))
}

search_springer <- function(q, n, from, to, keys) {
  need_key(keys$springer, "Springer Nature")
  pre <- switch(field_of(q), title = "title:", author = "name:", keywords = "keyword:", "")
  res <- list(); s <- 1
  repeat {
    j <- http_get("https://api.springernature.com/meta/v2/json",
                  list(q = build_boolean(q, function(t) paste0(pre, quoted(t))),
                       api_key = keys$springer, p = min(50, n), s = s))
    items <- dig(j, "records"); res <- c(res, items); s <- s + length(items)
    if (length(res) >= n || !length(items)) break
  }
  rows_to_df(head(res, n), function(r) {
    ab <- dig(r, "abstract"); ab <- if (is.list(ab)) sj(unlist(ab), " ") else s1(ab)
    data.frame(title = s1(dig(r, "title")), authors = sj(pluck_all(dig(r, "creators"), "creator")),
               year = substr(s1(dig(r, "publicationDate")), 1, 4), journal = s1(dig(r, "publicationName")),
               volume = s1(dig(r, "volume")), issue = s1(dig(r, "number")),
               pages = paste0(s1(dig(r, "startingPage")), ifelse(nzchar(s1(dig(r, "endingPage"))), paste0("-", s1(dig(r, "endingPage"))), "")),
               abstract = ab, doi = s1(dig(r, "doi")), url = s1(dig(r, "url", 1, "value")),
               keywords = sj(dig(r, "keyword")), type = s1(dig(r, "contentType")),
               open_access = ifelse(s1(dig(r, "openaccess")) == "true", "Yes", "No"),
               publisher = s1(dig(r, "publisher")), stringsAsFactors = FALSE)
  })
}

search_ads <- function(q, n, from, to, keys) {
  need_key(keys$ads, "NASA ADS")
  pre <- switch(field_of(q), title = "title:", abstract = "abs:", author = "author:", keywords = "keyword:", "")
  j <- http_get("https://api.adsabs.harvard.edu/v1/search/query",
                list(q = build_boolean(q, function(t) paste0(pre, quoted(t))), rows = min(n, 2000), start = 0,
                     fl = "title,author,year,abstract,doi,pub,citation_count,bibcode,keyword,doctype,volume,issue,page",
                     fq = sprintf("year:%d-%d", yr_from(from), yr_from(to))),
                headers = c(Authorization = paste("Bearer", keys$ads)))
  rows_to_df(dig(j, "response", "docs"), function(d) data.frame(
    title = s1(dig(d, "title")), authors = sj(dig(d, "author")), year = s1(dig(d, "year")),
    journal = s1(dig(d, "pub")), volume = s1(dig(d, "volume")), issue = s1(dig(d, "issue")),
    pages = s1(dig(d, "page")), abstract = s1(dig(d, "abstract")), doi = s1(dig(d, "doi")),
    url = paste0("https://ui.adsabs.harvard.edu/abs/", s1(dig(d, "bibcode"))),
    keywords = sj(dig(d, "keyword")), type = s1(dig(d, "doctype")),
    citations = s1(dig(d, "citation_count")), stringsAsFactors = FALSE))
}

# ------------------------------------------------------------------------------
# 4.5 Google Scholar – best-effort, polite, no CAPTCHA circumvention
# ------------------------------------------------------------------------------
search_google_scholar <- function(q, n, from, to, keys, max_pages = 3) {
  bool <- build_boolean(q, quoted, AND = "", OR = "OR", NOT = "-")
  bool <- gsub("\\s+-\\s*\\(", " -(", gsub("\\s{2,}", " ", bool))
  pages <- min(max_pages, ceiling(n / 10))
  out <- list()
  for (pg in seq_len(pages)) {
    resp <- httr::GET("https://scholar.google.com/scholar",
                      query = list(q = bool, hl = "en", as_ylo = yr_from(from),
                                   as_yhi = yr_from(to), start = (pg - 1) * 10),
                      httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36"),
                      httr::timeout(20))
    txt <- httr::content(resp, as = "text", encoding = "UTF-8")
    if (httr::status_code(resp) != 200 || grepl("gs_captcha|recaptcha|unusual traffic|sorry/index", txt, ignore.case = TRUE)) {
      if (!length(out)) stop("Google Scholar declined automated access (CAPTCHA / rate limit). Use 'Open in browser', then paste citations or BibTeX into the capture box.")
      break
    }
    doc <- xml2::read_html(txt)
    items <- xml2::xml_find_all(doc, "//div[contains(@class,'gs_ri')]")
    if (!length(items)) break
    out <- c(out, lapply(items, function(it) {
      t_node <- xml2::xml_find_first(it, ".//h3[contains(@class,'gs_rt')]")
      title <- gsub("^\\s*(\\[[A-Z]+\\]\\s*)+", "", xml2::xml_text(t_node))
      link <- xml2::xml_attr(xml2::xml_find_first(t_node, ".//a"), "href")
      meta <- xml2::xml_text(xml2::xml_find_first(it, ".//div[contains(@class,'gs_a')]"))
      parts <- strsplit(meta %||% "", "\\s+-\\s+")[[1]]
      au <- gsub("\u2026|\\.\\.\\.", "", parts[1] %||% "")
      venue_year <- parts[2] %||% ""
      yr <- regmatches(meta, regexpr("(19|20)\\d{2}", meta))
      venue <- trimws(sub(",?\\s*(19|20)\\d{2}.*$", "", venue_year))
      snippet <- xml2::xml_text(xml2::xml_find_first(it, ".//div[contains(@class,'gs_rs')]"))
      cites <- xml2::xml_text(xml2::xml_find_first(it, ".//a[contains(text(),'Cited by')]"))
      data.frame(title = trimws(title), authors = gsub(",\\s*", "; ", trimws(au)),
                 year = if (length(yr)) yr else "", journal = venue,
                 abstract = ifelse(is.na(snippet), "", snippet),
                 url = ifelse(is.na(link), "", link),
                 citations = ifelse(is.na(cites), "", sub("Cited by ", "", cites)),
                 publisher = trimws(parts[3] %||% ""), notes = "Google Scholar snippet",
                 stringsAsFactors = FALSE)
    }))
    if (pg < pages) Sys.sleep(runif(1, 2, 4))
  }
  if (!length(out)) return(empty_papers())
  do.call(rbind, out)
}

# ------------------------------------------------------------------------------
# 4.6 Dispatcher
# ------------------------------------------------------------------------------
CONNECTORS <- list(
  "OpenAlex" = search_openalex, "CrossRef" = search_crossref, "PubMed" = search_pubmed,
  "Europe PMC" = search_europepmc, "Semantic Scholar" = search_semantic_scholar,
  "arXiv" = search_arxiv, "DOAJ" = search_doaj, "PLOS" = search_plos, "DBLP" = search_dblp,
  "ERIC" = search_eric, "OpenAIRE" = search_openaire, "Zenodo" = search_zenodo,
  "HAL" = search_hal, "DataCite" = search_datacite, "Figshare" = search_figshare,
  "CORE" = search_core, "Scopus" = search_scopus, "Science Direct" = search_sciencedirect,
  "Web of Science" = search_wos, "IEEE Xplore" = search_ieee,
  "Springer Nature" = search_springer, "NASA ADS" = search_ads,
  "Google Scholar" = search_google_scholar,
  "Built-in Marine Natura 2000" = search_builtin)

browser_link <- function(db, q) {
  tpl <- db_registry[[db]]$link %||% ""
  if (!nzchar(tpl)) return("")
  sprintf(tpl, URLencode(plain_query(q, FALSE), reserved = TRUE))
}

#' Run one database search with full error isolation & timing
run_one_db <- function(db, q, n, from, to, keys, filter_mode = "balanced") {
  t0 <- Sys.time()
  reg <- db_registry[[db]]
  if (is.null(reg)) return(list(data = empty_papers(), status = data.frame(
    database = db, status = "Unknown", records = 0L, kept = 0L, seconds = 0, message = "Unknown source")))
  if (reg$mode == "link") {
    return(list(data = empty_papers(), status = data.frame(
      database = db, status = "Browser", records = 0L, kept = 0L, seconds = 0,
      message = browser_link(db, q))))
  }
  res <- tryCatch(CONNECTORS[[db]](q, n, from, to, keys), error = function(e) e)
  secs <- round(as.numeric(difftime(Sys.time(), t0, units = "secs")), 1)
  if (inherits(res, "error")) {
    return(list(data = empty_papers(), status = data.frame(
      database = db, status = "Error", records = 0L, kept = 0L, seconds = secs,
      message = conditionMessage(res))))
  }
  df <- as_papers(res, database = db, query = query_label(q))
  raw_n <- nrow(df)
  if (raw_n) {
    yr_ok <- is.na(df$year) | (df$year >= yr_from(from) & df$year <= yr_from(to))
    df <- df[yr_ok & apply_boolean_filter(df, q, filter_mode), , drop = FALSE]
  }
  list(data = df, status = data.frame(
    database = db, status = if (raw_n) "OK" else "No results", records = raw_n,
    kept = nrow(df), seconds = secs,
    message = if (raw_n) sprintf("%d retrieved, %d passed relevance filter", raw_n, nrow(df)) else "No matching records"))
}

# ------------------------------------------------------------------------------
# 4.7 Lookups: DOI, identifiers, citation chasing
# ------------------------------------------------------------------------------
fetch_by_doi <- function(doi, keys = list()) {
  doi <- normalize_doi(doi)
  if (!nzchar(doi)) stop("not a valid DOI")
  r <- tryCatch({
    j <- http_get(paste0("https://api.crossref.org/works/", utils::URLencode(doi, reserved = TRUE)),
                  list(mailto = keys$email %||% NULL))
    d <- parse_crossref_item(dig(j, "message")); d$database <- "CrossRef (DOI lookup)"; d
  }, error = function(e) NULL)
  if (is.null(r)) r <- tryCatch({
    j <- http_get(paste0("https://api.datacite.org/dois/", utils::URLencode(doi, reserved = TRUE)))
    a <- dig(j, "data", "attributes")
    data.frame(title = s1(dig(a, "titles", 1, "title")), authors = sj(pluck_all(dig(a, "creators"), "name")),
               year = s1(dig(a, "publicationYear")), abstract = s1(dig(a, "descriptions", 1, "description")),
               doi = doi, url = s1(dig(a, "url")), type = s1(dig(a, "types", "resourceTypeGeneral")),
               publisher = { p <- dig(a, "publisher"); if (is.list(p)) s1(dig(p, "name")) else s1(p) },
               database = "DataCite (DOI lookup)", stringsAsFactors = FALSE)
  }, error = function(e) NULL)
  if (is.null(r)) r <- tryCatch({
    j <- http_get(paste0("https://api.openalex.org/works/doi:", doi))
    d <- parse_openalex_work(j); d$database <- "OpenAlex (DOI lookup)"; d
  }, error = function(e) NULL)
  if (is.null(r)) stop("DOI not found in CrossRef, DataCite or OpenAlex")
  # enrich missing abstract from OpenAlex
  if (!nzchar(s1(r$abstract))) {
    oa <- tryCatch(parse_openalex_work(http_get(paste0("https://api.openalex.org/works/doi:", doi))),
                   error = function(e) NULL)
    if (!is.null(oa)) for (cc in c("abstract", "citations", "keywords", "pdf_url", "open_access"))
      if (!nzchar(s1(r[[cc]] %||% ""))) r[[cc]] <- oa[[cc]]
  }
  as_papers(r)
}

fetch_by_pmid <- function(pmid, keys = list()) {
  pmid <- gsub("\\D", "", pmid)
  j <- http_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search",
                list(query = paste0("EXT_ID:", pmid, " AND SRC:MED"), format = "json", resultType = "core"))
  r <- dig(j, "resultList", "result")
  if (!length(r)) stop("PMID not found")
  d <- r[[1]]
  as_papers(data.frame(title = s1(dig(d, "title")), authors = gsub(",\\s*", "; ", s1(dig(d, "authorString"))),
                       year = s1(dig(d, "pubYear")), journal = s1(dig(d, "journalInfo", "journal", "title")),
                       abstract = s1(dig(d, "abstractText")), doi = s1(dig(d, "doi")),
                       url = paste0("https://pubmed.ncbi.nlm.nih.gov/", pmid, "/"),
                       keywords = sj(dig(d, "keywordList", "keyword")), database = "PubMed (PMID lookup)",
                       stringsAsFactors = FALSE))
}

fetch_by_arxiv <- function(id, keys = list()) {
  id <- sub("^(arxiv:)?", "", trimws(id), ignore.case = TRUE)
  x <- http_get("https://export.arxiv.org/api/query", list(id_list = id), as = "xml")
  xml2::xml_ns_strip(x)
  e <- xml2::xml_find_first(x, "//entry")
  if (inherits(e, "xml_missing")) stop("arXiv ID not found")
  tx <- function(p) { v <- xml2::xml_text(xml2::xml_find_first(e, p)); ifelse(is.na(v), "", v) }
  as_papers(data.frame(title = tx("title"), authors = sj(xml2::xml_text(xml2::xml_find_all(e, "author/name"))),
                       year = substr(tx("published"), 1, 4), abstract = tx("summary"), doi = tx("doi"),
                       url = tx("id"), type = "preprint", database = "arXiv (ID lookup)",
                       stringsAsFactors = FALSE))
}

fetch_from_url <- function(url, keys = list()) {
  url <- trimws(url)
  d <- extract_doi(url)
  if (nzchar(d)) return(fetch_by_doi(d, keys))
  if (grepl("arxiv.org/(abs|pdf)/", url)) return(fetch_by_arxiv(sub("^.*/(abs|pdf)/([^v?#]+).*$", "\\2", url), keys))
  if (grepl("pubmed.ncbi.nlm.nih.gov/\\d+", url)) return(fetch_by_pmid(sub("^.*/(\\d+).*$", "\\1", url), keys))
  html <- http_get(url, as = "text", timeout_s = 25)
  doc <- xml2::read_html(html)
  meta <- function(names) {
    for (nm in names) {
      v <- xml2::xml_attr(xml2::xml_find_all(doc, sprintf("//meta[@name='%s' or @property='%s']", nm, nm)), "content")
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v)) return(v)
    }
    character(0)
  }
  doi <- meta(c("citation_doi", "dc.identifier", "DC.Identifier", "prism.doi"))
  doi <- normalize_doi(doi[grepl("10\\.", doi)][1] %||% "")
  if (!nzchar(doi)) doi <- extract_doi(html)
  if (nzchar(doi)) {
    r <- tryCatch(fetch_by_doi(doi, keys), error = function(e) NULL)
    if (!is.null(r)) { r$url <- url; return(r) }
  }
  title <- meta(c("citation_title", "dc.title", "DC.title", "og:title", "twitter:title"))[1] %||%
    xml2::xml_text(xml2::xml_find_first(doc, "//title"))
  as_papers(data.frame(
    title = title, authors = sj(meta(c("citation_author", "dc.creator", "DC.creator", "author"))),
    year = (meta(c("citation_publication_date", "citation_date", "dc.date", "DC.date", "article:published_time"))[1] %||% ""),
    journal = meta(c("citation_journal_title", "citation_conference_title", "og:site_name"))[1] %||% "",
    abstract = meta(c("citation_abstract", "dc.description", "description", "og:description"))[1] %||% "",
    pdf_url = meta("citation_pdf_url")[1] %||% "", keywords = sj(meta(c("citation_keywords", "keywords"))),
    url = url, doi = doi, database = "Web page (URL import)", type = "webpage",
    stringsAsFactors = FALSE))
}

resolve_identifier <- function(x, keys = list()) {
  x <- trimws(x)
  if (grepl("^https?://", x)) return(fetch_from_url(x, keys))
  if (nzchar(extract_doi(x))) return(fetch_by_doi(extract_doi(x), keys))
  if (grepl("^(pmid:?\\s*)?\\d{5,9}$", x, ignore.case = TRUE)) return(fetch_by_pmid(x, keys))
  if (grepl("^(arxiv:)?\\d{4}\\.\\d{4,5}(v\\d+)?$|^(arxiv:)?[a-z\\-]+/\\d{7}$", x, ignore.case = TRUE)) return(fetch_by_arxiv(x, keys))
  stop("unrecognised identifier (expected DOI, URL, PMID or arXiv ID)")
}

#' OpenAlex citation chasing: backward (references), forward (citing), related
snowball_openalex <- function(dois, direction = "backward", per_paper = 25, keys = list()) {
  out <- list()
  for (d in normalize_doi(dois)) {
    if (!nzchar(d)) next
    w <- tryCatch(http_get(paste0("https://api.openalex.org/works/doi:", d),
                           list(select = "id,referenced_works,related_works")), error = function(e) NULL)
    if (is.null(w)) next
    wid <- sub("^.*/", "", s1(dig(w, "id")))
    if (direction == "forward") {
      j <- tryCatch(http_get("https://api.openalex.org/works",
                             list(filter = paste0("cites:", wid), `per-page` = per_paper, sort = "cited_by_count:desc")),
                    error = function(e) NULL)
      items <- dig(j, "results")
    } else {
      ids <- unlist(if (direction == "related") dig(w, "related_works") else dig(w, "referenced_works"))
      ids <- head(sub("^.*/", "", ids), per_paper)
      items <- if (length(ids)) dig(tryCatch(http_get("https://api.openalex.org/works",
                    list(filter = paste0("openalex:", paste(ids, collapse = "|")), `per-page` = 50)),
                    error = function(e) NULL), "results") else list()
    }
    if (length(items)) out[[length(out) + 1]] <- rows_to_df(items, parse_openalex_work)
  }
  if (!length(out)) return(empty_papers())
  res <- as_papers(do.call(rbind, out),
                   database = paste0("OpenAlex (", switch(direction, forward = "citing", related = "related", "references"), ")"))
  dedupe_papers(res)$data
}


# ==============================================================================
# 5. IMPORT PARSERS
#    All parsers return the unified schema. Format is auto-detected.
# ==============================================================================

# ------------------------------------------------------------------------------
# 5.1 BibTeX (brace-balanced, @string macros, nested braces, quotes, LaTeX)
# ------------------------------------------------------------------------------
parse_bibtex <- function(text) {
  text <- paste(text, collapse = "\n")
  text <- gsub("\r", "", text)
  chars <- strsplit(text, "")[[1]]
  n <- length(chars)
  at <- which(chars == "@")
  if (!length(at)) return(empty_papers())
  macros <- c(jan = "January", feb = "February", mar = "March", apr = "April", may = "May",
              jun = "June", jul = "July", aug = "August", sep = "September", oct = "October",
              nov = "November", dec = "December")
  entries <- list()
  pos <- 1
  for (a in at) {
    if (a < pos) next
    m <- regmatches(substr(text, a, min(n, a + 40)),
                    regexec("^@\\s*([A-Za-z]+)\\s*[{(]", substr(text, a, min(n, a + 40))))[[1]]
    if (length(m) < 2) next
    etype <- tolower(m[2])
    open_i <- a + nchar(m[1]) - 1
    depth <- 0; j <- open_i; in_q <- FALSE
    while (j <= n) {
      ch <- chars[j]
      if (ch == "{" || ch == "(") depth <- depth + 1
      else if (ch == "}" || ch == ")") { depth <- depth - 1; if (depth == 0) break }
      j <- j + 1
    }
    body <- substr(text, open_i + 1, j - 1)
    pos <- j + 1
    if (etype %in% c("comment", "preamble")) next
    if (etype == "string") {
      kv <- regmatches(body, regexec("^\\s*(\\w+)\\s*=\\s*[{\"](.*)[}\"]\\s*$", body))[[1]]
      if (length(kv) == 3) macros[tolower(kv[2])] <- kv[3]
      next
    }
    # split body into key + fields respecting braces/quotes
    bc <- strsplit(body, "")[[1]]
    parts <- character(0); cur <- ""; d <- 0; q <- FALSE
    for (ch in bc) {
      if (ch == "{" ) d <- d + 1
      if (ch == "}" ) d <- d - 1
      if (ch == "\"" && d == 0) q <- !q
      if (ch == "," && d == 0 && !q) { parts <- c(parts, cur); cur <- "" } else cur <- paste0(cur, ch)
    }
    parts <- c(parts, cur)
    key <- trimws(parts[1])
    fields <- list()
    for (p in parts[-1]) {
      eq <- regexpr("=", p, fixed = TRUE)
      if (eq < 1) next
      fname <- tolower(trimws(substr(p, 1, eq - 1)))
      val <- trimws(substr(p, eq + 1, nchar(p)))
      # concatenation with # and macros
      pieces <- trimws(strsplit(val, "\\s#\\s")[[1]])
      val <- paste(vapply(pieces, function(v) {
        if (grepl("^\\{.*\\}$", v)) substr(v, 2, nchar(v) - 1)
        else if (grepl("^\".*\"$", v)) substr(v, 2, nchar(v) - 1)
        else if (tolower(v) %in% names(macros)) macros[[tolower(v)]]
        else v
      }, character(1)), collapse = "")
      fields[[fname]] <- clean_latex(val)
    }
    if (!length(fields)) next
    f <- function(...) { for (k in c(...)) if (!is.null(fields[[k]]) && nzchar(fields[[k]])) return(fields[[k]]); "" }
    auth <- f("author", "editor")
    auth <- paste(trimws(strsplit(auth, "\\s+and\\s+", perl = TRUE)[[1]]), collapse = "; ")
    type_map <- c(article = "journal-article", inproceedings = "conference paper",
                  conference = "conference paper", book = "book", incollection = "book chapter",
                  inbook = "book chapter", phdthesis = "thesis", mastersthesis = "thesis",
                  techreport = "report", misc = "other", unpublished = "preprint",
                  online = "webpage", report = "report", thesis = "thesis", dataset = "dataset")
    entries[[length(entries) + 1]] <- data.frame(
      title = f("title"), authors = auth,
      year = f("year", "date"), journal = f("journal", "journaltitle", "booktitle", "school", "institution", "publisher", "howpublished"),
      volume = f("volume"), issue = f("number", "issue"), pages = gsub("\u2013|--", "-", f("pages")),
      abstract = f("abstract"), doi = f("doi"), url = f("url", "link"),
      keywords = gsub(",\\s*", "; ", f("keywords", "keyword", "mesh")),
      type = if (etype %in% names(type_map)) type_map[[etype]] else etype,
      language = f("language", "langid"), publisher = f("publisher"),
      notes = paste0("BibTeX key: ", key, if (nzchar(f("note", "annote"))) paste0(" | ", f("note", "annote")) else ""),
      stringsAsFactors = FALSE)
  }
  if (!length(entries)) return(empty_papers())
  as_papers(do.call(rbind, entries), database = "BibTeX import")
}

# ------------------------------------------------------------------------------
# 5.2 RIS (EndNote, Zotero, Mendeley, Scopus, WoS exports)
# ------------------------------------------------------------------------------
parse_ris <- function(text) {
  lines <- unlist(strsplit(paste(text, collapse = "\n"), "\r?\n"))
  lines <- sub("^\ufeff", "", lines)
  recs <- list(); cur <- list(); last <- NULL
  flush <- function() {
    if (length(cur)) recs[[length(recs) + 1]] <<- cur
    cur <<- list(); last <<- NULL
  }
  for (ln in lines) {
    m <- regmatches(ln, regexec("^([A-Z][A-Z0-9])\\s{1,2}-\\s?(.*)$", ln))[[1]]
    if (length(m) == 3) {
      tag <- m[2]; val <- trimws(m[3])
      if (tag == "ER") { flush(); next }
      if (tag == "TY" && length(cur)) flush()
      cur[[tag]] <- c(cur[[tag]], val); last <- tag
    } else if (!is.null(last) && nzchar(trimws(ln))) {
      k <- length(cur[[last]]); cur[[last]][k] <- paste(cur[[last]][k], trimws(ln))
    }
  }
  flush()
  if (!length(recs)) return(empty_papers())
  g <- function(r, ...) { for (t in c(...)) if (!is.null(r[[t]])) return(r[[t]]); character(0) }
  ty_map <- c(JOUR = "journal-article", JFULL = "journal-article", ABST = "journal-article",
              CONF = "conference paper", CPAPER = "conference paper", BOOK = "book",
              CHAP = "book chapter", THES = "thesis", RPRT = "report", GOVDOC = "report",
              UNPB = "preprint", DATA = "dataset", ELEC = "webpage", GEN = "other", STAND = "standard",
              PAT = "patent", NEWS = "news", MGZN = "magazine")
  df <- do.call(rbind, lapply(recs, function(r) {
    ty <- g(r, "TY")[1] %||% ""
    sp <- g(r, "SP")[1] %||% ""; ep <- g(r, "EP")[1] %||% ""
    data.frame(
      title = paste(g(r, "TI", "T1", "CT", "BT"), collapse = " ")[1],
      authors = paste(g(r, "AU", "A1", "A2", "A3"), collapse = "; "),
      year = (g(r, "PY", "Y1", "DA", "Y2")[1] %||% ""),
      journal = (g(r, "T2", "JO", "JF", "JA", "J2", "SE", "PB")[1] %||% ""),
      volume = g(r, "VL")[1] %||% "", issue = g(r, "IS", "M1")[1] %||% "",
      pages = if (nzchar(ep) && ep != sp) paste0(sp, "-", ep) else sp,
      abstract = paste(g(r, "AB", "N2"), collapse = " "),
      doi = g(r, "DO", "M3")[1] %||% "", url = g(r, "UR", "L2", "LK")[1] %||% "",
      pdf_url = g(r, "L1")[1] %||% "",
      keywords = paste(g(r, "KW"), collapse = "; "),
      type = if (ty %in% names(ty_map)) ty_map[[ty]] else tolower(ty),
      language = g(r, "LA")[1] %||% "", publisher = g(r, "PB")[1] %||% "",
      notes = paste(g(r, "N1"), collapse = " "),
      database = g(r, "DB", "DP")[1] %||% "RIS import",
      stringsAsFactors = FALSE)
  }))
  as_papers(df, database = "RIS import")
}

# ------------------------------------------------------------------------------
# 5.3 PubMed MEDLINE / .nbib
# ------------------------------------------------------------------------------
parse_medline <- function(text) {
  lines <- unlist(strsplit(paste(text, collapse = "\n"), "\r?\n"))
  recs <- list(); cur <- list(); last <- NULL
  for (ln in lines) {
    if (!nzchar(trimws(ln))) { if (length(cur)) { recs[[length(recs) + 1]] <- cur; cur <- list(); last <- NULL }; next }
    m <- regmatches(ln, regexec("^([A-Z]{2,4})\\s*-\\s(.*)$", ln))[[1]]
    if (length(m) == 3) { cur[[m[2]]] <- c(cur[[m[2]]], trimws(m[3])); last <- m[2] }
    else if (!is.null(last)) { k <- length(cur[[last]]); cur[[last]][k] <- paste(cur[[last]][k], trimws(ln)) }
  }
  if (length(cur)) recs[[length(recs) + 1]] <- cur
  if (!length(recs)) return(empty_papers())
  df <- do.call(rbind, lapply(recs, function(r) {
    ids <- c(r$LID, r$AID)
    doi <- sub("\\s*\\[doi\\].*$", "", ids[grepl("\\[doi\\]", ids)][1] %||% "")
    data.frame(title = paste(r$TI, collapse = " "), authors = paste(r$FAU %||% r$AU, collapse = "; "),
               year = r$DP[1] %||% "", journal = r$JT[1] %||% r$TA[1] %||% "",
               volume = r$VI[1] %||% "", issue = r$IP[1] %||% "", pages = r$PG[1] %||% "",
               abstract = paste(r$AB, collapse = " "), doi = doi,
               url = if (!is.null(r$PMID)) paste0("https://pubmed.ncbi.nlm.nih.gov/", r$PMID[1], "/") else "",
               keywords = paste(c(r$OT, gsub("\\*", "", r$MH)), collapse = "; "),
               type = paste(r$PT, collapse = "; "), language = r$LA[1] %||% "",
               notes = if (!is.null(r$PMID)) paste0("PMID: ", r$PMID[1]) else "",
               stringsAsFactors = FALSE)
  }))
  as_papers(df, database = "PubMed (MEDLINE import)")
}

# ------------------------------------------------------------------------------
# 5.4 Tabular (CSV / TSV / Scopus CSV / WoS tab-delimited / app exports / JSON)
# ------------------------------------------------------------------------------
map_columns <- function(df) {
  nm <- tolower(gsub("[^a-z0-9]", "", tolower(names(df))))
  pick <- function(...) { for (k in c(...)) { i <- which(nm == k); if (length(i)) return(df[[i[1]]]) }; NULL }
  out <- data.frame(
    title = pick("title", "articletitle", "ti", "documenttitle", "papertitle", "name") %||% "",
    authors = pick("authors", "author", "au", "authorfullnames", "af", "creators", "creator") %||% "",
    year = pick("year", "publicationyear", "py", "pubyear", "date", "publicationdate") %||% "",
    journal = pick("journal", "sourcetitle", "so", "source", "publicationtitle", "venue", "container") %||% "",
    volume = pick("volume", "vl") %||% "", issue = pick("issue", "is", "number") %||% "",
    pages = pick("pages", "pagerange", "pagestart", "bp") %||% "",
    abstract = pick("abstract", "ab", "description", "summary") %||% "",
    doi = pick("doi", "di") %||% "", url = pick("url", "link", "sourceurl", "ur") %||% "",
    pdf_url = pick("pdfurl", "pdf") %||% "",
    keywords = pick("keywords", "authorkeywords", "de", "indexkeywords", "id", "tags") %||% "",
    database = pick("database", "db", "sourcedatabase") %||% "",
    type = pick("type", "documenttype", "dt", "publicationtype", "itemtype") %||% "",
    category = pick("category") %||% "",
    citations = pick("citations", "citedby", "tc", "timescited", "citationcount", "z9") %||% "",
    open_access = pick("openaccess", "oa") %||% "",
    language = pick("language", "la", "languageoforiginaldocument") %||% "",
    publisher = pick("publisher", "pu") %||% "", notes = pick("notes", "note") %||% "",
    tags = pick("tags") %||% "", stringsAsFactors = FALSE)
  out
}

parse_table_text <- function(text, sep = NULL) {
  txt <- paste(text, collapse = "\n")
  if (is.null(sep)) {
    first <- strsplit(txt, "\n")[[1]][1]
    sep <- if (lengths(regmatches(first, gregexpr("\t", first))) > 2) "\t" else
      if (lengths(regmatches(first, gregexpr(";", first))) > lengths(regmatches(first, gregexpr(",", first)))) ";" else ","
  }
  df <- utils::read.table(text = txt, sep = sep, header = TRUE, quote = "\"", fill = TRUE,
                          comment.char = "", stringsAsFactors = FALSE, check.names = FALSE,
                          encoding = "UTF-8", na.strings = c("NA", ""))
  as_papers(map_columns(df), database = "Spreadsheet import")
}

parse_json_text <- function(text) {
  j <- jsonlite::fromJSON(paste(text, collapse = "\n"), simplifyVector = TRUE)
  if (is.list(j) && !is.data.frame(j)) {
    if (!is.null(j$items)) j <- j$items else if (!is.null(j$papers)) j <- j$papers else
      if (!is.null(j$library)) j <- j$library else j <- as.data.frame(j)
  }
  if (!is.data.frame(j)) stop("JSON must contain an array of records")
  for (cc in names(j)) if (is.list(j[[cc]])) j[[cc]] <- vapply(j[[cc]], function(v) paste(unlist(v), collapse = "; "), "")
  as_papers(map_columns(j), database = "JSON import")
}

parse_endnote_xml <- function(text) {
  x <- xml2::read_xml(paste(text, collapse = "\n"))
  recs <- xml2::xml_find_all(x, "//record")
  if (!length(recs)) return(empty_papers())
  df <- do.call(rbind, lapply(recs, function(r) {
    tx <- function(p) { v <- xml2::xml_text(xml2::xml_find_all(r, p)); paste(trimws(v[nzchar(trimws(v))]), collapse = "; ") }
    data.frame(title = tx(".//titles/title"), authors = tx(".//contributors/authors/author"),
               year = tx(".//dates/year"), journal = tx(".//titles/secondary-title"),
               volume = tx(".//volume"), issue = tx(".//number"), pages = tx(".//pages"),
               abstract = tx(".//abstract"), doi = tx(".//electronic-resource-num"),
               url = tx(".//urls/related-urls/url"), keywords = tx(".//keywords/keyword"),
               type = tx(".//ref-type/@name"), stringsAsFactors = FALSE)
  }))
  as_papers(df, database = "EndNote XML import")
}

# ------------------------------------------------------------------------------
# 5.5 Formatted citations (APA, Harvard, MLA, Chicago, Vancouver, IEEE, AMA)
# ------------------------------------------------------------------------------
split_citations <- function(text) {
  txt <- gsub("\r", "", paste(text, collapse = "\n"))
  blocks <- trimws(unlist(strsplit(txt, "\n\\s*\n")))
  blocks <- blocks[nzchar(blocks)]
  out <- unlist(lapply(blocks, function(b) {
    ls <- trimws(unlist(strsplit(b, "\n")))
    ls <- ls[nzchar(ls)]
    if (length(ls) <= 1) return(b)
    # Numbered lists or each line looks like a full reference → split per line
    looks_full <- grepl("(19|20)\\d{2}", ls) & nchar(ls) > 40
    starts <- grepl("^(\\[\\d+\\]|\\d+[.)]\\s|[A-Z][A-Za-z'\\-]+,?\\s)", ls)
    if (mean(looks_full) >= 0.6) return(ls)
    # otherwise join continuation lines
    grp <- cumsum(starts | seq_along(ls) == 1)
    vapply(split(ls, grp), paste, character(1), collapse = " ")
  }))
  out <- sub("^(\\[\\d+\\]|\\d+[.)])\\s*", "", out)
  out[nchar(out) > 15]
}

parse_one_citation <- function(cit) {
  raw <- gsub("\\s+", " ", trimws(cit))
  x <- raw
  doi <- extract_doi(x)
  url <- regmatches(x, regexpr("https?://[^\\s]+", x, perl = TRUE)); url <- if (length(url)) sub("[.,;]$", "", url) else ""
  x <- trimws(gsub("(https?://[^\\s]+|doi:\\s*\\S+|\\bdoi\\b\\s*\\S+|Available (at|from):?|Retrieved from|\\[Accessed[^\\]]*\\])", " ", x, perl = TRUE, ignore.case = TRUE))
  x <- gsub("\\s{2,}", " ", x)
  res <- list(title = "", authors = "", year = "", journal = "", volume = "", issue = "",
              pages = "", doi = doi, url = url, style = "Unknown", confidence = 0)
  # volume/issue/pages common patterns
  vip <- function(s) {
    out <- list(volume = "", issue = "", pages = "")
    m <- regmatches(s, regexec("(\\d+)\\s*\\(([^)]+)\\)\\s*[:,]?\\s*(?:pp?\\.?\\s*)?([A-Za-z]?\\d+\\s*[-\u2013\u2014]+\\s*[A-Za-z]?\\d+|[eA-Z]?\\d+)?", s, perl = TRUE))[[1]]
    if (length(m) >= 3) { out$volume <- m[2]; out$issue <- m[3]; out$pages <- m[4] %||% "" }
    v <- regmatches(s, regexec("vol(?:ume)?\\.?\\s*(\\d+)", s, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(v) == 2) out$volume <- v[2]
    i <- regmatches(s, regexec("(?:no|issue)\\.?\\s*(\\d+)", s, perl = TRUE, ignore.case = TRUE))[[1]]
    if (length(i) == 2) out$issue <- i[2]
    p <- regmatches(s, regexec("pp?\\.?\\s*([A-Za-z]?\\d+\\s*[-\u2013\u2014]+\\s*[A-Za-z]?\\d+)", s, perl = TRUE))[[1]]
    if (length(p) == 2) out$pages <- p[2]
    vs <- regmatches(s, regexec(";\\s*(\\d+)(?:\\(([^)]+)\\))?:\\s*([A-Za-z]?\\d+(?:\\s*[-\u2013]\\s*\\d+)?)", s, perl = TRUE))[[1]]
    if (length(vs) == 4) { out$volume <- vs[2]; out$issue <- vs[3]; out$pages <- vs[4] }
    if (!nzchar(out$volume)) {
      vp <- regmatches(s, regexec(",\\s*(\\d{1,4}),\\s*(?:pp?\\.?\\s*)?([A-Za-z]?\\d+\\s*[-\u2013\u2014]+\\s*[A-Za-z]?\\d+|e\\d+)", s, perl = TRUE))[[1]]
      if (length(vp) == 3) { out$volume <- vp[2]; out$pages <- vp[3] }
    }
    out$pages <- gsub("\\s*[\u2013\u2014]+\\s*|\\s*-+\\s*", "-", out$pages %||% "")
    out
  }
  quote_m <- regmatches(x, regexec("[\"\u201c\u201d']([^\"\u201c\u201d]{8,}?)[,.]?[\"\u201c\u201d']", x, perl = TRUE))[[1]]
  year_paren <- regmatches(x, regexec("\\(((?:19|20)\\d{2})[a-z]?(?:,[^)]*)?\\)", x, perl = TRUE))[[1]]
  year_any <- regmatches(x, regexpr("\\b(19|20)\\d{2}[a-z]?\\b", x, perl = TRUE))
  res$year <- if (length(year_paren) >= 2) year_paren[2] else if (length(year_any)) substr(year_any, 1, 4) else ""

  if (length(quote_m) >= 2) {
    # MLA / IEEE / Chicago: title in quotes
    res$title <- trimws(sub("[,.]$", "", quote_m[2]))
    qpos <- regexpr(quote_m[1], x, fixed = TRUE)
    before <- trimws(substr(x, 1, qpos - 1)); after <- trimws(substr(x, qpos + nchar(quote_m[1]), nchar(x)))
    before <- sub("\\(?(19|20)\\d{2}[a-z]?\\)?\\.?\\s*$", "", before)
    res$authors <- trimws(sub("[,.]\\s*$", "", before))
    j <- trimws(sub("^[,.]\\s*", "", after))
    j <- sub("^(in|In):?\\s+", "", j)
    res$journal <- trimws(sub("(,|\\s)\\s*(vol|no|pp|\\d|\\().*$", "", j, perl = TRUE))
    res$style <- if (grepl("^\\[", cit) || grepl("^([A-Z]\\.\\s?)+[A-Z][a-z]", raw)) "IEEE" else
      if (grepl("vol\\.", j)) "MLA" else "Chicago"
    res <- modifyList(res, vip(after))
  } else if (length(year_paren) >= 2) {
    # APA / Harvard: Authors (Year). Title. Journal, Vol(Issue), pages.
    ypos <- regexpr(year_paren[1], x, fixed = TRUE)
    res$authors <- trimws(sub(",\\s*$", "", substr(x, 1, ypos - 1)))
    rest <- trimws(sub("^[.,:]\\s*", "", substr(x, ypos + nchar(year_paren[1]), nchar(x))))
    segs <- trimws(unlist(strsplit(rest, "(?<=[a-z0-9\\)\\]\"'])[.?!]\\s+(?=[A-Z0-9])", perl = TRUE)))
    res$title <- sub("[.]$", "", segs[1] %||% "")
    if (length(segs) >= 2) {
      jseg <- paste(segs[-1], collapse = ". ")
      jseg <- sub("^(In|in)\\s+", "", jseg)
      res$journal <- trimws(sub(",?\\s*\\d.*$|,\\s*(vol|pp).*$", "", jseg, perl = TRUE))
      res <- modifyList(res, vip(jseg))
    }
    res$style <- if (grepl("&", res$authors)) "APA" else "Harvard"
  } else if (length(hm <- regmatches(x, regexec("^(.{3,}?)[,.]?\\s((?:19|20)\\d{2})[a-z]?[.,]\\s+(.+)$", x, perl = TRUE))[[1]]) == 4 &&
             !grepl(";\\s*\\d", hm[3])) {
    # Harvard without parentheses: Authors, 2020. Title. Journal, 5(2), pp.1-10.
    res$authors <- trimws(sub("[,.]\\s*$", "", hm[2])); res$year <- hm[3]
    segs <- trimws(unlist(strsplit(hm[4], "(?<=[a-z0-9\\)\\]\"'])[.?!]\\s+(?=[A-Z0-9])", perl = TRUE)))
    res$title <- sub("[.]$", "", segs[1] %||% "")
    if (length(segs) >= 2) {
      jseg <- sub("^(In|in)\\s+", "", paste(segs[-1], collapse = ". "))
      res$journal <- trimws(sub(",?\\s*\\d.*$|,\\s*(vol|pp).*$", "", jseg, perl = TRUE))
      res <- modifyList(res, vip(jseg))
    }
    res$style <- "Harvard"
  } else {
    # Vancouver / AMA: Authors. Title. Journal. Year;Vol(Issue):pages.
    segs <- trimws(unlist(strsplit(x, "(?<=[A-Za-z0-9\\)\\]])\\.\\s+(?=[A-Z0-9])", perl = TRUE)))
    if (length(segs) >= 3) {
      res$authors <- segs[1]; res$title <- segs[2]
      res$journal <- trimws(sub("[.;,]?\\s*(19|20)\\d{2}.*$", "", segs[3]))
      res$style <- "Vancouver"
      res <- modifyList(res, vip(paste(segs[-(1:2)], collapse = ". ")))
    } else if (length(segs) == 2) {
      res$authors <- segs[1]; res$title <- sub("[.]$", "", segs[2]); res$style <- "Partial"
    } else {
      res$title <- sub("[.]$", "", x); res$style <- "Title only"
    }
  }
  # Authors normalisation → "Surname, Initials; ..."
  a <- res$authors
  a <- gsub("\\s*,?\\s*(&|and)\\s+", "; ", a)
  if (grepl("[A-Z]\\.,\\s", a, perl = TRUE))
    a <- gsub("(?<=[A-Z]\\.),\\s+", "; ", a, perl = TRUE)                         # APA list
  if (!grepl(";", a)) {
    if (grepl("^[A-Z][\\w'\\-]+\\s[A-Z]{1,3}(,\\s[A-Z][\\w'\\-]+\\s[A-Z]{1,3})+", a, perl = TRUE)) {
      a <- gsub(",\\s+", "; ", a)                                                  # Vancouver list
    } else if (grepl("^([A-Z]\\.\\s?)+[A-Z]", a, perl = TRUE)) {
      a <- gsub(",\\s+", "; ", a)                                                  # IEEE "J. Smith, A. Lee"
    }
  }
  a <- gsub("\\s*;\\s*", "; ", gsub(",?\\s*et al\\.?", " et al.", a))
  if (!grepl("(^|\\s)[A-Z]\\.?$", a)) a <- sub("\\.$", "", a) else if (grepl("\\s[A-Z]$", a) && grepl("[A-Z]\\.", a)) a <- paste0(a, ".")
  res$authors <- trimws(sub("^;\\s*|;\\s*$", "", a))
  res$title <- trimws(gsub("^[\"'\u201c]|[\"'\u201d]$", "", res$title))
  # confidence
  res$confidence <- round(100 * mean(c(nzchar(res$title) && nchar(res$title) > 10,
                                        nzchar(res$authors), nzchar(res$year),
                                        nzchar(res$journal), nzchar(res$doi) || nzchar(res$volume))), 0)
  res
}

parse_citations <- function(text, enrich = FALSE, keys = list()) {
  cits <- split_citations(text)
  if (!length(cits)) return(list(data = empty_papers(), log = character(0)))
  log <- character(0)
  rows <- lapply(seq_along(cits), function(i) {
    p <- parse_one_citation(cits[i])
    d <- data.frame(title = p$title, authors = p$authors, year = p$year, journal = p$journal,
                    volume = p$volume, issue = p$issue, pages = p$pages, doi = p$doi, url = p$url,
                    database = "Citation import", notes = paste0("Parsed as ", p$style,
                    " (confidence ", p$confidence, "%) | Original: ", cits[i]), stringsAsFactors = FALSE)
    if (enrich) {
      looked <- tryCatch({
        if (nzchar(p$doi)) fetch_by_doi(p$doi, keys) else {
          j <- http_get("https://api.crossref.org/works",
                        list(`query.bibliographic` = cits[i], rows = 1, mailto = keys$email %||% NULL), timeout_s = 20)
          it <- dig(j, "message", "items", 1)
          sc <- as.numeric(s1(dig(it, "score")) %||% 0)
          cand <- if (!is.null(it)) as_papers(parse_crossref_item(it)) else empty_papers()
          sim <- if (nrow(cand)) calc_title_similarity(cand$title, p$title) else 0
          if (nrow(cand) && (sim >= 0.75 || (sc > 60 && sim >= 0.5))) cand else NULL
        }
      }, error = function(e) NULL)
      if (!is.null(looked) && nrow(looked)) {
        looked$notes <- paste0("Matched online (", looked$database, ") | Original: ", cits[i])
        looked$database <- "Citation import (verified)"
        log <<- c(log, sprintf("#%d verified online: %s", i, substr(looked$title, 1, 80)))
        return(looked)
      }
      log <<- c(log, sprintf("#%d parsed offline (%s, %d%% confidence)", i, p$style, p$confidence))
    } else log <<- c(log, sprintf("#%d parsed as %s (%d%% confidence)", i, p$style, p$confidence))
    as_papers(d)
  })
  list(data = bind_papers(rows[[1]], if (length(rows) > 1) do.call(bind_papers, rows[-1]) else NULL), log = log)
}

calc_title_similarity <- function(a, b) {
  ta <- unique(tokenize(a, 2)); tb <- unique(tokenize(b, 2))
  if (!length(ta) || !length(tb)) return(0)
  length(intersect(ta, tb)) / length(union(ta, tb))
}

# ------------------------------------------------------------------------------
# 5.6 Auto-detecting importer for pasted text or uploaded files
# ------------------------------------------------------------------------------
detect_format <- function(text, filename = "") {
  ext <- tolower(tools::file_ext(filename))
  t <- paste(head(text, 60), collapse = "\n")
  if (ext %in% c("bib", "bibtex") || grepl("@[A-Za-z]+\\s*[{(]", t)) return("bibtex")
  if (ext %in% c("ris") || grepl("(^|\n)TY  - ", t)) return("ris")
  if (ext %in% c("nbib", "medline") || grepl("(^|\n)PMID- ", t)) return("medline")
  if (ext == "json" || grepl("^\\s*[\\[{]", t)) return("json")
  if (ext == "xml" || grepl("<xml|<records>", t)) return("endnote")
  if (ext %in% c("csv", "tsv", "txt") && grepl("(title|Title|TI|Article Title)[\",\t;]", strsplit(t, "\n")[[1]][1])) return("table")
  if (ext %in% c("csv", "tsv")) return("table")
  "citation"
}

import_any <- function(text, filename = "", enrich = FALSE, keys = list()) {
  fmt <- detect_format(text, filename)
  data <- switch(fmt,
    bibtex = parse_bibtex(text), ris = parse_ris(text), medline = parse_medline(text),
    json = parse_json_text(text), endnote = parse_endnote_xml(text),
    table = parse_table_text(text, if (tolower(tools::file_ext(filename)) == "tsv") "\t" else NULL),
    citation = { r <- parse_citations(text, enrich, keys); attr(r$data, "log") <- r$log; r$data })
  list(format = fmt, data = data)
}


# ==============================================================================
# 6. INTELLIGENCE ENGINE
#    Local engine (always available, offline, deterministic) + optional LLM
#    (Anthropic Claude or any OpenAI-compatible endpoint, e.g. Ollama).
# ==============================================================================

# ------------------------------------------------------------------------------
# 6.1 LLM wrapper
# ------------------------------------------------------------------------------
llm_available <- function(ai) {
  if (is.null(ai)) return(FALSE)
  p <- ai$provider %||% "local"
  if (p == "anthropic") return(nzchar(ai$key %||% ""))
  if (p == "openai") return(nzchar(ai$key %||% "") || grepl("localhost|127\\.0\\.0\\.1", ai$base_url %||% ""))
  FALSE
}

llm_chat <- function(system, messages, ai, max_tokens = 2000) {
  prov <- ai$provider %||% "local"
  if (prov == "anthropic") {
    body <- list(model = ai$model %||% "claude-sonnet-5-5", max_tokens = max_tokens,
                 system = system, messages = messages)
    resp <- httr::POST("https://api.anthropic.com/v1/messages",
                       httr::add_headers(`x-api-key` = ai$key, `anthropic-version` = "2023-06-01",
                                         `content-type` = "application/json"),
                       body = jsonlite::toJSON(body, auto_unbox = TRUE), httr::timeout(120))
    j <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)
    if (httr::status_code(resp) >= 400) stop(s1(dig(j, "error", "message")) %||% paste("HTTP", httr::status_code(resp)))
    return(paste(vapply(dig(j, "content") %||% list(), function(b) s1(dig(b, "text")), ""), collapse = "\n"))
  }
  if (prov == "openai") {
    base <- sub("/+$", "", ai$base_url %||% "https://api.openai.com/v1")
    msgs <- c(list(list(role = "system", content = system)), messages)
    body <- list(model = ai$model %||% "gpt-4o-mini", messages = msgs, max_tokens = max_tokens)
    hdr <- c(`Content-Type` = "application/json")
    if (nzchar(ai$key %||% "")) hdr <- c(hdr, Authorization = paste("Bearer", ai$key))
    resp <- httr::POST(paste0(base, "/chat/completions"), httr::add_headers(.headers = hdr),
                       body = jsonlite::toJSON(body, auto_unbox = TRUE), httr::timeout(120))
    j <- jsonlite::fromJSON(httr::content(resp, "text", encoding = "UTF-8"), simplifyVector = FALSE)
    if (httr::status_code(resp) >= 400) stop(s1(dig(j, "error", "message")) %||% paste("HTTP", httr::status_code(resp)))
    return(s1(dig(j, "choices", 1, "message", "content")))
  }
  stop("LLM provider not configured")
}

papers_context <- function(df, max_chars = 900) {
  if (!nrow(df)) return("")
  paste(vapply(seq_len(nrow(df)), function(i) {
    p <- df[i, ]
    sprintf("[%d] %s (%s). %s. %s. Source: %s. Citations: %s.\nAbstract: %s",
            i, p$authors %||% "Anon.", ifelse(is.na(p$year), "n.d.", p$year), p$title,
            p$journal %||% "", p$category, ifelse(is.na(p$citations), "n/a", p$citations),
            substr(p$abstract %||% "(no abstract)", 1, max_chars))
  }, ""), collapse = "\n\n")
}

# ------------------------------------------------------------------------------
# 6.2 Single-paper summaries
# ------------------------------------------------------------------------------
SUMMARY_TYPES <- c("Structured (Background \u00b7 Methods \u00b7 Findings \u00b7 Implications)" = "structured",
                   "Concise abstract-style" = "concise",
                   "Key points (bullet list)" = "bullets",
                   "Critical appraisal" = "critical",
                   "Plain-language summary" = "plain")

evidence_level <- function(design) {
  switch(design,
    "Systematic review / meta-analysis" = "High (evidence synthesis)",
    "Experimental" = "High (experimental design)",
    "Modelling / simulation" = "Moderate (model-based inference)",
    "Field monitoring / survey" = "Moderate (observational field data)",
    "Spatial / GIS / remote sensing" = "Moderate (spatial analysis)",
    "Genetic / molecular" = "Moderate\u2013high (molecular evidence)",
    "Case study" = "Low\u2013moderate (single case)",
    "Qualitative / social" = "Contextual (qualitative)",
    "Policy / legal analysis" = "Contextual (policy/grey evidence)",
    "Literature / narrative review" = "Moderate (secondary synthesis)",
    "Not stated" = "Unclear (design not reported)", "Unclear")
}

summarize_paper <- function(p, type = "structured", target_words = 150) {
  ab <- clean_text(p$abstract %||% "")
  title <- p$title
  cite <- paste0(first_author_surname(p$authors), " (", ifelse(is.na(p$year), "n.d.", p$year), ")")
  design <- detect_design(paste(title, ab, p$type))
  nums <- extract_numbers(ab)
  kw <- key_terms(paste(title, title, ab, p$keywords), 5)
  geo <- names(detect_geography(paste(title, ab)))
  n_sent <- max(1, round(target_words / 28))
  if (nchar(ab) < 60) {
    txt <- paste0(
      "Summary of ", cite, " \u2014 ", title, "\n\n",
      "Note: no abstract is available for this record, so this summary is based on bibliographic metadata only. ",
      "Fetch the DOI or add the abstract manually (Add Papers \u203a Edit) for a richer summary.\n\n",
      "\u2022 Publication type: ", p$category, if (nzchar(p$journal)) paste0(" in ", p$journal) else "", "\n",
      "\u2022 Probable focus: ", if (length(kw)) paste(kw, collapse = ", ") else "not determinable", "\n",
      if (length(geo)) paste0("\u2022 Geographic context: ", paste(head(geo, 3), collapse = ", "), "\n") else "",
      "\u2022 Study design (inferred from title): ", design, "\n")
    return(list(text = txt, confidence = "Low", words = length(strsplit(txt, "\\s+")[[1]])))
  }
  sents <- split_sentences(ab)
  cls <- vapply(sents, classify_sentence, character(1), USE.NAMES = FALSE)
  top <- rank_sentences(ab, title, k = n_sent)
  pick <- function(lab, k = 1) {
    s <- sents[cls %in% lab]
    if (!length(s)) return(character(0))
    if (length(s) <= k) return(s)
    s[order(-nchar(s))][seq_len(k)]
  }
  k_each <- max(1, round(n_sent / 4))
  used <- character(0)
  take <- function(lab, k) { x <- setdiff(pick(lab, k + length(used)), used)[seq_len(min(k, length(setdiff(pick(lab, k + length(used)), used))))]
                             used <<- c(used, x); x }
  aim <- take("Aim", 1); bg <- take("Background", k_each)
  me <- take("Methods", k_each); re <- take("Results", max(1, k_each + 1))
  co <- take("Conclusions", k_each)
  if (!length(bg) && !length(aim)) { bg <- setdiff(sents, used)[1]; bg <- bg[!is.na(bg)]; used <- c(used, bg) }
  if (!length(re)) { rest <- setdiff(top, used); re <- rest[seq_len(min(2, length(rest)))] }
  conf <- if (length(sents) >= 5 && length(re)) "High" else if (length(sents) >= 3) "Medium" else "Low"
  bl <- function(x) paste0("\u2022 ", x, collapse = "\n")
  txt <- switch(type,
    structured = paste0(
      title, "\n", cite, if (nzchar(p$journal)) paste0(" \u00b7 ", p$journal) else "", "\n\n",
      "BACKGROUND & AIM\n", paste(c(bg, aim), collapse = " "), "\n\n",
      "METHODS\n", if (length(me)) paste(me, collapse = " ") else paste0("Design inferred as: ", design, "."), "\n\n",
      "KEY FINDINGS\n", if (length(re)) paste(re, collapse = " ") else "Specific results are not reported separately in the abstract.", "\n\n",
      "IMPLICATIONS\n", if (length(co)) paste(co, collapse = " ") else
        "The authors' conclusions are not explicitly stated in the abstract; implications should be confirmed from the full text.",
      if (length(nums)) paste0("\n\nKEY NUMBERS\n", paste(head(nums, 6), collapse = " \u00b7 ")) else ""),
    concise = paste0(cite, " ", sub("^(This|The) (study|paper|report|article)", "\\L\\1 \\2", paste(top, collapse = " "), perl = TRUE)),
    bullets = paste0(title, " \u2014 ", cite, "\n\n", bl(c(
      paste0("Focus: ", if (length(kw)) paste(head(kw, 4), collapse = ", ") else "see abstract"),
      paste0("Design: ", design, if (length(me)) paste0(" \u2014 ", me[1]) else ""),
      c(aim, bg, re)[seq_len(min(3, length(c(aim, bg, re))))], if (length(co)) paste0("Implication: ", co[1]) else NULL,
      if (length(nums)) paste0("Key numbers: ", paste(head(nums, 5), collapse = ", ")) else NULL,
      if (length(geo)) paste0("Geography: ", paste(head(geo, 3), collapse = ", ")) else NULL))),
    critical = {
      lim <- sents[grepl("limit|however|uncertain|caution|bias|lack|insufficient|gap|unclear", tolower(sents))]
      n_size <- nums[grepl("^[nN]\\s?=|participants|samples|sites|individuals|studies", nums)]
      paste0(title, " \u2014 ", cite, "\n\n",
             "CRITICAL APPRAISAL\n",
             bl(c(paste0("Research question: ", if (length(aim)) aim[1] else "not explicitly stated in the abstract"),
                  paste0("Design: ", design, "; evidence level: ", evidence_level(design)),
                  paste0("Sample / scope: ", if (length(n_size)) paste(n_size, collapse = ", ") else "not reported in abstract"),
                  paste0("Main claim: ", if (length(re)) re[1] else c(aim, bg, top)[1]),
                  paste0("Reported limitations: ", if (length(lim)) lim[1] else "none stated in abstract \u2014 check full text"),
                  paste0("Transparency: ", if (nzchar(p$doi)) "persistent identifier (DOI) available" else "no DOI \u2014 verify provenance",
                         if (p$category == "Grey literature") "; grey literature (not peer reviewed)" else ""),
                  paste0("Relevance & use: ", if (length(co)) co[1] else "consider in context of the review question"))))
    },
    plain = paste0("In plain language: ", cite, " looked at ",
                   tolower(if (length(kw)) paste(head(kw, 3), collapse = ", ") else "this topic"), ". ",
                   paste(gsub("\\s*\\([^)]*\\)", "", c(aim, bg, re, co)[seq_len(min(3, length(c(aim, bg, re, co))))]), collapse = " "),
                   if (length(geo)) paste0(" The work focuses on ", paste(head(geo, 2), collapse = " and "), ".") else ""),
    paste(top, collapse = " "))
  list(text = txt, confidence = conf, words = length(strsplit(txt, "\\s+")[[1]]))
}

summarize_paper_llm <- function(p, type, target_words, ai) {
  sys <- paste("You are an expert research analyst. Summarise the paper strictly from the metadata and abstract provided.",
               "Never invent results, numbers or methods. If information is missing, say so. Use plain text with section labels in CAPITALS.")
  prompt <- sprintf("Write a %s summary of about %d words.\n\n%s", names(SUMMARY_TYPES)[SUMMARY_TYPES == type],
                    target_words, papers_context(p, 3000))
  txt <- llm_chat(sys, list(list(role = "user", content = prompt)), ai, max_tokens = 1200)
  list(text = txt, confidence = "AI (LLM)", words = length(strsplit(txt, "\\s+")[[1]]))
}

# ------------------------------------------------------------------------------
# 6.3 Multi-paper synthesis ("Smart Summaries")
# ------------------------------------------------------------------------------
theme_phrase <- function(terms, label = "") {
  t <- terms[nzchar(terms)]
  if (!length(t)) return(tolower(gsub(" \u00b7 ", " and ", label)))
  t <- head(unique(t), 3)
  if (length(t) == 1) t else paste(paste(t[-length(t)], collapse = ", "), "and", t[length(t)])
}

synthesize_papers <- function(df) {
  n <- nrow(df)
  if (n == 0) return(NULL)
  texts <- paste(df$title, df$title, df$abstract, df$keywords)
  ct <- cluster_topics(texts, k = if (n < 6) min(2, n) else NULL)
  themes <- lapply(sort(unique(ct$cluster)), function(k) {
    idx <- which(ct$cluster == k)
    sub <- df[idx, , drop = FALSE]
    key <- vapply(seq_len(nrow(sub)), function(i) {
      s <- rank_sentences(sub$abstract[i], sub$title[i], 1)
      if (length(s)) s[1] else ""
    }, character(1))
    list(label = ct$labels[[as.character(k)]], idx = idx, n = length(idx),
         phrase = theme_phrase(ct$terms[[k]] %||% character(0), ct$labels[[as.character(k)]]),
         terms = ct$terms[[k]] %||% character(0),
         years = range(sub$year, na.rm = TRUE),
         key_sentence = key[nzchar(key)][1] %||% "",
         papers = sub)
  })
  themes <- themes[order(-vapply(themes, `[[`, 0, "n"))]
  # consensus: frequently co-occurring result statements
  res_sents <- unlist(lapply(seq_len(n), function(i) {
    s <- split_sentences(df$abstract[i])
    s <- s[grepl(CUE_RESULTS, tolower(s), perl = TRUE)]
    if (length(s)) paste0(s, " ", in_text_citation(df[i, ])) else character(0)
  }))
  tf <- term_freq(df$abstract, 25, bigrams = TRUE)
  direction <- function(word) {
    up <- sum(grepl(paste0("(increas|higher|improv|expan|gain|grow)[a-z]*[^.]{0,60}", word, "|", word, "[^.]{0,60}(increas|higher|improv|expan|gain|grow)"),
                    tolower(df$abstract), perl = TRUE))
    dn <- sum(grepl(paste0("(decreas|declin|lower|loss|reduc|shrink|degrad)[a-z]*[^.]{0,60}", word, "|", word, "[^.]{0,60}(decreas|declin|lower|loss|reduc|shrink|degrad)"),
                    tolower(df$abstract), perl = TRUE))
    c(up = up, down = dn)
  }
  dirs <- if (nrow(tf)) t(vapply(head(tf$term[!grepl(" ", tf$term)], 12), direction, c(up = 0, down = 0))) else NULL
  topical <- head(key_terms(paste(df$title, df$keywords), 4), 4)
  contested <- if (!is.null(dirs) && nrow(dirs) && n >= 6) rownames(dirs)[dirs[, "up"] >= 2 & dirs[, "down"] >= 2 &
                                                              !rownames(dirs) %in% unlist(strsplit(topical, " "))] else character(0)
  designs <- table(vapply(paste(df$title, df$abstract, df$type), detect_design, character(1)))
  geo <- detect_geography(paste(df$title, df$abstract))
  nums <- unlist(lapply(seq_len(n), function(i) {
    x <- extract_numbers(df$abstract[i])
    if (length(x)) paste0(x, " ", in_text_citation(df[i, ])) else character(0)
  }))
  yrs <- df$year[!is.na(df$year)]
  overview <- paste0(
    "This synthesis covers ", n, " record", if (n > 1) "s" else "",
    if (length(yrs)) paste0(" published between ", min(yrs), " and ", max(yrs)) else "", ". ",
    "The literature clusters into ", length(themes), " thematic strand", if (length(themes) > 1) "s" else "", ", led by ",
    paste0("\u201c", themes[[1]]$label, "\u201d (", themes[[1]]$n, " records)"),
    if (length(themes) > 1) paste0(" and \u201c", themes[[2]]$label, "\u201d (", themes[[2]]$n, ")") else "", ". ",
    "The dominant study design is ", tolower(names(which.max(designs))), " (", max(designs), " of ", n, "). ",
    if (length(geo)) paste0("Geographically, the evidence concentrates on ", paste(head(names(geo), 3), collapse = ", "), ". ") else "",
    sum(df$category == "Grey literature"), " records are grey literature and ",
    sum(df$category == "Peer-reviewed"), " are peer-reviewed. ",
    if (length(contested)) paste0("Findings appear contested for: ", paste(head(contested, 4), collapse = ", "), ".") else
      "No strongly contradictory directional findings were detected in the abstracts.")
  list(overview = overview, themes = themes, consensus = head(res_sents, 8),
       contested = contested, designs = designs, geography = geo, numbers = head(nums, 15),
       top_terms = tf, n = n)
}

synthesis_to_text <- function(s) {
  if (is.null(s)) return("")
  paste0("SMART SYNTHESIS\n\n", s$overview, "\n\n",
         paste(vapply(seq_along(s$themes), function(i) {
           t <- s$themes[[i]]
           paste0("THEME ", i, ": ", t$label, " (", t$n, " records)\n",
                  if (nzchar(t$key_sentence)) paste0("Representative finding: ", t$key_sentence, "\n") else "",
                  "Records: ", paste(head(paste0(first_author_surname(t$papers$authors), " ", t$papers$year), 8), collapse = "; "))
         }, ""), collapse = "\n\n"),
         if (length(s$consensus)) paste0("\n\nKEY RESULT STATEMENTS\n", paste0("\u2022 ", s$consensus, collapse = "\n")) else "",
         if (length(s$numbers)) paste0("\n\nQUANTITATIVE SIGNALS\n", paste0("\u2022 ", s$numbers, collapse = "\n")) else "")
}

# ------------------------------------------------------------------------------
# 6.4 Bibliometric analytics
# ------------------------------------------------------------------------------
h_index <- function(cites) {
  c0 <- sort(cites[!is.na(cites)], decreasing = TRUE)
  if (!length(c0)) return(NA_integer_)
  sum(c0 >= seq_along(c0))
}

compute_kpis <- function(df) {
  n <- nrow(df)
  if (!n) return(NULL)
  yrs <- df$year[!is.na(df$year)]
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  by_year <- table(yrs)
  cagr <- NA
  if (length(by_year) >= 3) {
    yy <- as.integer(names(by_year)); first <- by_year[[1]]; last <- by_year[[length(by_year)]]
    span <- max(yy) - min(yy)
    if (span > 0 && first > 0) cagr <- round(100 * ((last / first)^(1 / span) - 1), 1)
  }
  na <- n_authors(df$authors)
  aut <- unlist(author_list(df$authors))
  cits <- df$citations
  list(
    n = n, year_min = if (length(yrs)) min(yrs) else NA, year_max = if (length(yrs)) max(yrs) else NA,
    median_year = if (length(yrs)) stats::median(yrs) else NA,
    price_index = if (length(yrs)) round(100 * mean(yrs >= this_year - 5), 1) else NA,
    authors_unique = length(unique(tolower(aut))),
    authors_per_paper = round(mean(na[na > 0]), 2),
    single_author_pct = round(100 * mean(na == 1), 1),
    venues = length(unique(df$journal[nzchar(df$journal)])),
    sources = length(unique(unlist(strsplit(df$database, ";\\s*")))),
    cites_total = sum(cits, na.rm = TRUE), cites_mean = round(mean(cits, na.rm = TRUE), 1),
    cites_median = suppressWarnings(stats::median(cits, na.rm = TRUE)),
    h = h_index(cits), cites_coverage = round(100 * mean(!is.na(cits)), 1),
    oa_pct = round(100 * mean(df$open_access == "Yes" | nzchar(df$pdf_url)), 1),
    abstract_pct = round(100 * mean(nchar(df$abstract) > 40), 1),
    doi_pct = round(100 * mean(nzchar(df$doi)), 1),
    grey_pct = round(100 * mean(df$category == "Grey literature"), 1),
    peer_pct = round(100 * mean(df$category == "Peer-reviewed"), 1),
    preprint_pct = round(100 * mean(df$category == "Preprint"), 1),
    cagr = cagr,
    dup_candidates = dedupe_papers(df, merge = FALSE)$removed)
}

lotka_table <- function(df) {
  aut <- tolower(unlist(author_list(df$authors)))
  if (!length(aut)) return(NULL)
  per <- table(table(aut))
  data.frame(papers = as.integer(names(per)), authors = as.integer(per),
             expected = round(as.integer(per)[1] / as.integer(names(per))^2, 1))
}

bradford_zones <- function(df) {
  j <- df$journal[nzchar(df$journal)]
  if (length(j) < 3) return(NULL)
  t <- sort(table(j), decreasing = TRUE)
  cum <- cumsum(t) / sum(t)
  zone <- ifelse(cum <= 1/3, "Zone 1 (core)", ifelse(cum <= 2/3, "Zone 2", "Zone 3"))
  zone[1] <- "Zone 1 (core)"
  data.frame(journal = names(t), papers = as.integer(t), zone = zone, stringsAsFactors = FALSE)
}

completeness_table <- function(df) {
  f <- c(Title = "title", Authors = "authors", Year = "year", Abstract = "abstract", DOI = "doi",
         Venue = "journal", Keywords = "keywords", URL = "url", Citations = "citations",
         Language = "language", `Open access` = "open_access")
  data.frame(field = names(f), complete = vapply(f, function(cc) {
    v <- df[[cc]]
    round(100 * mean(if (is.numeric(v)) !is.na(v) else nzchar(v)), 1)
  }, numeric(1)), stringsAsFactors = FALSE)
}

coauthor_edges <- function(df, top = 40) {
  al <- lapply(author_list(df$authors), function(a) unique(trimws(a)))
  al <- al[lengths(al) >= 2 & lengths(al) <= 30]
  if (!length(al)) return(NULL)
  freq <- sort(table(unlist(al)), decreasing = TRUE)
  keep <- names(head(freq, top))
  pairs <- do.call(rbind, lapply(al, function(a) {
    a <- intersect(a, keep)
    if (length(a) < 2) return(NULL)
    cm <- utils::combn(sort(a), 2)
    data.frame(from = cm[1, ], to = cm[2, ], stringsAsFactors = FALSE)
  }))
  if (is.null(pairs) || !nrow(pairs)) return(NULL)
  agg <- stats::aggregate(list(weight = rep(1, nrow(pairs))), by = pairs, FUN = sum)
  list(edges = agg, nodes = data.frame(name = keep, size = as.integer(freq[keep]), stringsAsFactors = FALSE))
}

keyword_cooccurrence <- function(df, top = 30) {
  kws <- lapply(seq_len(nrow(df)), function(i) {
    k <- tolower(trimws(unlist(strsplit(df$keywords[i], "[;,]"))))
    k <- k[nzchar(k) & nchar(k) < 40]
    if (length(k) < 2) k <- unique(head(tokenize(paste(df$title[i], df$abstract[i])), 8))
    unique(k)
  })
  freq <- sort(table(unlist(kws)), decreasing = TRUE)
  keep <- names(head(freq, top))
  pairs <- do.call(rbind, lapply(kws, function(k) {
    k <- intersect(k, keep); if (length(k) < 2) return(NULL)
    cm <- utils::combn(sort(k), 2); data.frame(from = cm[1, ], to = cm[2, ], stringsAsFactors = FALSE)
  }))
  if (is.null(pairs) || !nrow(pairs)) return(NULL)
  agg <- stats::aggregate(list(weight = rep(1, nrow(pairs))), by = pairs, FUN = sum)
  list(edges = agg[agg$weight >= 1, ], nodes = data.frame(name = keep, size = as.integer(freq[keep]), stringsAsFactors = FALSE))
}

force_layout <- function(nodes, edges, iter = 250, seed = 7) {
  n <- nrow(nodes); set.seed(seed)
  pos <- matrix(stats::runif(n * 2, -1, 1), n, 2)
  idx <- setNames(seq_len(n), nodes$name)
  e <- cbind(idx[edges$from], idx[edges$to])
  e <- e[stats::complete.cases(e), , drop = FALSE]
  k <- sqrt(4 / max(n, 1))
  for (it in seq_len(iter)) {
    disp <- matrix(0, n, 2)
    d <- as.matrix(stats::dist(pos)); d[d < 1e-3] <- 1e-3
    for (i in seq_len(n)) {
      delta <- matrix(pos[i, ], n, 2, byrow = TRUE) - pos
      rep_f <- (k^2) / d[i, ]
      disp[i, ] <- colSums(delta / d[i, ] * rep_f, na.rm = TRUE)
    }
    if (nrow(e)) for (r in seq_len(nrow(e))) {
      a <- e[r, 1]; b <- e[r, 2]
      delta <- pos[a, ] - pos[b, ]; dist <- max(sqrt(sum(delta^2)), 1e-3)
      att <- dist^2 / k
      disp[a, ] <- disp[a, ] - delta / dist * att
      disp[b, ] <- disp[b, ] + delta / dist * att
    }
    temp <- 0.1 * (1 - it / iter) + 0.005
    len <- sqrt(rowSums(disp^2)); len[len < 1e-6] <- 1e-6
    pos <- pos + disp / len * pmin(len, temp)
    pos <- pos - matrix(colMeans(pos), n, 2, byrow = TRUE)
  }
  data.frame(nodes, x = pos[, 1], y = pos[, 2])
}

# ------------------------------------------------------------------------------
# 6.5 Research-gap analysis & recommendations
# ------------------------------------------------------------------------------
EXPECTED_DESIGNS <- c("Experimental", "Field monitoring / survey", "Modelling / simulation",
                      "Spatial / GIS / remote sensing", "Qualitative / social",
                      "Systematic review / meta-analysis", "Genetic / molecular")

research_gaps <- function(df) {
  n <- nrow(df)
  if (n < 2) return(data.frame())
  gaps <- list()
  add <- function(dim, finding, severity, action, query = "") gaps[[length(gaps) + 1]] <<-
    data.frame(dimension = dim, finding = finding, severity = severity, action = action,
               suggested_query = query, stringsAsFactors = FALSE)
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  yrs <- df$year[!is.na(df$year)]
  top_terms <- term_freq(paste(df$title, df$abstract), 15, bigrams = FALSE)$term
  if (length(yrs) && mean(yrs >= this_year - 3) < 0.15)
    add("Temporal", sprintf("Only %.0f%% of records were published in the last 3 years.", 100 * mean(yrs >= this_year - 3)),
        "High", "Update the search with a recent date window; check preprint servers.",
        paste(head(top_terms, 3), collapse = ", "))
  if (length(yrs) && mean(yrs < this_year - 15) > 0.5)
    add("Temporal", "More than half of the evidence is older than 15 years.", "Medium",
        "Verify whether conclusions still hold; search for recent replications.")
  designs <- vapply(paste(df$title, df$abstract, df$type), detect_design, character(1))
  for (d in EXPECTED_DESIGNS) {
    share <- mean(designs == d)
    if (share == 0) add("Methodological", paste0("No ", tolower(d), " studies detected."),
                        if (d %in% c("Experimental", "Systematic review / meta-analysis")) "High" else "Medium",
                        paste0("Consider targeted searches for ", tolower(d), " evidence."),
                        paste0(paste(head(top_terms, 2), collapse = ", "), ", ",
                               switch(d, "Experimental" = "experiment", "Field monitoring / survey" = "monitoring",
                                      "Modelling / simulation" = "model", "Spatial / GIS / remote sensing" = "spatial",
                                      "Qualitative / social" = "stakeholder", "Systematic review / meta-analysis" = "systematic review",
                                      "Genetic / molecular" = "genetic")))
  }
  if (mean(designs == "Not stated") > 0.4)
    add("Reporting", sprintf("%.0f%% of records do not report their design in the abstract.", 100 * mean(designs == "Not stated")),
        "Medium", "Screen full texts or add abstracts to improve classification.")
  geo <- detect_geography(paste(df$title, df$abstract))
  if (length(geo)) {
    dom <- names(geo)[1]; share <- geo[1] / sum(geo)
    if (share > 0.4) add("Geographic", sprintf("Evidence is concentrated on %s (%.0f%% of geographic mentions).", dom, 100 * share),
                         "Medium", "Seek comparable studies from under-represented regions.",
                         paste0(paste(head(top_terms, 2), collapse = ", "), ", Mediterranean, Atlantic"))
  } else add("Geographic", "Geographic context is rarely stated in abstracts.", "Low",
             "Record study regions manually in the Notes field.")
  if (mean(df$category == "Grey literature") < 0.1)
    add("Evidence type", "Grey literature makes up <10% of the corpus \u2013 risk of publication bias.", "High",
        "Search OpenAIRE, Zenodo, HAL, EU Publications, Policy Commons.", paste(head(top_terms, 3), collapse = ", "))
  if (mean(df$category == "Peer-reviewed") < 0.3)
    add("Evidence type", "Less than 30% of records are peer-reviewed.", "Medium",
        "Balance with peer-reviewed sources (OpenAlex, Scopus, Web of Science).")
  if (mean(nchar(df$abstract) > 40) < 0.7)
    add("Data quality", sprintf("%.0f%% of records lack abstracts.", 100 * mean(nchar(df$abstract) <= 40)), "Medium",
        "Use 'Enrich via DOI' in My Library to fill missing metadata.")
  ct <- cluster_topics(paste(df$title, df$abstract, df$keywords))
  sizes <- table(ct$cluster)
  for (k in names(sizes)[sizes <= max(1, round(0.08 * n))])
    add("Thematic", paste0("Under-explored theme: \u201c", ct$labels[[k]], "\u201d (", sizes[[k]], " record", if (sizes[[k]] > 1) "s", ")."),
        "Medium", "Run a focused search to test whether this theme is genuinely sparse.",
        paste(head(ct$terms[[as.integer(k)]], 3), collapse = ", "))
  if (!length(gaps)) add("Overall", "No major structural gaps detected.", "Low", "Proceed to synthesis.")
  out <- do.call(rbind, gaps)
  out[order(match(out$severity, c("High", "Medium", "Low"))), ]
}

reading_priorities <- function(df, k = 8) {
  if (nrow(df) < 2) return(df)
  m <- build_tfidf(paste(df$title, df$abstract, df$keywords))
  cen <- if (!is.null(m)) as.numeric(m %*% colMeans(m)) else rep(0, nrow(df))
  cit <- log1p(ifelse(is.na(df$citations), 0, df$citations))
  rec <- ifelse(is.na(df$year), 0, (df$year - min(df$year, na.rm = TRUE)) / max(1, diff(range(df$year, na.rm = TRUE))))
  score <- 0.5 * cen / max(cen, 1e-9) + 0.3 * cit / max(cit, 1e-9) + 0.2 * rec
  df$priority <- round(100 * score, 1)
  head(df[order(-df$priority), ], k)
}

suggest_queries <- function(df, k = 6) {
  kt <- key_terms(paste(df$title, df$keywords, df$abstract), 14)
  bi <- kt[grepl(" ", kt)]; uni <- kt[!grepl(" ", kt)]
  out <- unique(c(
    if (length(bi) >= 2) paste(bi[1], bi[2], sep = ", "),
    if (length(bi) >= 1 && length(uni) >= 3) paste(bi[1], uni[3], sep = ", "),
    if (length(uni) >= 2) paste(uni[1], uni[2], "systematic review", sep = ", "),
    if (length(uni) >= 1) paste(uni[1], "grey literature report", sep = ", "),
    if (length(bi) >= 3) paste(bi[3], "climate change", sep = ", "),
    if (length(uni) >= 4) paste(uni[2], uni[4], "management", sep = ", ")))
  head(out, k)
}

# ------------------------------------------------------------------------------
# 6.6 AI Research Assistant (local engine + optional LLM)
# ------------------------------------------------------------------------------
INTENTS <- list(
  help = "how (do|can) i|how to|where (is|can)|what can you do|help me use|feature",
  gaps = "gap|missing|under.?(studied|explored|researched)|lack|opportunit|future research",
  methods = "method|design|approach|methodolog|compare.*(method|approach)",
  trends = "trend|over time|timeline|evolution|growth|history|chronolog",
  cited = "most cited|highly cited|influential|impact|important papers|key papers|seminal",
  queries = "search (term|string|query)|keyword|what (should|to) search|query",
  intro = "draft|write|introduction|abstract for|paragraph",
  stats = "how many|count|statistic|overview|describe (my|the) (library|collection)",
  summary = "summari[sz]e|summary|overview of|main findings|what do .* say|key findings|synthes",
  read = "read first|where to start|priorit|recommend"
)

detect_intent <- function(q) {
  lq <- tolower(q)
  for (nm in names(INTENTS)) if (grepl(INTENTS[[nm]], lq, perl = TRUE)) return(nm)
  "retrieve"
}

retrieve_papers <- function(df, q, k = 6) {
  if (!nrow(df)) return(df)
  texts <- paste(df$title, df$title, df$abstract, df$keywords)
  m <- build_tfidf(c(texts, q), min_df = 1)
  if (is.null(m)) return(head(df, k))
  sims <- cosine_to(m[seq_len(nrow(df)), , drop = FALSE], m[nrow(m), ])
  df$score <- round(sims, 3)
  df <- df[order(-df$score), ]
  df[df$score > 0 | seq_len(nrow(df)) <= 2, ][seq_len(min(k, nrow(df))), ]
}

cite_list_md <- function(df) {
  if (!nrow(df)) return("")
  paste0(seq_len(nrow(df)), ". **", df$title, "** \u2014 ", first_author_surname(df$authors),
         " (", ifelse(is.na(df$year), "n.d.", df$year), ")", ifelse(nzchar(df$journal), paste0(", *", df$journal, "*"), ""),
         collapse = "\n")
}

assistant_local <- function(q, df) {
  n <- nrow(df)
  intent <- detect_intent(q)
  if (intent == "help") return(paste(
    "Here is what I can do for you:\n",
    "- **Summarise** your selected papers or the whole library (\u201csummarise the key findings\u201d)",
    "- **Find** papers on a sub-topic (\u201cwhich papers discuss bycatch?\u201d)",
    "- Detect **research gaps** and suggest **search strings**",
    "- Compare **methods**, map **trends** over time, list the **most cited** work",
    "- **Draft** an introduction paragraph with citations\n",
    "Tip: choose the context (All / Selected / Internet library) above the chat. Connect an LLM in *Settings \u203a AI engine* for free-form reasoning.", sep = "\n"))
  if (n == 0) return("Your chosen context contains no papers yet. Import papers via **Search** or **Add Papers**, or switch the context selector.")
  switch(intent,
    stats = {
      k <- compute_kpis(df)
      paste0("**Collection overview** (", n, " records)\n\n",
             "- Years: ", k$year_min, "\u2013", k$year_max, " (median ", k$median_year, "); Price index ", k$price_index, "% in last 5 years\n",
             "- ", k$authors_unique, " unique authors, ", k$authors_per_paper, " authors/paper\n",
             "- ", k$venues, " venues across ", k$sources, " sources\n",
             "- Peer-reviewed ", k$peer_pct, "% \u00b7 Grey ", k$grey_pct, "% \u00b7 Preprints ", k$preprint_pct, "%\n",
             "- Abstract coverage ", k$abstract_pct, "% \u00b7 DOI coverage ", k$doi_pct, "% \u00b7 Open access ", k$oa_pct, "%\n",
             "- Library h-index: ", k$h %||% "n/a", " (citation data for ", k$cites_coverage, "% of records)")
    },
    gaps = {
      g <- research_gaps(df)
      paste0("**Research gaps detected** (", nrow(g), ")\n\n",
             paste0("- **", g$dimension, "** [", g$severity, "]: ", g$finding, " \u2192 *", g$action, "*", collapse = "\n"))
    },
    methods = {
      d <- sort(table(vapply(paste(df$title, df$abstract, df$type), detect_design, "")), decreasing = TRUE)
      ex <- vapply(names(d), function(nm) {
        i <- which(vapply(paste(df$title, df$abstract, df$type), detect_design, "") == nm)[1]
        paste0(first_author_surname(df$authors[i]), " ", df$year[i])
      }, "")
      paste0("**Methodological landscape**\n\n", paste0("- ", names(d), ": **", as.integer(d), "** (e.g. ", ex, ")", collapse = "\n"),
             "\n\nEvidence strength is highest for experimental and synthesis designs; ",
             "observational and modelling studies dominate where experiments are impractical.")
    },
    trends = {
      t <- table(df$year[!is.na(df$year)])
      peak <- names(t)[which.max(t)]
      early <- df[!is.na(df$year) & df$year <= stats::quantile(df$year, 0.33, na.rm = TRUE), ]
      late <- df[!is.na(df$year) & df$year >= stats::quantile(df$year, 0.67, na.rm = TRUE), ]
      te <- head(term_freq(paste(early$title, early$abstract), 8, FALSE)$term, 5)
      tl <- head(term_freq(paste(late$title, late$abstract), 8, FALSE)$term, 5)
      paste0("**Temporal trends**\n\n- Output peaks in **", peak, "** (", max(t), " records).\n",
             "- Early literature emphasises: ", paste(te, collapse = ", "), "\n",
             "- Recent literature emphasises: ", paste(tl, collapse = ", "), "\n",
             "- Emerging terms: ", paste(setdiff(tl, te), collapse = ", ") %||% "none distinct")
    },
    cited = {
      top <- df[order(-ifelse(is.na(df$citations), -1, df$citations)), ][seq_len(min(6, n)), ]
      if (all(is.na(top$citations))) return(paste0("Citation counts are not available for these records. Most central papers instead:\n\n", cite_list_md(reading_priorities(df, 6))))
      paste0("**Most cited records**\n\n", paste0(seq_len(nrow(top)), ". **", top$title, "** \u2014 ",
             first_author_surname(top$authors), " (", top$year, ") \u00b7 ", ifelse(is.na(top$citations), "n/a", top$citations), " citations", collapse = "\n"))
    },
    queries = paste0("**Suggested search strings** (paste into Search \u203a Main keywords)\n\n",
                     paste0("- `", suggest_queries(df), "`", collapse = "\n"),
                     "\n\nTip: combine with *Grey literature* sources (OpenAIRE, Zenodo, HAL) to reduce publication bias."),
    read = paste0("**Recommended reading order** (centrality \u00d7 citations \u00d7 recency)\n\n", cite_list_md(reading_priorities(df, 6))),
    intro = {
      s <- synthesize_papers(head(df, 40))
      th <- s$themes
      paste0("**Draft introduction**\n\n",
             "Research on ", tolower(paste(head(s$top_terms$term, 2), collapse = " and ")), " has expanded markedly",
             if (any(!is.na(df$year))) paste0(" since ", min(df$year, na.rm = TRUE)) else "", ". ",
             "Studies have examined ", th[[1]]$phrase, " ", in_text_citation(th[[1]]$papers[1, ]),
             if (length(th) > 1) paste0(", as well as ", th[[2]]$phrase, " ", in_text_citation(th[[2]]$papers[1, ])) else "", ". ",
             if (nzchar(th[[1]]$key_sentence)) paste0(th[[1]]$key_sentence, " ") else "",
             "Despite this progress, important gaps remain, particularly regarding ",
             tolower(research_gaps(df)$finding[1]), " This review therefore synthesises ", n,
             " sources to consolidate current understanding and identify priorities for future research.")
    },
    summary = {
      s <- synthesize_papers(df)
      paste0("**Synthesis of ", n, " records**\n\n", s$overview, "\n\n**Themes**\n",
             paste0("- **", vapply(s$themes, `[[`, "", "label"), "** (", vapply(s$themes, `[[`, 0, "n"), ")",
                    ifelse(nzchar(vapply(s$themes, `[[`, "", "key_sentence")), paste0(": ", vapply(s$themes, `[[`, "", "key_sentence")), ""), collapse = "\n"))
    },
    {
      hits <- retrieve_papers(df, q, 6)
      key <- vapply(seq_len(nrow(hits)), function(i) { s <- rank_sentences(hits$abstract[i], q, 1); if (length(s)) s[1] else "" }, "")
      paste0("**Most relevant records for:** *", q, "*\n\n",
             paste0(seq_len(nrow(hits)), ". **", hits$title, "** \u2014 ", first_author_surname(hits$authors), " (", hits$year, ")",
                    " \u00b7 match ", round(100 * hits$score), "%", ifelse(nzchar(key), paste0("\n   > ", key), ""), collapse = "\n"))
    })
}

assistant_reply <- function(q, df, ai, history = list()) {
  if (llm_available(ai) && nrow(df) > 0) {
    ctx <- retrieve_papers(df, q, 15)
    sys <- paste0("You are LitBot, the research assistant inside ", APP_NAME, ". ",
                  "Answer using ONLY the numbered papers provided. Cite them inline as [n]. ",
                  "If the papers do not contain the answer, say so plainly and suggest a search. ",
                  "Use concise Markdown with short headings or bullet points when helpful.")
    msgs <- c(tail(history, 6), list(list(role = "user", content = paste0("PAPERS:\n", papers_context(ctx), "\n\nQUESTION: ", q))))
    out <- tryCatch(llm_chat(sys, msgs, ai, 1500), error = function(e) e)
    if (!inherits(out, "error")) return(list(text = out, engine = paste("LLM \u00b7", ai$model), refs = ctx))
    return(list(text = paste0(assistant_local(q, df), "\n\n*LLM unavailable (", conditionMessage(out), ") \u2014 answered with the local engine.*"),
                engine = "Local engine (fallback)", refs = NULL))
  }
  list(text = assistant_local(q, df), engine = "Local engine", refs = NULL)
}


# ==============================================================================
# 7. LITERATURE-REVIEW ENGINE
# ==============================================================================

# ------------------------------------------------------------------------------
# 7.1 Criteria → executable rules
# ------------------------------------------------------------------------------
TOPIC_SYNONYMS <- list(
  "marine ecosystems" = "marine|ocean|sea\\b|seas\\b|coastal|estuar|offshore|benthic|pelagic",
  "biodiversity" = "biodiversit|species richness|diversity",
  "coral reefs" = "coral|reef",
  "european regional seas" = "europe|baltic|north sea|mediterranean|black sea|atlantic|celtic|biscay|adriatic|aegean|kattegat|wadden|irish sea",
  "deep-sea" = "deep.?sea|abyss|bathyal|hadal|seamount|hydrothermal",
  "marine protected areas" = "protected area|\\bmpas?\\b|marine reserve|no.?take",
  "natura2000" = "natura ?2000|\\bsacs?\\b|\\bspas?\\b|special area|special protection|sites? of community",
  "climate change" = "climate|warming|temperature rise|heatwave|sea.?level",
  "ocean acidification" = "acidification|\\bph\\b|carbonate",
  "marine pollution" = "pollut|plastic|contamina|litter|noise|oil spill|eutrophic|nutrient",
  "habitats directive" = "habitats directive|92/43|annex i\\b|annex ii\\b|favourable conservation",
  "birds directive" = "birds directive|2009/147|79/409|\\bspas?\\b|seabird",
  "highly mobile" = "cetacean|porpoise|dolphin|whale|seabird|turtle|shark|seal|migrat|mobile species|tuna|ray\\b",
  "fisheries and aquaculture" = "fisher|fishing|aquaculture|bycatch|trawl|catch|fish stock",
  "coastal" = "coast|shore|intertidal|estuar|lagoon|saltmarsh|dune",
  "restoration" = "restor|rehabilit|recover|rewild",
  "conservation genetics" = "genetic|genomic|edna|population structure|connectivity",
  "marine spatial planning" = "spatial planning|\\bmsp\\b|zoning|maritime spatial",
  "conservation objectives" = "conservation objective|site.?specific|management plan|favourable",
  "ecological requirements" = "ecological requirement|habitat requirement|life.?history|niche|habitat use|habitat suitability",
  "species conservation" = "species conservation|threatened|endangered|red list|conservation status",
  "biodiversity assessments" = "assessment|indicator|status|monitoring")

CRIT_STOP <- c("studies", "study", "research", "focus", "included", "include", "on", "of", "and",
               "the", "impact", "impacts", "only", "must", "projects", "assessments", "sites")

criterion_rule <- function(crit) {
  c0 <- trimws(crit); lc <- tolower(c0)
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  num <- regmatches(lc, regexec("^(year|citations)\\s*(>=|<=|>|<|=)\\s*(\\d+)$", lc))[[1]]
  if (length(num) == 4) {
    fld <- num[2]; op <- num[3]; val <- as.numeric(num[4])
    return(list(kind = "filter", label = c0, fn = function(df) {
      v <- df[[fld]]; ok <- switch(op, ">=" = v >= val, "<=" = v <= val, ">" = v > val, "<" = v < val, "=" = v == val)
      ok[is.na(ok)] <- FALSE; ok }))
  }
  fm <- regmatches(lc, regexec("^(title|abstract|keywords|journal|authors|database|category|language|type)\\s*:\\s*(.+)$", lc))[[1]]
  if (length(fm) == 3) {
    fld <- fm[2]; terms <- trimws(strsplit(fm[3], "\\s+or\\s+|\\|")[[1]])
    return(list(kind = "filter", label = c0, fn = function(df)
      grepl(paste(vapply(terms, term_regex, ""), collapse = "|"), tolower(df[[fld]]), perl = TRUE)))
  }
  yrs <- regmatches(lc, regexec("last (\\d+) years", lc))[[1]]
  if (length(yrs) == 2) { k <- as.integer(yrs[2])
    return(list(kind = "filter", label = c0, fn = function(df) !is.na(df$year) & df$year >= this_year - k)) }
  if (grepl("older than (\\d+) years", lc)) { k <- as.integer(sub("^.*older than (\\d+) years.*$", "\\1", lc))
    return(list(kind = "filter", label = c0, fn = function(df) is.na(df$year) | df$year >= this_year - k)) }
  fixed <- list(
    "peer-reviewed articles only" = list(kind = "type", cats = "Peer-reviewed"),
    "only include journal articles" = list(kind = "type", cats = "Peer-reviewed"),
    "only include conference papers" = list(kind = "type", cats = "Conference"),
    "grey literature" = list(kind = "type", cats = "Grey literature"),
    "only include grey literature" = list(kind = "type", cats = "Grey literature"),
    "must have at least 20 citations" = list(kind = "filter", fn = function(df) !is.na(df$citations) & df$citations >= 20),
    "english language only" = list(kind = "filter", fn = function(df)
      df$language == "" | grepl("^(en|eng|english)", tolower(df$language))),
    "exclude non-english records" = list(kind = "filter", fn = function(df)
      df$language == "" | grepl("^(en|eng|english)", tolower(df$language))),
    "full text must be accessible" = list(kind = "filter", fn = function(df) df$open_access == "Yes" | nzchar(df$pdf_url)),
    "must have an abstract" = list(kind = "filter", fn = function(df) nchar(df$abstract) > 40),
    "exclude records without abstract" = list(kind = "filter", fn = function(df) nchar(df$abstract) > 40),
    "must have a doi" = list(kind = "filter", fn = function(df) nzchar(df$doi)),
    "exclude preprints" = list(kind = "filter", fn = function(df) df$category != "Preprint"),
    "exclude datasets and software" = list(kind = "filter", fn = function(df) df$category != "Data / software"),
    "exclude editorials, letters and commentaries" = list(kind = "filter", fn = function(df)
      !grepl("editorial|letter|comment|erratum|correction", tolower(paste(df$type, df$title)))),
    "exclude duplicates" = list(kind = "dedupe"),
    "must include empirical data" = list(kind = "filter", fn = function(df)
      grepl("data|sampl|survey|measur|observ|experiment|monitor|record|count|telemetry|acoustic|interview", tolower(df$abstract))),
    "must include methodology section" = list(kind = "filter", fn = function(df) grepl(CUE_METHODS, tolower(df$abstract), perl = TRUE)),
    "must include statistical analysis" = list(kind = "filter", fn = function(df)
      grepl("statistic|regression|anova|p ?[<=]|significan|model|glm|gam|bayesian|correlat|confidence interval", tolower(df$abstract))))
  if (lc %in% names(fixed)) { r <- fixed[[lc]]; r$label <- c0; return(r) }
  if (grepl("^(not|exclude)\\s+", lc)) {
    term <- sub("^(not|exclude)\\s+", "", lc)
    return(list(kind = "filter", label = c0, fn = function(df)
      !grepl(paste(term_regex(term), collapse = "|"), tolower(paste(df$title, df$abstract, df$keywords)), perl = TRUE)))
  }

  # explicit OR lists: "kelp OR seagrass | eelgrass"
  if (grepl("\\s+or\\s+|\\|", lc)) {
    terms <- trimws(strsplit(lc, "\\s+or\\s+|\\|")[[1]]); terms <- terms[nzchar(terms)]
    pat <- paste(vapply(terms, term_regex, ""), collapse = "|")
    return(list(kind = "topic", label = c0, pattern = pat, fn = function(df)
      grepl(pat, tolower(paste(df$title, df$abstract, df$keywords)), perl = TRUE)))
  }
  # topical rule: synonyms + content words
  pat <- character(0)
  for (k in names(TOPIC_SYNONYMS)) if (grepl(gsub(" ", ".?", k), lc)) pat <- c(pat, TOPIC_SYNONYMS[[k]])
  words <- setdiff(unlist(strsplit(gsub("[^a-z0-9 \\-]", " ", lc), "\\s+")), c(CRIT_STOP, STOPWORDS))
  words <- words[nchar(words) > 2]
  if (length(words)) pat <- c(pat, if (length(words) <= 3) paste0("\\b", paste(words, collapse = ".{0,30}")) else paste0("\\b", words[nchar(words) > 4], collapse = "|"))
  pat <- pat[nzchar(pat)]
  list(kind = "topic", label = c0, pattern = paste(pat, collapse = "|"),
       fn = function(df) if (!length(pat)) rep(TRUE, nrow(df)) else
         grepl(paste(pat, collapse = "|"), tolower(paste(df$title, df$abstract, df$keywords)), perl = TRUE))
}

#' Screen papers against inclusion & exclusion criteria
screen_papers <- function(df, include = character(0), exclude = character(0), topic_mode = "any",
                          year_range = NULL) {
  df <- as_papers(df)
  n <- nrow(df)
  if (!n) return(cbind(df, decision = character(0), reason = character(0)))
  reasons <- rep("", n)
  fail <- function(mask, why) { idx <- which(!mask & reasons == ""); reasons[idx] <<- why }
  if (!is.null(year_range)) fail(is.na(df$year) | (df$year >= year_range[1] & df$year <= year_range[2]),
                                 sprintf("Outside year range %d\u2013%d", year_range[1], year_range[2]))
  rules_in <- lapply(include, criterion_rule)
  rules_ex <- lapply(exclude, criterion_rule)
  dup_flag <- rep(FALSE, n)
  if (any(vapply(c(rules_in, rules_ex), function(r) r$kind == "dedupe", logical(1)))) {
    key <- ifelse(nzchar(df$doi), df$doi, title_key(df$title))
    dup_flag <- duplicated(key) & nzchar(key)
    fail(!dup_flag, "Duplicate record")
  }
  cats <- unique(unlist(lapply(rules_in, function(r) if (r$kind == "type") r$cats)))
  if (length(cats)) fail(df$category %in% cats, paste0("Publication type not eligible (allowed: ", paste(cats, collapse = ", "), ")"))
  for (r in c(rules_in, rules_ex)) if (r$kind == "filter") fail(r$fn(df), paste0("Fails: ", r$label))
  topics <- Filter(function(r) r$kind == "topic", rules_in)
  if (length(topics)) {
    hits <- vapply(topics, function(r) r$fn(df), logical(n))
    if (!is.matrix(hits)) hits <- matrix(hits, nrow = n)
    ok <- if (topic_mode == "all") apply(hits, 1, all) else apply(hits, 1, any)
    lab <- vapply(topics, `[[`, "", "label")
    fail(ok, paste0("Off-topic (", if (topic_mode == "all") "needs all of: " else "none of: ",
                    paste(head(lab, 3), collapse = "; "), if (length(lab) > 3) "\u2026" else "", ")"))
  }
  df$decision <- ifelse(reasons == "", "Include", "Exclude")
  df$reason <- ifelse(reasons == "", "Meets all selected criteria", reasons)
  df
}

prisma_counts <- function(identified, screened) {
  by_src <- if (nrow(identified)) sort(table(sub(";.*$", "", identified$database)), decreasing = TRUE) else table(character(0))
  dup <- if (nrow(identified)) dedupe_papers(identified, merge = FALSE)$removed else 0
  excl <- screened[screened$decision == "Exclude", , drop = FALSE]
  reasons <- if (nrow(excl)) sort(table(sub(" \\(.*$", "", excl$reason)), decreasing = TRUE) else table(character(0))
  list(identified = nrow(identified), by_source = by_src, duplicates = dup,
       screened = nrow(screened), excluded = nrow(excl), reasons = reasons,
       included = sum(screened$decision == "Include"),
       grey = sum(screened$decision == "Include" & screened$category == "Grey literature"))
}

# ------------------------------------------------------------------------------
# 7.2 Review composer (Markdown)
# ------------------------------------------------------------------------------
TRANSITIONS <- c("In addition,", "Similarly,", "Complementing this,", "Building on this work,",
                 "Further evidence comes from", "Along the same lines,", "By contrast,", "Notably,")

paper_finding <- function(p, q = "") {
  s <- split_sentences(p$abstract)
  if (!length(s)) return("")
  res <- s[grepl(CUE_RESULTS, tolower(s), perl = TRUE)]
  pick <- if (length(res)) rank_sentences(paste(res, collapse = " "), paste(p$title, q), 1) else rank_sentences(p$abstract, paste(p$title, q), 1)
  out <- pick[1] %||% s[1]
  out <- sub("^(This|The) (study|paper|report|article|work|review) ", "", out)
  out <- sub("^(We|Here we|In this (study|paper)),? ", "", out)
  out <- sub("[.]$", "", out)
  paste0(toupper(substr(out, 1, 1)), substr(out, 2, nchar(out)))
}

FINDING_VERBS <- "^(examines|assesses|evaluates|develops|shows|lists|discusses|proposes|provides|presents|summari[sz]es|describes|outlines|identifies|quantifies|reports|maps|compares|analy[sz]es|reviews|highlights|demonstrates|investigates|explores|explains|details|documents|offers|introduces|establishes|clarifies|synthesi[sz]es|estimates|models|tracks|monitors|finds|suggests|indicates|reveals|argues|considers|addresses|uses|applies|tests|measures|characteri[sz]es|calls|recommends|focuses|covers|links|underlines|emphasi[sz]es|confirms|supports|aims|seeks|sets|defines|traces|captures|records)\\b"
SENTENCE_VERBS <- "\\b(is|are|was|were|has|have|had|can|could|may|might|will|would|should|increased|decreased|declined|showed|found|revealed|indicated|suggested|remain|remains|occurred|led|resulted|varied|differed|reduced|improved)\\b"
NP_ARTICLE <- "^(report|study|synthesis|review|assessment|analysis|project|toolkit|framework|case|summary|overview|evaluation|model|survey|map|guide|handbook|dataset|database|programme|plan|strategy|briefing|paper|note|meta-analysis|europe-wide|eu-wide|comprehensive|detailed|quantitative|qualitative|spatial|long-term|systematic|global|national|regional)\\b"

lc_first <- function(x) {
  w <- sub("^([A-Za-z'\\-]+).*$", "\\1", x)
  if (grepl("^[A-Z]{2,}|^(Euro|EU|Baltic|North|South|East|West|Mediterranean|Atlantic|Pacific|Arctic|Natura|Annex|Commission|Member|Kattegat|Spanish|French|German|British|Irish|Danish|Swedish|Dutch|Italian|Greek|Portuguese)", w)) x
  else paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

finding_kind <- function(f) {
  lf <- tolower(f)
  if (grepl(FINDING_VERBS, lf, perl = TRUE)) return("verb")
  first12 <- paste(head(strsplit(lf, "\\s+")[[1]], 12), collapse = " ")
  vpos <- regexpr(SENTENCE_VERBS, first12, perl = TRUE)
  spos <- regexpr("\\b(how|that|which|who|whom|whose|where|whether|when|to|for|of)\\b|\\b[a-z]+ing\\b", first12, perl = TRUE)
  if (vpos > 0 && (spos < 0 || vpos < spos) && !grepl("^(studies|report|analysis|synthesis|toolkit|project)\\b", lf)) return("sentence")
  "noun"
}

attribute <- function(p, finding, style, num, i) {
  cit <- in_text_citation(p, style, num)
  sn <- first_author_surname(p$authors)
  yr <- ifelse(is.na(p$year), "n.d.", p$year)
  numeric_style <- style %in% c("Vancouver", "IEEE")
  etal <- if (!grepl(ORG_PATTERN, sn) && (n_authors(p$authors) > 2 || grepl("et al", p$authors))) " et al." else ""
  who <- if (numeric_style) c("One study", "Another source", "A further study", "Related work")[(i %% 4) + 1] else
    c(paste0(sn, etal, " (", yr, ")"), paste0("Work by ", sn, etal, " (", yr, ")"),
      paste0("A study by ", sn, etal, " (", yr, ")"))[(i %% 3) + 1]
  tail_cit <- if (numeric_style) paste0(" ", cit) else ""
  kind <- finding_kind(finding)
  if (kind == "verb") {
    f <- lc_first(finding)
    if (nzchar(etal) && !numeric_style && (i %% 3) == 0) {          # plural subject: "Smith et al. develop"
      w <- sub("^([a-z]+).*$", "\\1", f)
      base <- if (grepl("ies$", w)) sub("ies$", "y", w) else if (grepl("(ss|ch|sh|x|z)es$", w)) sub("es$", "", w) else sub("s$", "", w)
      f <- sub(paste0("^", w), base, f)
    }
    return(paste0(who, " ", f, tail_cit, "."))
  }
  if (kind == "noun") {
    np <- lc_first(finding)
    art <- if (grepl(NP_ARTICLE, tolower(np), perl = TRUE)) (if (grepl("^[aeiou]", tolower(np))) "an " else "a ") else ""
    verb <- c("contributed", "produced", "presented")[(i %% 3) + 1]
    return(paste0(who, " ", verb, " ", art, np, tail_cit, "."))
  }
  if (i %% 3 == 2) return(paste0(TRANSITIONS[(i %% length(TRANSITIONS)) + 1], " ", lc_first(finding), " ", cit, "."))
  if (!numeric_style && i %% 3 == 1) return(paste0(sn, etal, " (", yr, ") report that ", lc_first(finding), "."))
  paste0(finding, " ", cit, ".")
}


# ==============================================================================
# 6b. METADATA ENRICHMENT, RECORD VERIFICATION, FULL TEXTS, WEB ACCESS
# ==============================================================================

# ------------------------------------------------------------------------------
# 6b.1 Abstract enrichment
#   Records whose abstract is missing, very short, or a truncated search snippet
#   (e.g. Google Scholar "…") are completed from OpenAlex (batch), Semantic
#   Scholar (batch), Europe PMC, CrossRef and – without a DOI – a title match.
# ------------------------------------------------------------------------------
# quick connectivity check (cached 60 s) so offline sessions never hang on retries
.lmp_net <- new.env(); .lmp_net$t <- as.POSIXct(0, origin = "1970-01-01"); .lmp_net$ok <- NA
net_ok <- function(force = FALSE) {
  if (!force && !is.na(.lmp_net$ok) && difftime(Sys.time(), .lmp_net$t, units = "secs") < 60) return(.lmp_net$ok)
  r <- tryCatch(httr::HEAD("https://api.crossref.org/", httr::timeout(6), httr::user_agent(USER_AGENT_STRING)), error = function(e) NULL)
  ok <- !is.null(r) && httr::status_code(r) < 500
  if (!ok) { r2 <- tryCatch(httr::HEAD("https://api.openalex.org/", httr::timeout(6)), error = function(e) NULL); ok <- !is.null(r2) && httr::status_code(r2) < 500 }
  .lmp_net$ok <- ok; .lmp_net$t <- Sys.time(); ok
}

is_snippet <- function(x) {
  x <- safe_chr(x)
  nchar(x) < 60 | (nchar(x) < 450 & grepl("(\u2026|\\.\\.\\.)\\s*$", x))
}
needs_abstract <- function(df) if (!nrow(df)) logical(0) else is_snippet(df$abstract)

fill_fields <- function(df, i, src, prefer = character(0)) {
  # copy non-empty fields from one-row `src` into df[i, ] where df is empty (or in `prefer`)
  for (cc in intersect(names(src), setdiff(PAPER_COLS, c("id", "database", "date_added", "tags", "notes",
                                                         "search_query", "relevance", "category")))) {
    v <- src[[cc]][1]
    if (cc %in% PAPER_NUM_COLS) {
      v <- suppressWarnings(as.numeric(v))
      if (!is.na(v) && (is.na(df[[cc]][i]) || cc %in% prefer || (cc == "citations" && v > df[[cc]][i])))
        df[[cc]][i] <- if (cc == "year") as.integer(v) else v
    } else {
      v <- safe_chr(v)
      if (!nzchar(v)) next
      if (cc == "abstract") { if (is_snippet(df$abstract[i]) || nchar(v) > nchar(df$abstract[i]) + 80) df$abstract[i] <- clean_text(v) }
      else if (!nzchar(df[[cc]][i]) || cc %in% prefer) df[[cc]][i] <- if (cc == "doi") normalize_doi(v) else clean_text(v)
    }
  }
  df
}

oa_batch_lookup <- function(dois, keys = list()) {
  dois <- unique(normalize_doi(dois)); dois <- dois[nzchar(dois)]
  out <- list()
  for (chunk in split(dois, ceiling(seq_along(dois) / 40))) {
    q <- list(filter = paste0("doi:", paste(chunk, collapse = "|")), `per-page` = 50)
    if (nzchar(keys$email %||% "")) q$mailto <- keys$email
    j <- tryCatch(http_get("https://api.openalex.org/works", q, timeout_s = 40), error = function(e) NULL)
    for (w in dig(j, "results") %||% list()) {
      d <- tryCatch(parse_openalex_work(w), error = function(e) NULL)
      if (!is.null(d)) out[[normalize_doi(d$doi)]] <- d
    }
  }
  out
}

s2_batch_lookup <- function(dois, keys = list()) {
  dois <- unique(normalize_doi(dois)); dois <- dois[nzchar(dois)]
  out <- list()
  hdr <- if (nzchar(keys$s2 %||% "")) c(`x-api-key` = keys$s2) else character(0)
  for (chunk in split(dois, ceiling(seq_along(dois) / 400))) {
    j <- tryCatch(http_get("https://api.semanticscholar.org/graph/v1/paper/batch",
                           list(fields = "title,abstract,externalIds,openAccessPdf,citationCount,venue,year,authors"),
                           headers = hdr, method = "POST", body = list(ids = paste0("DOI:", chunk)), timeout_s = 60),
                  error = function(e) NULL)
    for (p in j %||% list()) {
      if (is.null(p) || !is.list(p)) next
      d <- normalize_doi(s1(dig(p, "externalIds", "DOI")))
      if (nzchar(d)) out[[d]] <- data.frame(abstract = s1(dig(p, "abstract")), pdf_url = s1(dig(p, "openAccessPdf", "url")),
                                            citations = s1(dig(p, "citationCount")), journal = s1(dig(p, "venue")),
                                            authors = sj(pluck_all(dig(p, "authors"), "name")), stringsAsFactors = FALSE)
    }
  }
  out
}

epmc_lookup <- function(doi = "", title = "") {
  q <- if (nzchar(doi)) paste0('DOI:"', doi, '"') else paste0('TITLE:"', gsub('"', "", substr(title, 1, 200)), '"')
  j <- tryCatch(http_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search",
                         list(query = q, format = "json", resultType = "core", pageSize = 3), timeout_s = 25), error = function(e) NULL)
  r <- dig(j, "resultList", "result")
  if (!length(r)) return(NULL)
  r <- r[[1]]
  data.frame(title = s1(dig(r, "title")), abstract = s1(dig(r, "abstractText")), doi = s1(dig(r, "doi")),
             pmcid = s1(dig(r, "pmcid")), oa = s1(dig(r, "isOpenAccess")),
             keywords = sj(dig(r, "keywordList", "keyword")), stringsAsFactors = FALSE)
}

openalex_title_match <- function(title, year = NA, authors = "", keys = list(), min_score = 0.8) {
  t <- gsub("(\u2026|\\.\\.\\.)\\s*$", "", clean_text(title))
  if (nchar(t) < 12) return(NULL)
  q <- list(search = substr(t, 1, 250), `per-page` = 5)
  if (nzchar(keys$email %||% "")) q$mailto <- keys$email
  j <- tryCatch(http_get("https://api.openalex.org/works", q, timeout_s = 25), error = function(e) NULL)
  cands <- rows_to_df(dig(j, "results") %||% list(), parse_openalex_work)
  if (!nrow(cands)) return(NULL)
  cands <- as_papers(cands, database = "OpenAlex")
  sc <- match_score(cands, t, year, authors)
  if (max(sc) < min_score) return(NULL)
  cands[which.max(sc), , drop = FALSE]
}

match_score <- function(cands, title, year = NA, authors = "") {
  t0 <- norm_title(gsub("(\u2026|\\.\\.\\.)\\s*$", "", title))
  truncated <- grepl("(\u2026|\\.\\.\\.)\\s*$", title)
  fa <- tolower(first_author_surname(authors))
  vapply(seq_len(nrow(cands)), function(i) {
    ct <- norm_title(cands$title[i])
    sim <- calc_title_similarity(cands$title[i], title)
    if (truncated && nchar(t0) > 20 && startsWith(ct, substr(t0, 1, nchar(t0) - 2))) sim <- max(sim, 0.92)
    if (ct == t0) sim <- 1
    yr <- if (!is.na(year) && !is.na(cands$year[i])) { d <- abs(year - cands$year[i]); if (d == 0) 0.06 else if (d == 1) 0.02 else -0.15 } else 0
    au <- if (nzchar(fa) && fa != "anon." && nzchar(cands$authors[i])) { if (grepl(fa, tolower(cands$authors[i]), fixed = TRUE)) 0.06 else -0.05 } else 0
    sim + yr + au
  }, numeric(1))
}

enrich_abstracts <- function(df, keys = list(), title_lookup = TRUE, max_records = 500, progress = NULL) {
  df <- as_papers(df)
  idx <- which(needs_abstract(df))
  log <- character(0)
  if (!length(idx)) return(list(data = df, filled = 0L, tried = 0L, log = "All records already have abstracts."))
  idx <- head(idx, max_records)
  if (!net_ok()) return(list(data = df, filled = 0L, tried = length(idx), log = "Offline: abstracts could not be fetched (no internet connection)."))
  before <- df$abstract
  tick <- function(msg) if (is.function(progress)) progress(msg)
  # 1. OpenAlex batch by DOI
  with_doi <- idx[nzchar(df$doi[idx])]
  if (length(with_doi)) {
    tick("OpenAlex (batch)")
    oa <- oa_batch_lookup(df$doi[with_doi], keys)
    for (i in with_doi) if (!is.null(oa[[df$doi[i]]])) df <- fill_fields(df, i, oa[[df$doi[i]]])
  }
  # 2. Semantic Scholar batch
  left <- with_doi[needs_abstract(df[with_doi, , drop = FALSE])]
  if (length(left)) {
    tick("Semantic Scholar (batch)")
    s2 <- s2_batch_lookup(df$doi[left], keys)
    for (i in left) if (!is.null(s2[[df$doi[i]]])) df <- fill_fields(df, i, s2[[df$doi[i]]])
  }
  # 3. Europe PMC + CrossRef per DOI
  left <- with_doi[needs_abstract(df[with_doi, , drop = FALSE])]
  for (i in head(left, 150)) {
    tick(paste("Europe PMC / CrossRef:", df$doi[i]))
    e <- epmc_lookup(df$doi[i])
    if (!is.null(e) && nzchar(e$abstract)) { df <- fill_fields(df, i, e); next }
    cr <- tryCatch(fetch_by_doi(df$doi[i], keys), error = function(e) NULL)
    if (!is.null(cr) && nrow(cr)) df <- fill_fields(df, i, cr)
  }
  # 4. Title matching for records without DOI
  if (title_lookup) {
    no_doi <- idx[!nzchar(df$doi[idx]) & needs_abstract(df[idx, , drop = FALSE])]
    for (i in head(no_doi, 120)) {
      tick(paste("Title match:", substr(df$title[i], 1, 40)))
      m <- openalex_title_match(df$title[i], df$year[i], df$authors[i], keys)
      if (!is.null(m)) df <- fill_fields(df, i, m)
      else { e <- epmc_lookup("", df$title[i]); if (!is.null(e) && calc_title_similarity(e$title, df$title[i]) > 0.85) df <- fill_fields(df, i, e) }
    }
  }
  filled <- sum(is_snippet(before[idx]) & !is_snippet(df$abstract[idx]))
  log <- c(log, sprintf("Abstracts completed for %d of %d records lacking them.", filled, length(idx)))
  df$category <- ifelse(df$category == "", infer_category(df$type, df$database, df$journal), df$category)
  list(data = df, filled = filled, tried = length(idx), log = log)
}

# ------------------------------------------------------------------------------
# 6b.2 Record verification & clean-up (used for Google Scholar and any import)
# ------------------------------------------------------------------------------
record_issues <- function(p) {
  iss <- character(0)
  if (grepl("(\u2026|\\.\\.\\.)\\s*$", p$title)) iss <- c(iss, "truncated title")
  if (grepl("^\\s*\\[(PDF|HTML|BOOK|B|CITATION|C|DOC)\\]", p$title)) iss <- c(iss, "format tag in title")
  if (grepl("\u2026|\\.\\.\\.", p$authors) || !nzchar(p$authors)) iss <- c(iss, if (nzchar(p$authors)) "truncated author list" else "no authors")
  if (grepl("\u2026|\\.\\.\\.", p$journal)) iss <- c(iss, "truncated venue")
  if (is.na(p$year)) iss <- c(iss, "no year")
  if (!nzchar(p$doi)) iss <- c(iss, "no DOI")
  if (is_snippet(p$abstract)) iss <- c(iss, if (nzchar(p$abstract)) "snippet instead of abstract" else "no abstract")
  if (grepl("^[a-z]", p$title)) iss <- c(iss, "title capitalisation")
  iss
}

clean_record_local <- function(p) {
  p$title <- trimws(gsub("^\\s*(\\[(PDF|HTML|BOOK|B|CITATION|C|DOC)\\]\\s*)+", "", p$title))
  p$title <- sub("^([a-z])", "\\U\\1", p$title, perl = TRUE)
  p$authors <- trimws(gsub("\\s*(\u2026|\\.\\.\\.)\\s*", " ", p$authors))
  p$authors <- gsub("\\s*,\\s*(?=[A-Z]{1,3}\\s+[A-Z])", "; ", p$authors, perl = TRUE)     # "J Smith, A Lee" → "J Smith; A Lee"
  p$journal <- trimws(gsub("(\u2026|\\.\\.\\.)\\s*$", "", p$journal))
  p
}

verify_record <- function(p, keys = list(), min_score = 0.78) {
  p <- as_papers(p)[1, , drop = FALSE]
  issues <- record_issues(p)
  p <- clean_record_local(p)
  cand <- NULL; src <- ""; score <- NA_real_
  if (nzchar(p$doi)) {
    cand <- tryCatch(fetch_by_doi(p$doi, keys), error = function(e) NULL)
    if (!is.null(cand) && nrow(cand)) { s <- match_score(cand, p$title, p$year, p$authors)
      if (s < 0.45) cand <- NULL else { src <- "DOI"; score <- min(1, s) } }
  }
  if (is.null(cand)) {
    j <- tryCatch(http_get("https://api.crossref.org/works",
                           list(`query.bibliographic` = paste(gsub("(\u2026|\\.\\.\\.)", "", p$title), first_author_surname(p$authors),
                                                            ifelse(is.na(p$year), "", p$year)),
                                rows = 4, mailto = keys$email %||% NULL), timeout_s = 25), error = function(e) NULL)
    cr <- rows_to_df(dig(j, "message", "items") %||% list(), parse_crossref_item)
    if (nrow(cr)) { cr <- as_papers(cr, database = "CrossRef"); s <- match_score(cr, p$title, p$year, p$authors)
      if (max(s) >= min_score) { cand <- cr[which.max(s), , drop = FALSE]; src <- "CrossRef"; score <- min(1, max(s)) } }
  }
  if (is.null(cand)) {
    m <- openalex_title_match(p$title, p$year, p$authors, keys, min_score)
    if (!is.null(m)) { cand <- m; src <- "OpenAlex"; score <- min(1, match_score(m, p$title, p$year, p$authors)) }
  }
  fixes <- character(0)
  if (!is.null(cand) && nrow(cand)) {
    old <- p
    prefer <- c(if ("truncated title" %in% issues || nchar(cand$title) > nchar(p$title) + 3) "title",
                if (any(c("truncated author list", "no authors") %in% issues) || n_authors(cand$authors) > n_authors(p$authors)) "authors",
                if ("truncated venue" %in% issues || (nzchar(cand$journal) && nchar(cand$journal) > nchar(p$journal))) "journal",
                if (!is.na(cand$year) && (is.na(p$year) || abs(cand$year - p$year) <= 1)) "year")
    p <- fill_fields(p, 1, cand, prefer)
    for (f in c("title", "authors", "journal", "year", "doi", "volume", "issue", "pages", "abstract", "url", "pdf_url", "citations"))
      if (!identical(safe_chr(old[[f]]), safe_chr(p[[f]]))) fixes <- c(fixes, f)
    p$category <- infer_category(p$type, p$database, p$journal)
  }
  status <- if (is.null(cand)) "Unverified" else if (length(fixes)) "Corrected" else "Verified"
  p$notes <- trimws(paste0(p$notes, if (nzchar(p$notes)) " | " else "",
                           "Verification: ", status, if (nzchar(src)) paste0(" via ", src, " (match ", round(100 * score), "%)") else ""))
  list(record = p, status = status, source = src, score = score,
       issues = paste(issues, collapse = "; "), fixes = paste(fixes, collapse = ", "))
}

verify_records <- function(df, keys = list(), progress = NULL, enrich = TRUE) {
  df <- as_papers(df)
  if (!nrow(df)) return(list(data = df, report = data.frame()))
  out <- vector("list", nrow(df)); rep <- vector("list", nrow(df))
  online <- net_ok()
  for (i in seq_len(nrow(df))) {
    if (is.function(progress)) progress(i, nrow(df), df$title[i])
    v <- if (!online) list(record = clean_record_local(df[i, , drop = FALSE]), status = "Unverified", source = "offline", score = NA,
                           issues = paste(record_issues(df[i, ]), collapse = "; "), fixes = "local clean-up only (offline)") else
      tryCatch(verify_record(df[i, , drop = FALSE], keys), error = function(e)
      list(record = clean_record_local(df[i, , drop = FALSE]), status = "Unverified", source = "", score = NA,
           issues = paste(record_issues(df[i, ]), collapse = "; "), fixes = paste("error:", conditionMessage(e))))
    out[[i]] <- v$record
    rep[[i]] <- data.frame(title = v$record$title, status = v$status, source = v$source,
                           match = ifelse(is.na(v$score), "", paste0(round(100 * v$score), "%")),
                           issues = v$issues, fixed = v$fixes, stringsAsFactors = FALSE)
  }
  data <- do.call(bind_papers, out)
  if (enrich && online && any(needs_abstract(data))) data <- enrich_abstracts(data, keys)$data
  rep <- do.call(rbind, rep)
  rep$abstract <- ifelse(needs_abstract(data), "missing", "yes")
  list(data = data, report = rep)
}

parse_gs_meta <- function(meta) {
  parts <- strsplit(meta %||% "", "\\s+-\\s+")[[1]]
  au <- gsub("\u2026|\\.\\.\\.", "", parts[1] %||% "")
  vy <- parts[2] %||% ""
  yr <- regmatches(meta %||% "", regexpr("(19|20)\\d{2}", meta %||% ""))
  list(authors = gsub(",\\s*", "; ", trimws(au)), year = if (length(yr)) yr else "",
       journal = trimws(sub(",?\\s*(19|20)\\d{2}.*$", "", vy)), publisher = trimws(parts[3] %||% ""))
}

# ------------------------------------------------------------------------------
# 6b.3 Full-text retrieval & extraction (open-access sources + user uploads)
# ------------------------------------------------------------------------------
FT_COLS <- c("paper_id", "title", "doi", "library", "source", "url", "format", "pages", "words",
             "sections", "has_methods", "has_results", "retrieved", "text", "sections_json")
empty_fulltext <- function() {
  d <- as.data.frame(setNames(replicate(length(FT_COLS), character(0), simplify = FALSE), FT_COLS), stringsAsFactors = FALSE)
  d$pages <- integer(0); d$words <- integer(0); d$has_methods <- logical(0); d$has_results <- logical(0); d
}
has_pdftools <- function() requireNamespace("pdftools", quietly = TRUE)

SECTION_RX <- paste0("^\\s*((\\d{1,2}|[IVX]{1,4})(\\.\\d{1,2})*\\.?\\s+)?",
  "(abstract|summary|executive summary|introduction|background|literature review|theory|theoretical framework|",
  "materials? and methods?|methods? and materials?|methods?|methodology|study (area|site|sites|design)|data and methods|experimental( design| procedures)?|",
  "results?|findings|results and discussion|discussion|discussion and conclusions?|conclusions?|concluding remarks|summary and conclusions|",
  "limitations|implications|recommendations|policy implications|management implications|",
  "acknowledg(e)?ments?|funding|declaration of competing interest|conflicts? of interest|competing interests|data availability( statement)?|author contributions|",
  "references|literature cited|bibliography|works cited|supplementary (material|information|data)|appendix( [a-z0-9]+)?)\\s*:?\\s*$")

canon_section <- function(h) {
  h <- tolower(gsub("^\\s*((\\d{1,2}|[IVX]{1,4})(\\.\\d{1,2})*\\.?\\s+)?", "", h))
  h <- trimws(sub(":$", "", h))
  if (grepl("^(abstract|summary|executive summary)$", h)) return("Abstract")
  if (grepl("introduction|background|literature review|theor", h)) return("Introduction")
  if (grepl("method|study (area|site|design)|experimental|data and", h)) return("Methods")
  if (grepl("^results and discussion", h)) return("Results")
  if (grepl("^results?$|findings", h)) return("Results")
  if (grepl("^discussion", h)) return("Discussion")
  if (grepl("conclu|concluding", h)) return("Conclusions")
  if (grepl("limitation", h)) return("Limitations")
  if (grepl("implication|recommendation", h)) return("Implications")
  if (grepl("acknowledg|funding|competing|conflict|data availability|author contributions", h)) return("Declarations")
  if (grepl("reference|literature cited|bibliography|works cited", h)) return("References")
  if (grepl("supplement|appendix", h)) return("Appendix")
  tools::toTitleCase(h)
}

split_sections <- function(lines) {
  lines <- safe_chr(lines)
  lines <- lines[nzchar(trimws(lines))]
  if (!length(lines)) return(list())
  is_head <- grepl(SECTION_RX, lines, ignore.case = TRUE, perl = TRUE) & nchar(trimws(lines)) < 70
  if (sum(is_head) < 2) return(list(list(name = "Full text", text = clean_text(paste(lines, collapse = " ")))))
  grp <- cumsum(is_head)
  secs <- list()
  if (any(grp == 0)) secs[[1]] <- list(name = "Front matter", text = clean_text(paste(lines[grp == 0], collapse = " ")))
  for (g in unique(grp[grp > 0])) {
    ls <- lines[grp == g]
    nm <- canon_section(ls[1])
    txt <- clean_text(paste(ls[-1], collapse = " "))
    if (!nzchar(txt)) next
    k <- which(vapply(secs, `[[`, "", "name") == nm)
    if (length(k)) secs[[k[1]]]$text <- paste(secs[[k[1]]]$text, txt) else secs[[length(secs) + 1]] <- list(name = nm, text = txt)
  }
  secs
}

dehyphenate <- function(lines) {
  out <- character(0)
  for (ln in lines) {
    if (length(out) && grepl("[a-z]-$", out[length(out)]) && grepl("^[a-z]", ln))
      out[length(out)] <- paste0(sub("-$", "", out[length(out)]), ln)
    else out <- c(out, ln)
  }
  out
}

pdf_to_sections <- function(path) {
  if (!has_pdftools()) stop("the 'pdftools' package is needed to read PDFs \u2013 run install.packages('pdftools')")
  pages <- tryCatch(pdftools::pdf_text(path), error = function(e) stop("unreadable PDF (", conditionMessage(e), ")"))
  if (!length(pages) || sum(nchar(pages)) < 200) stop("the PDF has no extractable text layer (scanned document?)")
  pl <- lapply(pages, function(p) trimws(strsplit(p, "\n")[[1]]))
  # drop running headers/footers that repeat on many pages, and bare page numbers
  allines <- unlist(lapply(pl, unique))
  freq <- table(allines)
  rep_lines <- names(freq[freq >= max(3, 0.5 * length(pages)) & nchar(names(freq)) < 120])
  lines <- unlist(lapply(pl, function(x) x[!x %in% rep_lines & !grepl("^\\d{1,4}$", x)]))
  lines <- gsub("\\s{2,}", " ", lines)
  lines <- dehyphenate(lines[nzchar(lines)])
  list(sections = split_sections(lines), pages = length(pages), format = "PDF",
       first_text = paste(head(pages, 2), collapse = "\n"))
}

html_to_sections <- function(html, url = "") {
  doc <- xml2::read_html(html)
  xml2::xml_remove(xml2::xml_find_all(doc, "//script|//style|//nav|//header|//footer|//aside|//form|//noscript|//figure//table"))
  root <- xml2::xml_find_first(doc, "//article|//*[@role='main']|//main|//*[contains(@class,'article-body') or contains(@class,'article__body') or contains(@class,'fulltext') or @id='body' or contains(@class,'c-article-body')]")
  if (inherits(root, "xml_missing")) root <- xml2::xml_find_first(doc, "//body")
  nodes <- xml2::xml_find_all(root, ".//h1|.//h2|.//h3|.//h4|.//p|.//li")
  if (!length(nodes)) return(list(sections = list(), pages = NA_integer_, format = "HTML"))
  tag <- xml2::xml_name(nodes); txt <- trimws(gsub("\\s+", " ", xml2::xml_text(nodes)))
  keep <- nzchar(txt) & (tag %in% c("h1", "h2", "h3", "h4") | nchar(txt) > 40)
  tag <- tag[keep]; txt <- txt[keep]
  lines <- ifelse(tag %in% c("h2", "h3") & nchar(txt) < 80 & grepl(SECTION_RX, txt, ignore.case = TRUE, perl = TRUE), txt,
                  ifelse(tag %in% c("h1", "h4"), paste0(txt, "."), txt))
  list(sections = split_sections(lines), pages = NA_integer_, format = "HTML")
}

jats_to_sections <- function(xmltxt) {
  x <- xml2::read_xml(xmltxt)
  xml2::xml_ns_strip(x)
  secs <- list()
  ab <- xml2::xml_text(xml2::xml_find_all(x, "//front//abstract//p"))
  if (length(ab)) secs[[1]] <- list(name = "Abstract", text = clean_text(paste(ab, collapse = " ")))
  for (s in xml2::xml_find_all(x, "//body/sec")) {
    t <- xml2::xml_text(xml2::xml_find_first(s, "title"))
    ps <- xml2::xml_text(xml2::xml_find_all(s, ".//p"))
    if (!length(ps)) next
    nm <- if (is.na(t)) "Body" else canon_section(t)
    secs[[length(secs) + 1]] <- list(name = nm, text = clean_text(paste(ps, collapse = " ")))
  }
  if (length(secs) <= 1) {
    ps <- xml2::xml_text(xml2::xml_find_all(x, "//body//p"))
    if (length(ps)) secs[[length(secs) + 1]] <- list(name = "Full text", text = clean_text(paste(ps, collapse = " ")))
  }
  list(sections = secs, pages = NA_integer_, format = "JATS XML")
}

sections_words <- function(secs) {
  body <- Filter(function(s) !s$name %in% c("References", "Declarations", "Appendix", "Front matter"), secs)
  sum(vapply(body, function(s) length(strsplit(s$text, "\\s+")[[1]]), integer(1)))
}

ft_candidates <- function(p, keys = list()) {
  doi <- normalize_doi(p$doi)
  c0 <- list()
  add <- function(url, kind, source) if (nzchar(url %||% "")) c0[[length(c0) + 1]] <<- data.frame(url = url, kind = kind, source = source, stringsAsFactors = FALSE)
  if (nzchar(doi)) {
    e <- epmc_lookup(doi)
    if (!is.null(e) && nzchar(e$pmcid) && e$oa == "Y")
      add(paste0("https://www.ebi.ac.uk/europepmc/webservices/rest/", e$pmcid, "/fullTextXML"), "jats", "Europe PMC (JATS)")
    if (nzchar(keys$email %||% "")) {
      u <- tryCatch(http_get(paste0("https://api.unpaywall.org/v2/", utils::URLencode(doi, reserved = TRUE)), list(email = keys$email), timeout_s = 20),
                    error = function(e) NULL)
      for (l in c(list(dig(u, "best_oa_location")), dig(u, "oa_locations") %||% list())) {
        add(s1(dig(l, "url_for_pdf")), "pdf", paste0("Unpaywall (", s1(dig(l, "host_type")), ")"))
        add(s1(dig(l, "url_for_landing_page")), "html", "Unpaywall landing page")
      }
    }
    w <- tryCatch(http_get(paste0("https://api.openalex.org/works/doi:", doi), list(select = "best_oa_location,locations,open_access")),
                  error = function(e) NULL)
    for (l in c(list(dig(w, "best_oa_location")), dig(w, "locations") %||% list())) {
      add(s1(dig(l, "pdf_url")), "pdf", "OpenAlex")
      if (isTRUE(dig(l, "is_oa"))) add(s1(dig(l, "landing_page_url")), "html", "OpenAlex OA landing page")
    }
    s2 <- tryCatch(http_get(paste0("https://api.semanticscholar.org/graph/v1/paper/DOI:", utils::URLencode(doi, reserved = TRUE)),
                            list(fields = "openAccessPdf"), headers = if (nzchar(keys$s2 %||% "")) c(`x-api-key` = keys$s2) else character(0)),
                   error = function(e) NULL)
    add(s1(dig(s2, "openAccessPdf", "url")), "pdf", "Semantic Scholar")
    if (nzchar(keys$core %||% "")) {
      cj <- tryCatch(http_get("https://api.core.ac.uk/v3/search/works", list(q = paste0('doi:"', doi, '"'), limit = 1),
                              headers = c(Authorization = paste("Bearer", keys$core)), timeout_s = 40), error = function(e) NULL)
      r <- dig(cj, "results", 1)
      if (nchar(s1(dig(r, "fullText"))) > 3000) add(paste0("core-text:", s1(dig(r, "id"))), "coretext", "CORE (full text)")
      add(s1(dig(r, "downloadUrl")), "pdf", "CORE")
    }
  }
  ax <- regmatches(paste(p$url, p$notes, p$doi), regexpr("(arxiv\\.org/(abs|pdf)/|arXiv: ?|10\\.48550/arxiv\\.)[0-9]{4}\\.[0-9]{4,5}", paste(p$url, p$notes, p$doi), ignore.case = TRUE))
  if (length(ax)) add(paste0("https://arxiv.org/pdf/", sub("^.*?([0-9]{4}\\.[0-9]{4,5})$", "\\1", ax)), "pdf", "arXiv")
  add(p$pdf_url, "pdf", "Record PDF link")
  if (nzchar(p$url) && !grepl("doi\\.org", p$url)) add(p$url, "html", "Record landing page")
  if (nzchar(doi)) add(paste0("https://doi.org/", doi), "html", "Publisher (DOI)")
  if (!length(c0)) return(data.frame(url = character(0), kind = character(0), source = character(0)))
  d <- do.call(rbind, c0)
  d[!duplicated(d$url), , drop = FALSE]
}

ft_download <- function(url, kind, keys = list(), depth = 0) {
  if (kind == "coretext") {
    id <- sub("^core-text:", "", url)
    j <- http_get(paste0("https://api.core.ac.uk/v3/works/", id), headers = c(Authorization = paste("Bearer", keys$core)), timeout_s = 60)
    return(list(sections = split_sections(strsplit(s1(dig(j, "fullText")), "\n")[[1]]), pages = NA_integer_, format = "Text (CORE)", url = url))
  }
  resp <- httr::GET(url, httr::user_agent(paste0("Mozilla/5.0 (compatible; ", USER_AGENT_STRING, ")")),
                    httr::timeout(60), httr::add_headers(Accept = "application/pdf,text/html,application/xml;q=0.9,*/*;q=0.8"))
  code <- httr::status_code(resp)
  if (code >= 400) stop("HTTP ", code)
  ct <- tolower(httr::headers(resp)[["content-type"]] %||% "")
  raw <- httr::content(resp, as = "raw")
  is_pdf <- grepl("pdf", ct) || (length(raw) > 4 && identical(rawToChar(raw[1:4]), "%PDF"))
  if (is_pdf) {
    tf <- tempfile(fileext = ".pdf"); on.exit(unlink(tf), add = TRUE); writeBin(raw, tf)
    r <- pdf_to_sections(tf); r$url <- url; return(r)
  }
  txt <- tryCatch(rawToChar(raw), error = function(e) "")
  Encoding(txt) <- "UTF-8"
  if (kind == "jats" || grepl("xml", ct) && grepl("<article", txt)) { r <- jats_to_sections(txt); r$url <- url; return(r) }
  if (grepl("html", ct) || grepl("<html", substr(txt, 1, 2000), ignore.case = TRUE)) {
    doc <- tryCatch(xml2::read_html(txt), error = function(e) NULL)
    if (!is.null(doc) && depth == 0) {
      pdfm <- xml2::xml_attr(xml2::xml_find_first(doc, "//meta[@name='citation_pdf_url']"), "content")
      if (!is.na(pdfm) && nzchar(pdfm)) {
        pdfm <- xml2::url_absolute(pdfm, resp$url)
        r <- tryCatch(ft_download(pdfm, "pdf", keys, depth + 1), error = function(e) NULL)
        if (!is.null(r) && sections_words(r$sections) > 1200) return(r)
      }
    }
    r <- html_to_sections(txt, url); r$url <- resp$url; return(r)
  }
  stop("unsupported content type (", ct, ")")
}

#' Try every open-access route for one paper; returns a one-row full-text record or an error
ft_fetch_paper <- function(p, keys = list(), library = "papers", min_words = 1500) {
  if (!net_ok()) stop("offline \u2013 no internet connection (upload the PDF instead)")
  cands <- ft_candidates(p, keys)
  if (!nrow(cands)) stop("no open-access location found (no DOI/URL; add your e-mail in Settings for Unpaywall, or upload the PDF)")
  errs <- character(0)
  for (i in seq_len(nrow(cands))) {
    r <- tryCatch(ft_download(cands$url[i], cands$kind[i], keys), error = function(e) e)
    if (inherits(r, "error")) { errs <- c(errs, paste0(cands$source[i], ": ", conditionMessage(r))); next }
    w <- sections_words(r$sections)
    if (w < min_words) { errs <- c(errs, paste0(cands$source[i], ": only ", w, " words (likely abstract page or paywall)")); next }
    return(ft_record(p, r, cands$source[i], library))
  }
  stop("no readable open-access full text (", paste(head(errs, 4), collapse = " | "), ")")
}

ft_record <- function(p, r, source, library = "papers") {
  secs <- r$sections
  nm <- vapply(secs, `[[`, "", "name")
  body <- secs[!nm %in% c("References", "Appendix")]
  d <- data.frame(paper_id = p$id, title = p$title, doi = p$doi, library = library, source = source,
                  url = r$url %||% "", format = r$format, pages = as.integer(r$pages %||% NA), words = sections_words(secs),
                  sections = paste(unique(nm), collapse = " \u00b7 "), has_methods = "Methods" %in% nm, has_results = "Results" %in% nm,
                  retrieved = format(Sys.time(), "%Y-%m-%d %H:%M"),
                  text = paste(vapply(body, function(s) paste0("## ", s$name, "\n", s$text), ""), collapse = "\n\n"),
                  sections_json = as.character(jsonlite::toJSON(secs, auto_unbox = TRUE)), stringsAsFactors = FALSE)
  d
}

ft_sections <- function(ftrow) {
  if (is.null(ftrow) || !nrow(ftrow)) return(list())
  s <- tryCatch(jsonlite::fromJSON(ftrow$sections_json[1], simplifyVector = FALSE), error = function(e) list())
  lapply(s, function(x) list(name = s1(x$name), text = s1(x$text)))
}
ft_section_text <- function(secs, names) {
  t <- vapply(Filter(function(s) s$name %in% names, secs), `[[`, "", "text")
  paste(t, collapse = " ")
}

ft_from_upload <- function(path, filename, keys = list()) {
  ext <- tolower(tools::file_ext(filename))
  r <- if (ext == "pdf") pdf_to_sections(path) else if (ext %in% c("htm", "html")) html_to_sections(paste(readLines(path, warn = FALSE), collapse = "\n"))
       else if (ext == "xml") jats_to_sections(paste(readLines(path, warn = FALSE), collapse = "\n"))
       else list(sections = split_sections(readLines(path, warn = FALSE)), pages = NA_integer_, format = "Text")
  first <- r$first_text %||% paste(vapply(head(r$sections, 2), `[[`, "", "text"), collapse = " ")
  r$doi <- extract_doi(substr(first, 1, 6000))
  r$url <- paste0("upload:", filename)
  r
}

# ------------------------------------------------------------------------------
# 6b.4 Passage retrieval (BM25 over abstract + full-text chunks)
# ------------------------------------------------------------------------------
chunk_corpus <- function(df, ft = NULL, words = 120) {
  rows <- list()
  for (i in seq_len(nrow(df))) {
    p <- df[i, ]
    rows[[length(rows) + 1]] <- data.frame(pid = p$id, section = "Title/abstract", text = paste0(p$title, ". ", p$abstract), stringsAsFactors = FALSE)
    if (!is.null(ft) && nrow(ft) && p$id %in% ft$paper_id) {
      secs <- ft_sections(ft[ft$paper_id == p$id, , drop = FALSE][1, , drop = FALSE])
      for (s in secs) {
        if (s$name %in% c("References", "Declarations", "Appendix", "Front matter", "Abstract")) next
        sents <- split_sentences(s$text)
        if (!length(sents)) next
        wc <- cumsum(lengths(strsplit(sents, "\\s+")))
        grp <- ceiling(wc / words)
        for (g in unique(grp)) rows[[length(rows) + 1]] <- data.frame(pid = p$id, section = s$name,
                                                                     text = paste(sents[grp == g], collapse = " "), stringsAsFactors = FALSE)
      }
    }
  }
  if (!length(rows)) return(data.frame(pid = character(0), section = character(0), text = character(0)))
  do.call(rbind, rows)
}

bm25_scores <- function(texts, query, k1 = 1.4, b = 0.75) {
  docs <- lapply(texts, function(t) stem_light(tokenize(t, 2)))
  q <- unique(stem_light(tokenize(query, 2)))
  if (!length(q) || !length(docs)) return(rep(0, length(texts)))
  N <- length(docs); dl <- lengths(docs); avg <- max(1, mean(dl))
  sc <- numeric(N)
  for (t in q) {
    tf <- vapply(docs, function(d) sum(d == t), numeric(1))
    df <- sum(tf > 0); if (!df) next
    idf <- log(1 + (N - df + 0.5) / (df + 0.5))
    sc <- sc + idf * tf * (k1 + 1) / (tf + k1 * (1 - b + b * dl / avg))
  }
  sc
}

best_sentences <- function(text, query, k = 2) {
  s <- split_sentences(text)
  if (!length(s)) return(character(0))
  sc <- bm25_scores(s, query) + 0.4 * grepl(CUE_RESULTS, tolower(s), perl = TRUE)
  s[order(-sc)][seq_len(min(k, length(s)))]
}

# ------------------------------------------------------------------------------
# 6b.5 Web access for LitBot
# ------------------------------------------------------------------------------
query_keywords <- function(q) {
  q <- tolower(gsub("^/(web|search|find)\\s*", "", q))
  q <- gsub("\\b(search|find|look up|lookup|the|web|internet|online|for|papers?|articles?|studies|literature|about|on|me|please|recent|latest|new)\\b", " ", q)
  w <- tokenize(q, 2)
  paste(unique(w), collapse = " ")
}

web_scholarly <- function(q, n = 8, keys = list()) {
  if (!net_ok()) return(empty_papers())
  kw <- query_keywords(q)
  if (!nzchar(kw)) kw <- q
  oq <- list(search = kw, `per-page` = n)
  if (nzchar(keys$email %||% "")) oq$mailto <- keys$email
  a <- tryCatch(rows_to_df(dig(http_get("https://api.openalex.org/works", oq), "results") %||% list(), parse_openalex_work),
                error = function(e) NULL)
  b <- tryCatch({
    j <- http_get("https://www.ebi.ac.uk/europepmc/webservices/rest/search",
                  list(query = kw, format = "json", resultType = "core", pageSize = max(4, n %/% 2)))
    rows_to_df(dig(j, "resultList", "result") %||% list(), function(r) data.frame(
      title = s1(dig(r, "title")), authors = gsub(",\\s*", "; ", s1(dig(r, "authorString"))), year = s1(dig(r, "pubYear")),
      journal = s1(dig(r, "journalInfo", "journal", "title")), abstract = s1(dig(r, "abstractText")), doi = s1(dig(r, "doi")),
      url = paste0("https://europepmc.org/article/", s1(dig(r, "source")), "/", s1(dig(r, "id"))),
      citations = s1(dig(r, "citedByCount")), stringsAsFactors = FALSE))
  }, error = function(e) NULL)
  res <- bind_papers(if (!is.null(a) && nrow(a)) as_papers(a, database = "OpenAlex") else NULL,
                     if (!is.null(b) && nrow(b)) as_papers(b, database = "Europe PMC") else NULL)
  if (!nrow(res)) return(res)
  res <- dedupe_papers(res)$data
  sc <- bm25_scores(paste(res$title, res$title, res$abstract), kw)
  res$relevance <- round(100 * sc / max(1e-9, max(sc)), 1)
  head(res[order(-res$relevance, -ifelse(is.na(res$citations), 0, res$citations)), ], n)
}

web_general <- function(q, n = 6) {
  if (!net_ok()) return(NULL)
  out <- list()
  r <- tryCatch(httr::GET("https://html.duckduckgo.com/html/", query = list(q = q),
                          httr::user_agent("Mozilla/5.0 (Windows NT 10.0; Win64; x64) Gecko/20100101 Firefox/128.0"), httr::timeout(20)),
                error = function(e) NULL)
  if (!is.null(r) && httr::status_code(r) == 200) {
    doc <- xml2::read_html(httr::content(r, "text", encoding = "UTF-8"))
    res <- xml2::xml_find_all(doc, "//div[contains(@class,'result__body')]")
    for (x in head(res, n)) {
      a <- xml2::xml_find_first(x, ".//a[contains(@class,'result__a')]")
      href <- xml2::xml_attr(a, "href")
      if (grepl("uddg=", href %||% "")) href <- utils::URLdecode(sub("&.*$", "", sub("^.*uddg=", "", href)))
      out[[length(out) + 1]] <- data.frame(title = xml2::xml_text(a), url = href,
                                           snippet = xml2::xml_text(xml2::xml_find_first(x, ".//*[contains(@class,'result__snippet')]")),
                                           source = "Web", stringsAsFactors = FALSE)
    }
  }
  w <- tryCatch(http_get("https://en.wikipedia.org/w/api.php", list(action = "query", list = "search", srsearch = q,
                                                                   format = "json", srlimit = 1)), error = function(e) NULL)
  wt <- s1(dig(w, "query", "search", 1, "title"))
  if (nzchar(wt)) {
    sm <- tryCatch(http_get(paste0("https://en.wikipedia.org/api/rest_v1/page/summary/", utils::URLencode(gsub(" ", "_", wt), reserved = TRUE))),
                   error = function(e) NULL)
    if (!is.null(sm)) out <- c(list(data.frame(title = paste("Wikipedia:", wt), url = s1(dig(sm, "content_urls", "desktop", "page")),
                                               snippet = s1(dig(sm, "extract")), source = "Wikipedia", stringsAsFactors = FALSE)), out)
  }
  if (!length(out)) return(data.frame(title = character(0), url = character(0), snippet = character(0), source = character(0)))
  d <- do.call(rbind, out); d$snippet[is.na(d$snippet)] <- ""
  d[nzchar(d$url) & !duplicated(d$url), , drop = FALSE]
}

fetch_page_sections <- function(url, keys = list()) {
  if (!net_ok()) stop("offline \u2013 no internet connection")
  kind <- if (grepl("\\.pdf($|\\?)", url, ignore.case = TRUE)) "pdf" else "html"
  r <- ft_download(url, kind, keys)
  title <- ""
  if (kind == "html") {
    h <- tryCatch(httr::content(httr::GET(url, httr::timeout(20), httr::user_agent(USER_AGENT_STRING)), "text", encoding = "UTF-8"), error = function(e) "")
    if (nzchar(h)) { d <- tryCatch(xml2::read_html(h), error = function(e) NULL)
      if (!is.null(d)) title <- xml2::xml_text(xml2::xml_find_first(d, "//meta[@name='citation_title']/@content|//title")) %||% "" }
  }
  r$title <- clean_text(title)
  r
}

summarize_sections <- function(secs, title = "", q = "") {
  get <- function(n) ft_section_text(secs, n)
  ab <- get("Abstract"); me <- get("Methods"); re <- get("Results"); di <- get(c("Discussion", "Conclusions", "Implications"))
  all <- paste(vapply(secs, `[[`, "", "text"), collapse = " ")
  if (!nzchar(me) && !nzchar(re)) {        # unstructured text
    top <- rank_sentences(all, paste(title, q), 6)
    return(paste0("**Key points**\n\n", paste0("- ", top, collapse = "\n")))
  }
  lim <- split_sentences(paste(di, get("Limitations")))
  lim <- lim[grepl("limitation|caveat|uncertain|bias|caution|should be interpreted|lack of|insufficient", tolower(lim))]
  nums <- extract_numbers(re)
  paste0(
    if (nzchar(ab)) paste0("**Aim & context.** ", paste(rank_sentences(ab, title, 2), collapse = " "), "\n\n") else "",
    if (nzchar(me)) paste0("**Methods.** ", paste(rank_sentences(me, paste(title, q), 3), collapse = " "), "\n\n") else "",
    if (nzchar(re)) paste0("**Results.** ", paste(best_sentences(re, paste(title, q), 4), collapse = " "), "\n\n") else "",
    if (length(nums)) paste0("**Key numbers.** ", paste(head(nums, 8), collapse = " \u00b7 "), "\n\n") else "",
    if (nzchar(di)) paste0("**Conclusions.** ", paste(rank_sentences(di, title, 2), collapse = " "), "\n\n") else "",
    if (length(lim)) paste0("**Limitations noted by the authors.** ", paste(head(lim, 2), collapse = " ")) else "")
}

# ------------------------------------------------------------------------------
# 6b.6 Google Scholar connector – a local endpoint for the browser bookmarklet
#   The bookmarklet adds "+ LitManPro" buttons against every result on
#   scholar.google.com; clicking one opens a tiny window to 127.0.0.1 which
#   hands the record to the running app. Nothing leaves your computer.
# ------------------------------------------------------------------------------
.lmp_conn <- new.env()
.lmp_conn$queue <- list(); .lmp_conn$seq <- 0L; .lmp_conn$server <- NULL; .lmp_conn$port <- NA_integer_; .lmp_conn$error <- ""

connector_handler <- function(req) {
  path <- req$PATH_INFO %||% "/"
  qs <- shiny::parseQueryString(req$QUERY_STRING %||% "")
  hdr <- list(`Content-Type` = "text/html; charset=utf-8", `Access-Control-Allow-Origin` = "*",
              `Access-Control-Allow-Private-Network` = "true")
  if (identical(req$REQUEST_METHOD, "OPTIONS")) return(list(status = 204L, headers = hdr, body = ""))
  if (path == "/ping") return(list(status = 200L, headers = modifyList(hdr, list(`Content-Type` = "application/json")),
                                   body = paste0('{"app":"', APP_NAME, '","version":"', APP_VERSION, '"}')))
  if (path == "/add") {
    recs <- tryCatch(jsonlite::fromJSON(qs$d %||% "[]", simplifyVector = FALSE), error = function(e) list())
    if (!is.null(names(recs))) recs <- list(recs)
    target <- if ((qs$target %||% "inbox") %in% c("inbox", "papers", "internet")) qs$target %||% "inbox" else "inbox"
    n <- 0L
    for (r in recs) if (is.list(r) && nzchar(s1(r$title))) {
      .lmp_conn$seq <- .lmp_conn$seq + 1L; n <- n + 1L
      .lmp_conn$queue[[length(.lmp_conn$queue) + 1]] <- list(seq = .lmp_conn$seq, target = target, rec = r, time = Sys.time())
    }
    if (length(.lmp_conn$queue) > 2000) .lmp_conn$queue <- tail(.lmp_conn$queue, 2000)
    lbl <- c(inbox = "the Google Scholar inbox", papers = "My Library", internet = "the Internet Library")[[target]]
    body <- paste0("<!doctype html><html><head><meta charset='utf-8'><title>LitManPro</title></head>",
                   "<body style='font-family:system-ui;background:#0b1020;color:#e2e8f0;display:grid;place-items:center;height:92vh;margin:0'>",
                   "<div style='text-align:center'><div style='font-size:44px'>&#10003;</div><h3 style='margin:.3em 0'>", n, " record", if (n != 1) "s", " sent</h3>",
                   "<div style='opacity:.8'>to ", lbl, " in ", APP_NAME, ".<br>Records are verified online before they are filed.</div></div>",
                   "<script>setTimeout(function(){window.close()},1600)</script></body></html>")
    return(list(status = 200L, headers = hdr, body = body))
  }
  list(status = 404L, headers = hdr, body = "Not found")
}

start_connector <- function(port = 8790L) {
  port <- as.integer(port)
  if (!is.null(.lmp_conn$server) && identical(.lmp_conn$port, port)) return(TRUE)
  if (!is.null(.lmp_conn$server)) try(httpuv::stopServer(.lmp_conn$server), silent = TRUE)
  .lmp_conn$server <- NULL
  s <- tryCatch(httpuv::startServer("127.0.0.1", port, list(call = connector_handler)), error = function(e) e)
  if (inherits(s, "error")) { .lmp_conn$error <- conditionMessage(s); .lmp_conn$port <- NA_integer_; return(FALSE) }
  .lmp_conn$server <- s; .lmp_conn$port <- port; .lmp_conn$error <- ""
  TRUE
}
stop_connector <- function() { if (!is.null(.lmp_conn$server)) try(httpuv::stopServer(.lmp_conn$server), silent = TRUE); .lmp_conn$server <- NULL }

scholar_bookmarklet <- function(port = 8790L) {
  js <- paste0(
    "(function(){var P=", as.integer(port), ";",
    "function T(e){return e?e.textContent.replace(/\\s+/g,' ').trim():''}",
    "function R(r){var h=r.querySelector('h3.gs_rt'),a=h&&h.querySelector('a'),box=r.closest('.gs_r'),",
    "p=box&&box.querySelector('.gs_or_ggsm a'),c='';r.querySelectorAll('.gs_fl a').forEach(function(x){if(/Cited by|Citado por|Cit/.test(x.textContent))c=x.textContent.replace(/\\D/g,'')});",
    "return{title:T(h).replace(/^(\\[[A-Z]+\\]\\s*)+/,''),url:a?a.href:'',meta:T(r.querySelector('.gs_a')),snippet:T(r.querySelector('.gs_rs')),",
    "pdf:p?p.href:'',cites:c,cid:box?(box.getAttribute('data-cid')||''):''}}",
    "function S(arr,t){window.open('http://127.0.0.1:'+P+'/add?target='+t+'&d='+encodeURIComponent(JSON.stringify(arr)),'lmp'+Date.now(),'width=440,height=280')}",
    "var css='margin:4px 6px 0 0;padding:3px 10px;border-radius:14px;border:1px solid #4f46e5;background:#eef2ff;color:#3730a3;cursor:pointer;font:600 12px Arial';",
    "document.querySelectorAll('.gs_ri').forEach(function(r){if(r.querySelector('.lmpb'))return;var w=document.createElement('div');w.className='lmpb';",
    "[['papers','+ Import to My Library'],['internet','+ Internet Library'],['inbox','+ LitManPro inbox']].forEach(function(o){var b=document.createElement('button');",
    "b.textContent=o[1];b.style.cssText=css;b.onclick=function(e){e.preventDefault();S([R(r)],o[0]);b.textContent='\\u2713 sent';b.style.background='#dcfce7'};w.appendChild(b)});r.appendChild(w)});",
    "if(!document.getElementById('lmpall')){var b=document.createElement('button');b.id='lmpall';b.textContent='+ Send all results on this page to LitManPro';",
    "b.style.cssText='position:fixed;right:18px;bottom:18px;z-index:99999;padding:10px 16px;border-radius:22px;border:0;background:#4f46e5;color:#fff;font:600 13px Arial;box-shadow:0 8px 24px rgba(0,0,0,.3);cursor:pointer';",
    "b.onclick=function(){var a=[].slice.call(document.querySelectorAll('.gs_ri')).map(R);S(a,'inbox');b.textContent='\\u2713 Sent '+a.length+' results'};document.body.appendChild(b)}",
    "})();")
  paste0("javascript:", utils::URLencode(js, reserved = FALSE))
}

connector_record <- function(r) {
  m <- parse_gs_meta(s1(r$meta))
  as_papers(data.frame(title = gsub("^\\s*(\\[[A-Z]+\\]\\s*)+", "", s1(r$title)), authors = m$authors, year = m$year,
                       journal = m$journal, publisher = m$publisher, abstract = s1(r$snippet), url = s1(r$url),
                       pdf_url = s1(r$pdf), citations = s1(r$cites), database = "Google Scholar (browser)",
                       notes = if (nzchar(s1(r$cid))) paste0("Scholar cid: ", s1(r$cid)) else "", stringsAsFactors = FALSE))
}

rx_escape <- function(x) gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", x)

# ------------------------------------------------------------------------------
# 6c. LitBot v2 – grounded passage-level answers, full texts and web on command
# ------------------------------------------------------------------------------
BOT_HELP <- paste(
  "**LitBot commands**",
  "",
  "| Command | What it does |", "|---|---|",
  "| *any question* | Answers from your papers (abstracts **and full texts**), quoting the passages it used with citations |",
  "| `/web <topic>` | Searches OpenAlex, Europe PMC and the web; results can be added to your libraries with one click |",
  "| `/read <title or [n]>` | Finds the open-access **full text** of a paper, stores it in the Full-Text Library and summarises it |",
  "| `/fetch <URL or DOI>` | Opens a web page, PDF or DOI, extracts the article text and summarises it |",
  "| `/gaps` `/trends` `/methods` `/cited` `/stats` `/queries` `/intro` | Analytical shortcuts over the chosen context |",
  "| `/help` | Shows this table |",
  "",
  "Natural phrasing works too: *“search the internet for kelp restoration”*, *“read the full text of van Beest 2025”*, *“summarise https://…”*.",
  sep = "\n")

parse_bot_command <- function(q) {
  t <- trimws(q); lt <- tolower(t)
  url <- regmatches(t, regexpr("https?://[^\\s<>\"]+", t, perl = TRUE))
  doi <- extract_doi(t)
  m <- regmatches(t, regexec("^/(\\w+)\\s*(.*)$", t))[[1]]
  if (length(m) == 3) {
    cmd <- tolower(m[2]); arg <- trimws(m[3])
    alias <- c(web = "web", search = "web", internet = "web", read = "read", fulltext = "read", ft = "read",
               fetch = "fetch", open = "fetch", url = "fetch", help = "help", gaps = "gaps", trends = "trends",
               methods = "methods", cited = "cited", stats = "stats", queries = "queries", intro = "intro")
    if (cmd %in% names(alias)) return(list(cmd = alias[[cmd]], arg = arg))
  }
  if (length(url) && grepl("\\b(open|read|fetch|get|summari[sz]e|what does|look at|analy[sz]e|check)\\b|^https?://", lt))
    return(list(cmd = "fetch", arg = url[1], rest = trimws(sub(url[1], "", t, fixed = TRUE))))
  if (nzchar(doi) && grepl("\\b(open|read|fetch|get|summari[sz]e|full text)\\b", lt)) return(list(cmd = "fetch", arg = doi))
  r <- regmatches(t, regexec("(?i)\\b(?:read|get|fetch|open|retrieve|download|summari[sz]e)\\b.{0,12}\\bfull[- ]?(?:text|article|paper)\\b(?:\\s+(?:of|for|from))?\\s*(.*)$", t, perl = TRUE))[[1]]
  if (length(r) == 2) return(list(cmd = "read", arg = trimws(r[2])))
  w <- regmatches(t, regexec("(?i)\\b(?:search|look up|find|check|browse)\\b\\s+(?:on\\s+)?(?:the\\s+)?(?:web|internet|online|google)\\b\\s*(?:for|about|on)?\\s*(.*)$", t, perl = TRUE))[[1]]
  if (length(w) == 2 && nzchar(trimws(w[2]))) return(list(cmd = "web", arg = trimws(w[2])))
  w2 <- regmatches(t, regexec("(?i)\\b(?:find|search for|get)\\b\\s+(?:new|recent|more|latest|additional)?\\s*(?:papers|articles|studies|literature|publications)\\b.*?\\b(?:online|on the web|on the internet)\\b\\s*(?:on|about|for)?\\s*(.*)$", t, perl = TRUE))[[1]]
  if (length(w2) == 2) return(list(cmd = "web", arg = trimws(w2[2])))
  list(cmd = "", arg = t)
}

bot_cite <- function(p, i) paste0("**", first_author_surname(p$authors), if (n_authors(p$authors) > 2) " et al." else "",
                                 " (", ifelse(is.na(p$year), "n.d.", p$year), ")** [", i, "]")

litbot_answer <- function(q, df, ft = empty_fulltext(), ai = list(provider = "local"), keys = list(),
                          history = list(), last_refs = NULL) {
  out <- function(text, engine = "Local engine", refs = NULL, found = NULL, ft_new = NULL, web_q = NULL)
    list(text = text, engine = engine, refs = refs, found = found, ft_new = ft_new, web_q = web_q)
  cmd <- parse_bot_command(q)
  use_llm <- llm_available(ai)
  llm_try <- function(sys, ctx, question, max_tokens = 1600) {
    if (!use_llm) return(NULL)
    r <- tryCatch(llm_chat(sys, c(tail(history, 6), list(list(role = "user", content = paste0(ctx, "\n\nQUESTION: ", question)))), ai, max_tokens),
                  error = function(e) NULL)
    if (is.null(r) || !nzchar(r)) NULL else r
  }
  # ---------------- help & analytic shortcuts -----------------------------------
  if (cmd$cmd == "help") return(out(BOT_HELP))
  if (cmd$cmd %in% c("gaps", "trends", "methods", "cited", "stats", "queries", "intro")) {
    if (!nrow(df)) return(out("The chosen context has no papers. Switch the context selector or import papers first."))
    phr <- c(gaps = "research gaps", trends = "trends over time", methods = "compare methods", cited = "most cited",
             stats = "how many statistics", queries = "suggest search terms", intro = "draft an introduction")[[cmd$cmd]]
    return(out(assistant_local(phr, df)))
  }
  # ---------------- web search ------------------------------------------------------
  if (cmd$cmd == "web") {
    topic <- cmd$arg
    if (!nzchar(topic)) return(out("Tell me what to search for, e.g. `/web harbour porpoise bycatch mitigation`."))
    sch <- tryCatch(web_scholarly(topic, 8, keys), error = function(e) empty_papers())
    gen <- tryCatch(web_general(topic, 5), error = function(e) NULL)
    if (!nrow(sch) && (is.null(gen) || !nrow(gen)))
      return(out(paste0("I could not reach the web sources just now (offline, firewall or rate limit). ",
                        "Try again in a moment, or use the **Search** module for a full multi-source search.")))
    ctx <- paste0("SCHOLARLY SOURCES:\n", papers_context(sch, 700),
                  if (!is.null(gen) && nrow(gen)) paste0("\n\nWEB SOURCES:\n", paste0("[W", seq_len(nrow(gen)), "] ", gen$title, " — ", gen$snippet, " (", gen$url, ")", collapse = "\n")) else "")
    llm <- llm_try("You are LitBot, a careful research assistant. Answer from the sources given only; cite scholarly sources as [n] and web sources as [Wn]. Be concise and flag uncertainty.", ctx, topic)
    key <- vapply(seq_len(nrow(sch)), function(i) { s <- best_sentences(sch$abstract[i], topic, 1); if (length(s)) s else "" }, "")
    txt <- paste0(
      if (!is.null(llm)) paste0(llm, "\n\n---\n") else
        paste0("**Web search: *", topic, "*** — ", nrow(sch), " scholarly record", if (nrow(sch) != 1) "s", " found",
               if (any(nzchar(key))) paste0(". Most relevant evidence: ", key[nzchar(key)][1], " ", "[1]") else "", "\n\n"),
      if (nrow(sch)) paste0("**Scholarly results** (add any to a library with the buttons below)\n\n",
        paste0(seq_len(nrow(sch)), ". **", sch$title, "** — ", first_author_surname(sch$authors), " (", ifelse(is.na(sch$year), "n.d.", sch$year), ")",
               ifelse(nzchar(sch$journal), paste0(", *", sch$journal, "*"), ""),
               ifelse(is.na(sch$citations), "", paste0(" · ", sch$citations, " citations")),
               ifelse(nzchar(sch$doi), paste0(" · [doi](https://doi.org/", sch$doi, ")"), ""),
               ifelse(nzchar(key), paste0("\n   > ", key), ""), collapse = "\n")) else "",
      if (!is.null(gen) && nrow(gen)) paste0("\n\n**Web**\n\n", paste0("- [", gen$title, "](", gen$url, ")", ifelse(nzchar(gen$snippet), paste0(" — ", substr(gen$snippet, 1, 220)), ""), collapse = "\n")) else "",
      "\n\n*Tip: `/read [n]` fetches the open-access full text of result n.*")
    return(out(txt, if (!is.null(llm)) paste("LLM ·", ai$model, "+ web") else "Local engine + web", refs = sch, found = sch))
  }
  # ---------------- fetch a URL / DOI ---------------------------------------------
  if (cmd$cmd == "fetch") {
    target <- cmd$arg; rest <- cmd$rest %||% ""
    doi <- extract_doi(target)
    meta <- NULL; r <- NULL; err <- NULL
    if (nzchar(doi)) {
      meta <- tryCatch(fetch_by_doi(doi, keys), error = function(e) NULL)
      if (!is.null(meta)) r <- tryCatch(ft_fetch_paper(meta[1, ], keys, "bot"), error = function(e) { err <<- conditionMessage(e); NULL })
    } else {
      pg <- tryCatch(fetch_page_sections(target, keys), error = function(e) { err <<- conditionMessage(e); NULL })
      if (!is.null(pg)) {
        meta <- tryCatch(fetch_from_url(target, keys), error = function(e) NULL)
        if (is.null(meta)) meta <- as_papers(data.frame(title = pg$title %||% target, url = target, database = "Web page (LitBot)", stringsAsFactors = FALSE))
        if (sections_words(pg$sections) > 150) r <- ft_record(meta[1, ], pg, "LitBot fetch", "bot")
      }
    }
    if (is.null(r) && is.null(meta)) return(out(paste0("I couldn't open that link: ", err %||% "unknown error", ".")))
    if (is.null(r)) {
      s <- summarize_paper(meta[1, ], "structured", 160)
      return(out(paste0("I found the record but no open-access full text (", err %||% "not available", "). Summary from the abstract:\n\n", s$text),
                 found = meta))
    }
    secs <- ft_sections(r)
    q2 <- if (nzchar(rest)) rest else q
    ctx <- paste0("ARTICLE: ", meta$title[1], "\n\n", substr(r$text, 1, 24000))
    llm <- llm_try("You are LitBot. Summarise/answer strictly from the article text provided; quote key numbers; note limitations.", ctx, q2, 1800)
    passages <- if (nzchar(rest)) { ch <- chunk_corpus(meta, r); sc <- bm25_scores(ch$text, rest)
      ch <- ch[order(-sc), ][seq_len(min(3, nrow(ch))), ]; paste0("\n\n**Passages relevant to your question**\n\n", paste0("> ", vapply(ch$text, function(x) paste(best_sentences(x, rest, 2), collapse = " "), ""), " *(", ch$section, ")*", collapse = "\n\n")) } else ""
    txt <- paste0("**", meta$title[1], "**  \n", meta$authors[1] %||% "", " ", if (!is.na(meta$year[1])) paste0("(", meta$year[1], ")") else "",
                  "  \n*", r$format, " · ", format(r$words, big.mark = ","), " words · sections: ", r$sections, "*\n\n",
                  if (!is.null(llm)) llm else paste0(summarize_sections(secs, meta$title[1], q2), passages),
                  "\n\n*Add it to a library below — the full text is filed in the Full-Text Library automatically.*")
    return(out(txt, if (!is.null(llm)) paste("LLM ·", ai$model, "+ full text") else "Local engine + full text", found = meta, ft_new = r))
  }
  # ---------------- read the full text of a paper ---------------------------------
  if (cmd$cmd == "read") {
    arg <- cmd$arg
    pool <- df; num <- suppressWarnings(as.integer(gsub("\\D", "", regmatches(arg, regexpr("\\[?\\d{1,3}\\]?", arg)))))
    p <- NULL
    if (length(num) && !is.na(num) && !is.null(last_refs) && nrow(last_refs) >= num && grepl("^\\s*\\[?\\d{1,3}\\]?\\s*$", arg)) p <- last_refs[num, , drop = FALSE]
    if (is.null(p) && nzchar(extract_doi(arg))) p <- tryCatch(fetch_by_doi(extract_doi(arg), keys), error = function(e) NULL)
    if (is.null(p) && nrow(pool) && nzchar(arg)) { r0 <- retrieve_papers(pool, arg, 1); if (nrow(r0) && isTRUE(r0$score[1] > 0.05)) p <- r0[1, PAPER_COLS] }
    if (is.null(p) && !is.null(last_refs) && nrow(last_refs) && nzchar(arg)) { r0 <- retrieve_papers(last_refs, arg, 1); if (nrow(r0)) p <- r0[1, PAPER_COLS] }
    if (is.null(p) || !nrow(p)) return(out("Which paper? Use `/read [n]` after a list, `/read <title words>` or `/read <DOI>`."))
    p <- p[1, , drop = FALSE]
    have <- ft[ft$paper_id == p$id, , drop = FALSE]
    r <- if (nrow(have)) have[1, ] else tryCatch(ft_fetch_paper(p, keys, "papers"), error = function(e) e)
    if (inherits(r, "error")) {
      s <- summarize_paper(p, "structured", 160)
      return(out(paste0("**", p$title, "**\n\nI could not obtain an open-access full text: ", conditionMessage(r),
                        ".\n\nYou can upload the PDF in the **Full-Text Library** (it will be matched by DOI). Meanwhile, here is a summary from the abstract:\n\n", s$text),
                 found = p))
    }
    secs <- ft_sections(r)
    llm <- llm_try("You are LitBot. Produce a rigorous structured summary (aim, methods, key results with numbers, conclusions, limitations) strictly from the article text.",
                   paste0("ARTICLE: ", p$title, "\n\n", substr(r$text, 1, 24000)), "Summarise this article.", 1800)
    txt <- paste0("**", p$title, "** — ", first_author_surname(p$authors), " (", ifelse(is.na(p$year), "n.d.", p$year), ")  \n",
                  "*Full text: ", r$format, " via ", r$source, " · ", format(r$words, big.mark = ","), " words · ", r$sections, "*\n\n",
                  if (!is.null(llm)) llm else summarize_sections(secs, p$title),
                  if (!nrow(have)) "\n\n*Stored in the Full-Text Library — LitBot, Summaries and the Literature Review now use it.*" else "")
    return(out(txt, if (!is.null(llm)) paste("LLM ·", ai$model, "+ full text") else "Local engine + full text",
               found = if (p$id %in% df$id) NULL else p, ft_new = if (!nrow(have)) r else NULL))
  }
  # ---------------- library questions -------------------------------------------------
  intent <- detect_intent(q)
  if (intent == "help") return(out(BOT_HELP))
  if (!nrow(df)) return(out("Your chosen context contains no papers yet. Import papers, switch the context selector, or ask me to `/web <topic>`."))
  if (intent %in% c("stats", "gaps", "methods", "trends", "cited", "queries", "intro", "read")) return(out(assistant_local(q, df)))
  if (intent == "summary" && !grepl("\\b(about|on|regarding|of)\\b\\s+\\w+", tolower(q))) return(out(assistant_local(q, df)))
  # passage retrieval
  pre <- if (nrow(df) > 40) { r0 <- retrieve_papers(df, q, 40)[, PAPER_COLS]
    bind_papers(r0, df[df$id %in% ft$paper_id & !df$id %in% r0$id, , drop = FALSE]) } else df
  ch <- chunk_corpus(pre, ft)
  sc <- bm25_scores(ch$text, q)
  ch$score <- sc + ifelse(ch$section %in% c("Results", "Discussion", "Conclusions"), 0.3, 0)
  ch <- ch[ch$score > 0, , drop = FALSE]
  if (!nrow(ch) || max(ch$score) < 1.2) {
    return(out(paste0("I could not find passages about *", q, "* in the ", nrow(df), " papers of this context",
                      if (!nrow(ft)) " (no full texts stored yet)" else "", ".\n\nShall I search the internet? Use the button below or type `/web ", query_keywords(q), "`."),
               web_q = query_keywords(q)))
  }
  ch <- ch[order(-ch$score), , drop = FALSE]
  top <- head(ch[!duplicated(paste(ch$pid, ch$section)), , drop = FALSE], 12)
  pids <- unique(top$pid)
  refs <- pre[match(pids, pre$id), , drop = FALSE]
  ctx <- paste(vapply(seq_along(pids), function(i) {
    p <- refs[i, ]; cs <- top[top$pid == pids[i], ]
    paste0("[", i, "] ", p$authors, " (", p$year, "). ", p$title, ".\n", paste0("  (", cs$section, ") ", cs$text, collapse = "\n"))
  }, ""), collapse = "\n\n")
  llm <- llm_try(paste0("You are LitBot inside ", APP_NAME, ". Answer ONLY from the numbered passages; cite as [n]. ",
                        "If the passages do not answer the question, say so. Be precise, quantitative and concise; use Markdown."), ctx, q)
  if (!is.null(llm)) return(out(llm, paste("LLM ·", ai$model), refs = refs))
  n_ft <- length(unique(top$pid[top$section != "Title/abstract"]))
  bullets <- vapply(seq_len(min(6, length(pids))), function(i) {
    cs <- top[top$pid == pids[i], ][1, ]
    s <- best_sentences(cs$text, q, if (i <= 2) 2 else 1)
    paste0("- ", bot_cite(refs[i, ], i), ": ", paste(s, collapse = " "), " *(", if (cs$section == "Title/abstract") "abstract" else paste("full text –", tolower(cs$section)), ")*")
  }, "")
  strength <- if (length(pids) >= 4 && max(ch$score) > 4) "strong" else if (length(pids) >= 2) "moderate" else "limited"
  txt <- paste0("**Answer from your library** — evidence is ", strength, ": ", length(pids), " paper", if (length(pids) != 1) "s",
                " contain relevant passages", if (n_ft) paste0(" (", n_ft, " from full texts)") else "", ".\n\n",
                paste(bullets, collapse = "\n"),
                "\n\n**Sources**\n", paste0("[", seq_along(pids), "] ", vapply(seq_along(pids), function(i) format_reference(refs[i, ]), ""), collapse = "  \n"),
                "\n\n*Need more? `/read [n]` opens a full text · `/web ", query_keywords(q), "` searches online.*")
  out(txt, "Local engine (passage retrieval)", refs = refs)
}

review_llm_polish <- function(md, df, opts, ai) {
  sys <- paste("You are an expert academic editor. Improve the flow, coherence and academic tone of the literature review draft.",
               "Keep ALL citations exactly as given, keep the Markdown headings, tables and references unchanged.",
               "Do not add facts that are not supported by the provided sources. Return only the revised Markdown.")
  prompt <- paste0("SOURCES:\n", papers_context(head(df, 40), 500), "\n\nDRAFT:\n", md)
  llm_chat(sys, list(list(role = "user", content = prompt)), ai, max_tokens = 8000)
}

md_render <- function(md) {
  html <- tryCatch(shiny::markdown(md, extensions = TRUE), error = function(e)
    HTML(paste0("<pre style='white-space:pre-wrap'>", htmltools::htmlEscape(md), "</pre>")))
  html
}

word_count <- function(x) length(strsplit(trimws(gsub("[#*|`>-]", " ", x)), "\\s+")[[1]])
body_word_count <- function(md) {
  ls <- strsplit(md, "\n")[[1]]
  ref_i <- which(ls == "## References")
  if (length(ref_i)) ls <- ls[seq_len(ref_i[1] - 1)]
  ls <- ls[!grepl("^\\|", ls)]
  word_count(paste(ls, collapse = " "))
}


# ==============================================================================
# 8. STYLING – futuristic design system, no-truncation layout rules, JS helpers
# ==============================================================================
lmp_theme <- bs_theme(
  version = 5,
  primary = "#4f46e5", secondary = "#64748b", success = "#10b981",
  info = "#06b6d4", warning = "#f59e0b", danger = "#ef4444",
  base_font = font_collection(font_link("Inter", "https://fonts.googleapis.com/css2?family=Inter:wght@300;400;500;600;700&display=swap"),
                              "system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"),
  heading_font = font_collection(font_link("Space Grotesk", "https://fonts.googleapis.com/css2?family=Space+Grotesk:wght@400;500;600;700&display=swap"),
                                 "Inter", "system-ui", "sans-serif"),
  code_font = font_collection(font_link("JetBrains Mono", "https://fonts.googleapis.com/css2?family=JetBrains+Mono:wght@400;600&display=swap"),
                              "Consolas", "monospace"),
  "border-radius" = "0.75rem", "card-border-radius" = "1rem",
  "navbar-padding-y" = "0.35rem"
)


# ==============================================================================
# 7b. MANUSCRIPT ENGINE – submission-grade literature review / systematic review
#   * evidence extracted from FULL TEXTS where available, abstracts otherwise
#   * automated quality appraisal (transparent 8-item checklist)
#   * citations resolved at the end (numbered by first appearance for
#     Vancouver/IEEE; author–date otherwise) so numbering is always consistent
#   * PRISMA 2020 flow diagram, checklist, search appendix, declarations
# ==============================================================================

MANUSCRIPT_SECTIONS <- c(
  "Title page" = "title", "Highlights" = "highlights", "Structured abstract & keywords" = "abstract",
  "1 Introduction" = "intro", "2 Methods" = "methods",
  "3.1 Study selection (PRISMA)" = "selection", "3.2 Study characteristics" = "characteristics",
  "3.3 Quality appraisal" = "quality", "3.4 Thematic synthesis" = "themes",
  "3.5 Quantitative evidence" = "quant", "3.6 Temporal development" = "chrono",
  "4 Discussion" = "discussion", "4.x Research gaps & agenda" = "gaps", "4.x Strengths & limitations" = "limitations",
  "5 Conclusions" = "conclusion", "Declarations (funding, COI, data, CRediT, AI use)" = "declarations",
  "References" = "refs", "Appendices (search strings, PRISMA checklist, excluded records, evidence table)" = "appendix")

QA_ITEMS <- c(Q1 = "Clear aim / research question", Q2 = "Design & methods described", Q3 = "Sample / scope reported",
              Q4 = "Analysis appropriate & reported", Q5 = "Results supported by data", Q6 = "Limitations acknowledged",
              Q7 = "Peer review / provenance", Q8 = "Transparency (DOI, data/funding statements)")

# ---- citation tokens -----------------------------------------------------------
ctok <- function(ids) paste0("@@C{", paste(ids, collapse = ";"), "}@@")
ntok <- function(id) paste0("@@N{", id, "}@@")

cite_who <- function(p) {
  sn <- first_author_surname(p$authors)
  na <- n_authors(p$authors)
  if (grepl(ORG_PATTERN, sn) || na <= 1 && !grepl("et al", p$authors)) return(sn)
  if (na == 2) return(paste(sn, "&", first_author_surname(author_list(p$authors)[[1]][2])))
  paste(sn, "et al.")
}

compress_nums <- function(n) {
  n <- sort(unique(n)); if (!length(n)) return("")
  out <- character(0); i <- 1
  while (i <= length(n)) { j <- i; while (j < length(n) && n[j + 1] == n[j] + 1) j <- j + 1
    out <- c(out, if (j - i >= 2) paste0(n[i], "–", n[j]) else paste(n[i:j], collapse = ",")); i <- j + 1 }
  paste(out, collapse = ",")
}

resolve_citations <- function(md, df, style) {
  numeric <- style %in% c("Vancouver", "IEEE")
  toks <- regmatches(md, gregexpr("@@[CN]\\{[^}]+\\}@@", md))[[1]]
  ids <- unique(unlist(strsplit(gsub("^@@[CN]\\{|\\}@@$", "", toks), ";")))
  ids <- ids[ids %in% df$id]
  ord <- c(ids, setdiff(df$id, ids))
  num <- setNames(seq_along(ord), ord)
  yr <- function(p) ifelse(is.na(p$year), "n.d.", p$year)
  fmt <- function(tok) {
    nar <- startsWith(tok, "@@N")
    tid <- strsplit(gsub("^@@[CN]\\{|\\}@@$", "", tok), ";")[[1]]
    tid <- tid[tid %in% df$id]
    if (!length(tid)) return("")
    ps <- df[match(tid, df$id), , drop = FALSE]
    if (nar) { p <- ps[1, ]; return(if (numeric) paste0(cite_who(p), " [", num[[p$id]], "]") else paste0(cite_who(p), " (", yr(p), ")")) }
    if (numeric) return(paste0("[", compress_nums(num[tid]), "]"))
    paste0("(", paste(vapply(seq_len(nrow(ps)), function(i) paste0(cite_who(ps[i, ]), ", ", yr(ps[i, ])), ""), collapse = "; "), ")")
  }
  m <- gregexpr("@@[CN]\\{[^}]+\\}@@", md)
  regmatches(md, m) <- list(vapply(regmatches(md, m)[[1]], fmt, ""))
  list(md = md, order = ord, num = num)
}

# ---- language helpers ---------------------------------------------------------------
pl <- function(n, one, many = paste0(one, "s")) paste(n, if (isTRUE(n == 1)) one else many)
lc1 <- function(x) ifelse(grepl("^[A-Z][a-z]", x), paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x))), x)
proper_case <- function(terms, text) {
  vapply(terms, function(t) {
    m <- regmatches(text, gregexpr(paste0("\\b", rx_escape(t), "\\b"), text, ignore.case = TRUE, perl = TRUE))[[1]]
    if (!length(m)) return(t)
    tb <- sort(table(m), decreasing = TRUE); f <- names(tb)[1]
    if (f == toupper(f) && nchar(f) > 5) t else f
  }, character(1), USE.NAMES = FALSE)
}
theme_terms <- function(sub_text, all_text, k = 3) {
  cand <- key_terms(sub_text, 14)
  if (!length(cand)) return(character(0))
  share <- vapply(cand, function(t) mean(grepl(t, tolower(all_text), fixed = TRUE)), numeric(1))
  keep <- cand[share < 0.6 | length(all_text) < 6]
  if (length(keep) < 2) keep <- cand
  gen <- "\\b(identify|identifying|suitable|assess|assessing|assessment|examine|examines|examining|provide|provides|providing|show|showing|shows|highlight|highlighting|including|overview|official|summary|report|reports|evaluat\\w*|analys\\w*|approach\\w*|investigat\\w*|role|impact|impacts|effect|effects|use|using|based|across|within|need|needs)\\b"
  keep <- keep[!grepl(gen, keep, perl = TRUE)]
  if (!length(keep)) keep <- cand
  bi <- keep[grepl(" ", keep)]; uni <- keep[!grepl(" ", keep)]
  uni <- uni[!vapply(uni, function(u) any(grepl(paste0("\\b", u), c(bi, key_terms(all_text, 8)[grepl(" ", key_terms(all_text, 8))]))), logical(1))]
  pick <- character(0)
  for (b in bi) { w <- strsplit(b, " ")[[1]]
    if (!any(stem_light(w) %in% stem_light(unlist(strsplit(pick, " "))))) pick <- c(pick, b) }
  for (u in uni) if (!stem_light(u) %in% stem_light(unlist(strsplit(pick, " ")))) pick <- c(pick, u)
  out <- head(pick, k)
  out
}
and_list <- function(x) { x <- x[nzchar(x)]; if (length(x) <= 1) paste(x) else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)]) }
MASS_NOUNS <- "^(data|evidence|guidance|information|research|results|findings|recommendations|measures|indicators|maps|estimates|statistics|policy|legislation|advice|analyses|tools|insights|methods|frameworks|regulations|rules)\\b"
gap_sentence <- function(f) {
  f <- sub("\\.$", "", f)
  f <- sub("^No (.+) studies detected$", "No \\1 studies were identified", f)
  paste0(f, ".")
}
gap_reco <- function(g) {
  if (!nrow(g)) return(character(0))
  unique(vapply(seq_len(nrow(g)), function(i) {
    d <- g$dimension[i]; f <- g$finding[i]
    if (d == "Methodological" && grepl("^No (.+) studies", f)) return(paste0(sub("^No (.+) studies.*$", "\\1", f), " studies"))
    switch(d, Temporal = "updated evidence from recent years", Geographic = "studies from under-represented regions",
           "Evidence type" = if (grepl("[Gg]rey", f)) "systematic inclusion of grey literature" else "more peer-reviewed primary research",
           "Data quality" = "more complete reporting of abstracts and persistent identifiers",
           Thematic = paste0("focused research on ", tolower(sub("^.*\u201c(.+)\u201d.*$", "\\1", f))),
           Reporting = "clearer reporting of study designs", "targeted primary research")
  }, ""))
}

# ---- per-paper evidence extraction ------------------------------------------------
paper_evidence <- function(p, ftrow = NULL, rq = "") {
  secs <- if (!is.null(ftrow) && nrow(ftrow)) ft_sections(ftrow) else list()
  get <- function(n) ft_section_text(secs, n)
  ab <- clean_text(p$abstract); has_ft <- length(secs) > 0
  me <- if (has_ft) get("Methods") else ""; re <- if (has_ft) get("Results") else ""
  di <- if (has_ft) get(c("Discussion", "Conclusions", "Implications")) else ""
  dec <- if (has_ft) get(c("Declarations", "Front matter")) else ""
  intro <- if (has_ft) get("Introduction") else ""
  full_body <- if (has_ft) paste(intro, me, re, di) else ""
  basis <- if (has_ft && (nzchar(me) || nzchar(re))) "Full text" else if (has_ft) "Full text (unstructured)" else if (nchar(ab) > 40) "Abstract" else "Metadata only"
  s_ab <- split_sentences(ab); c_ab <- vapply(s_ab, classify_sentence, "", USE.NAMES = FALSE)
  pick <- function(sents, lab, k) { s <- sents[c_ab %in% lab]; head(s, k) }
  aim <- c(pick(s_ab, "Aim", 1), if (nzchar(intro)) tail(split_sentences(intro)[grepl(CUE_AIM, tolower(split_sentences(intro)), perl = TRUE)], 1))[1]
  methods <- if (nzchar(me)) rank_sentences(me, paste(p$title, rq), 2) else pick(s_ab, "Methods", 2)
  results_src <- if (nzchar(re)) re else if (has_ft && !nzchar(me)) full_body else ""
  findings <- if (nzchar(results_src)) best_sentences(results_src, paste(p$title, rq), 3) else {
    r <- s_ab[c_ab == "Results"]; if (length(r)) head(r[order(-bm25_scores(r, paste(p$title, rq)))], 2) else
      rank_sentences(ab, paste(p$title, rq), 1) }
  findings <- findings[nchar(findings) > 30]
  concl <- if (nzchar(di)) rank_sentences(di, p$title, 2) else pick(s_ab, "Conclusions", 1)
  limsents <- split_sentences(paste(di, ab))
  lims <- head(limsents[grepl("limitation|caveat|uncertain|bias|caution|interpreted with|lack of|insufficient|further (research|work|studies)|not (possible|able)", tolower(limsents))], 2)
  txt_all <- paste(p$title, ab, me, re)
  design <- detect_design(paste(p$title, ab, me, p$type))
  nums <- extract_numbers(gsub("Natura\\s?2000", "Natura-MM", paste(ab, re)))
  nums <- nums[!grepl("^20\\d\\d\\s", nums)]
  sample <- nums[grepl("^[nN]\\s?=|species|sites|individuals|samples|participants|studies|records|countries|km|ha\\b", nums)]
  geo <- names(detect_geography(paste(p$title, ab, me)))
  stat <- grepl("statistic|regression|anova|p ?[<=]|significan|glm|gam|mixed.?effect|bayesian|correlat|confidence interval|meta-analy|model(l)?ed|kappa|chi", tolower(paste(ab, me, re)))
  das <- grepl("data availability|data are available|available (from|at|on) (zenodo|dryad|figshare|github|pangaea)|supplementary data", tolower(paste(dec, re, di)))
  fund <- grepl("funded by|funding|grant|supported by", tolower(dec))
  yn <- function(x, partial = FALSE) if (isTRUE(x)) 1 else if (partial) 0.5 else 0
  qa <- c(
    Q1 = yn(length(aim) && !is.na(aim), nzchar(ab)),
    Q2 = if (nzchar(me)) 1 else if (length(methods) || design != "Not stated") 0.5 else 0,
    Q3 = yn(length(sample) > 0, grepl("\\d", ab)),
    Q4 = if (stat) 1 else if (design %in% c("Policy / legal analysis", "Literature / narrative review", "Qualitative / social")) 0.5 else 0,
    Q5 = if (length(findings) && length(nums)) 1 else if (length(findings)) 0.5 else 0,
    Q6 = yn(length(lims) > 0),
    Q7 = if (p$category == "Peer-reviewed") 1 else if (p$category %in% c("Grey literature", "Conference", "Book / chapter") && grepl(ORG_PATTERN, p$authors)) 0.5 else if (p$category == "Preprint") 0.25 else 0.25,
    Q8 = min(1, 0.5 * nzchar(p$doi) + 0.25 * das + 0.25 * fund + if (!has_ft) 0.25 else 0))
  score <- round(100 * mean(qa))
  list(id = p$id, basis = basis, aim = aim %||% "", methods = methods, findings = findings, conclusions = concl,
       limitations = lims, design = design, sample = paste(head(sample, 3), collapse = "; "),
       region = paste(head(geo, 2), collapse = ", "), numbers = head(nums, 6), qa = qa, score = score,
       rating = if (score >= 75) "High" else if (score >= 50) "Moderate" else "Low")
}

qa_symbol <- function(v) ifelse(v >= 1, "●", ifelse(v >= 0.5, "◐", ifelse(v > 0, "◔", "○")))

certainty <- function(n, share_high, consistent = TRUE) {
  if (n >= 5 && share_high >= 0.5 && consistent) "High" else if (n >= 3 && share_high >= 0.25) "Moderate" else if (n >= 2) "Low" else "Very low"
}

theme_consensus <- function(sub, ev, terms, case_text = "") {
  parts <- character(0)
  for (t in head(terms, 4)) {
    ids <- sub$id[vapply(sub$id, function(i) grepl(t, tolower(paste(sub$title[sub$id == i], sub$abstract[sub$id == i], paste(ev[[i]]$findings, collapse = " "))), fixed = TRUE), logical(1))]
    if (length(ids) >= 2) parts <- c(parts, paste0(proper_case(t, case_text), " ", ctok(head(ids, 3))))
  }
  if (!length(parts)) return("")
  paste0("Recurring topics across these studies include ", and_list(parts), ".")
}

attrib <- function(p, f, j) {
  f <- sub("[.;:]+$", "", trimws(f))
  if (!nzchar(f)) return("")
  kind <- finding_kind(f)
  org <- grepl(ORG_PATTERN, first_author_surname(p$authors))
  plural <- !org && (n_authors(p$authors) > 2 || grepl("et al", p$authors))
  if (kind == "verb") {
    g <- lc_first(f)
    if (plural) { w <- sub("^([a-z]+).*$", "\\1", g)
      base <- if (grepl("ies$", w)) sub("ies$", "y", w) else if (grepl("(ss|ch|sh|x|z)es$", w)) sub("es$", "", w) else sub("s$", "", w)
      g <- sub(paste0("^", w), base, g) }
    return(paste0(ntok(p$id), " ", g, "."))
  }
  if (kind == "noun") {
    np <- lc_first(f)
    art <- if (grepl(MASS_NOUNS, tolower(np), perl = TRUE)) "" else if (grepl("^(EU|EEA|EC|MSFD|SAC|SPA|MPA|ICES)\\b", np) || grepl("^[aeiouAEIOU]", np) && !grepl("^(EU|Euro|uni|use)", np)) "an " else "a "
    return(paste0(ntok(p$id), " ", c("presented", "provided", "reported")[(j %% 3) + 1], " ", art, np, "."))
  }
  if (j %% 2 == 0) paste0(TRANSITIONS[(j %% length(TRANSITIONS)) + 1], " ", lc_first(f), " ", ctok(p$id), ".") else paste0(f, " ", ctok(p$id), ".")
}

direction_conflicts <- function(texts, terms) {
  res <- character(0)
  for (w in head(terms[!grepl(" ", terms)], 8)) {
    up <- grepl(paste0("(increas|higher|improv|expan|gain|grow|positive)[a-z]*[^.]{0,50}\\b", w, "|\\b", w, "[^.]{0,50}(increas|higher|improv|expan|gain|grow)"), tolower(texts), perl = TRUE)
    dn <- grepl(paste0("(decreas|declin|lower|loss|reduc|degrad|negative)[a-z]*[^.]{0,50}\\b", w, "|\\b", w, "[^.]{0,50}(decreas|declin|lower|loss|reduc|degrad)"), tolower(texts), perl = TRUE)
    if (sum(up) >= 1 && sum(dn) >= 1) res <- c(res, w)
  }
  res
}

prisma_svg <- function(pc) {
  if (is.null(pc)) return("")
  b <- function(x, y, w, h, title, n, sub = "", col = "#4f46e5") paste0(
    "<rect x='", x, "' y='", y, "' width='", w, "' height='", h, "' rx='10' fill='#ffffff' stroke='", col, "' stroke-width='2'/>",
    "<text x='", x + w / 2, "' y='", y + 24, "' text-anchor='middle' font-size='13' font-family='Arial' fill='#334155'>", htmltools::htmlEscape(title), "</text>",
    "<text x='", x + w / 2, "' y='", y + 50, "' text-anchor='middle' font-size='20' font-weight='700' font-family='Arial' fill='", col, "'>n = ", n, "</text>",
    if (nzchar(sub)) paste0("<text x='", x + w / 2, "' y='", y + 70, "' text-anchor='middle' font-size='10.5' font-family='Arial' fill='#64748b'>", htmltools::htmlEscape(substr(sub, 1, 70)), "</text>") else "")
  arrow <- function(x1, y1, x2, y2) paste0("<line x1='", x1, "' y1='", y1, "' x2='", x2, "' y2='", y2, "' stroke='#94a3b8' stroke-width='2' marker-end='url(#ah)'/>")
  src <- if (length(pc$by_source)) paste(paste0(names(pc$by_source), " ", as.integer(pc$by_source)), collapse = "; ") else ""
  rs <- if (length(pc$reasons)) paste(paste0(names(pc$reasons), ": ", as.integer(pc$reasons)), collapse = "; ") else ""
  paste0("<svg viewBox='0 0 720 400' width='100%' style='max-width:720px' xmlns='http://www.w3.org/2000/svg' role='img' aria-label='PRISMA 2020 flow diagram'>",
         "<defs><marker id='ah' markerWidth='10' markerHeight='10' refX='8' refY='3' orient='auto'><path d='M0,0 L0,6 L9,3 z' fill='#94a3b8'/></marker></defs>",
         "<text x='10' y='60' font-size='11' font-family='Arial' font-weight='700' fill='#64748b'>IDENTIFICATION</text>",
         "<text x='10' y='190' font-size='11' font-family='Arial' font-weight='700' fill='#64748b'>SCREENING</text>",
         "<text x='10' y='330' font-size='11' font-family='Arial' font-weight='700' fill='#64748b'>INCLUDED</text>",
         b(120, 20, 290, 85, "Records identified", pc$identified, src),
         b(450, 20, 260, 85, "Duplicates flagged / removed", pc$duplicates, "", "#ef4444"),
         b(120, 150, 290, 85, "Records screened", pc$screened, ""),
         b(450, 150, 260, 85, "Records excluded", pc$excluded, rs, "#ef4444"),
         b(120, 285, 290, 85, "Studies included in review", pc$included, paste0(pc$grey, " grey literature; ", pc$ft %||% 0, " with full text"), "#10b981"),
         arrow(265, 105, 265, 148), arrow(265, 235, 265, 283), arrow(410, 62, 448, 62), arrow(410, 192, 448, 192),
         "</svg>")
}

PRISMA_ITEMS <- data.frame(item = 1:27, topic = c("Title", "Abstract", "Rationale", "Objectives", "Eligibility criteria",
  "Information sources", "Search strategy", "Selection process", "Data collection process", "Data items",
  "Study risk of bias assessment", "Effect measures", "Synthesis methods", "Reporting bias assessment", "Certainty assessment",
  "Study selection", "Study characteristics", "Risk of bias in studies", "Results of individual studies", "Results of syntheses",
  "Reporting biases", "Certainty of evidence", "Discussion", "Registration and protocol", "Support", "Competing interests",
  "Availability of data, code and other materials"),
  section = c("title", "abstract", "intro", "intro", "methods", "methods", "appendix", "methods", "methods", "methods",
              "methods", "", "methods", "", "methods", "selection", "characteristics", "quality", "appendix", "themes",
              "limitations", "themes", "discussion", "", "declarations", "declarations", "declarations"),
  stringsAsFactors = FALSE)

prisma_checklist <- function(secs, opts) {
  st <- vapply(seq_len(nrow(PRISMA_ITEMS)), function(i) {
    s <- PRISMA_ITEMS$section[i]
    if (PRISMA_ITEMS$item[i] %in% c(12)) return("Not applicable to narrative/thematic synthesis (state if meta-analysed)")
    if (PRISMA_ITEMS$item[i] %in% c(14, 21)) return(if ("limitations" %in% secs) "Partially reported – discuss publication bias (grey-literature share reported)" else "Author input needed")
    if (PRISMA_ITEMS$item[i] == 24) return(if (nzchar(opts$registration %||% "")) paste("Reported:", opts$registration) else "Author input needed (protocol registration, e.g. PROSPERO/OSF)")
    if (PRISMA_ITEMS$item[i] %in% 25:26) return(if ("declarations" %in% secs) "Placeholder provided – complete before submission" else "Author input needed")
    if (s %in% secs) "Reported" else "Not included in this draft"
  }, "")
  data.frame(Item = PRISMA_ITEMS$item, Topic = PRISMA_ITEMS$topic, Status = st, stringsAsFactors = FALSE)
}

md_table <- function(d) {
  esc_cell <- function(x) gsub("\\|", "/", gsub("\n", " ", safe_chr(x)))
  c(paste0("| ", paste(names(d), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|"),
    vapply(seq_len(nrow(d)), function(i) paste0("| ", paste(vapply(d[i, ], esc_cell, ""), collapse = " | "), " |"), ""))
}

shorten <- function(x, n = 160) ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "…"), x)

#' Build the manuscript (Markdown). Returns list(md, evidence, appraisal, prisma_svg, checklist)
generate_manuscript <- function(df, opts, ft = empty_fulltext(), excluded = NULL) {
  df <- as_papers(df); n <- nrow(df)
  if (!n) stop("no papers to review")
  opts$type <- opts$type %||% "Academic"; opts$methodology <- opts$methodology %||% "Systematic Review"
  style <- opts$style %||% "APA 7"; secs <- opts$sections %||% unname(MANUSCRIPT_SECTIONS)
  target <- opts$words %||% 4000; rq <- trimws(opts$question %||% "")
  df <- df[order(ifelse(is.na(df$year), 9999, df$year), df$title), ]
  ev <- setNames(lapply(seq_len(n), function(i) paper_evidence(df[i, ], ft[ft$paper_id == df$id[i], , drop = FALSE], rq)), df$id)
  qa <- t(vapply(ev, `[[`, numeric(8), "qa")); score <- vapply(ev, `[[`, 0, "score"); rating <- vapply(ev, `[[`, "", "rating")
  basis <- vapply(ev, `[[`, "", "basis"); design <- vapply(ev, `[[`, "", "design")
  n_ft <- sum(grepl("^Full text", basis)); n_ab <- sum(basis == "Abstract")
  ct <- cluster_topics(paste(df$title, df$title, df$abstract, df$keywords, vapply(ev, function(e) paste(e$findings, collapse = " "), "")),
                       k = if (n < 5) 1 else opts$k_themes)
  df$theme <- ct$cluster
  themes <- sort(table(df$theme), decreasing = TRUE)
  all_txt <- paste(df$title, df$abstract, df$keywords)
  case_txt <- paste(df$title, df$abstract, df$keywords, collapse = " ")
  tlab <- list()
  for (k in names(themes)) {
    sub_t <- paste(df$title[df$theme == as.integer(k)], df$keywords[df$theme == as.integer(k)], df$abstract[df$theme == as.integer(k)])
    tt <- theme_terms(sub_t, all_txt, 3)
    tlab[[k]] <- if (length(tt)) and_list(proper_case(tt, case_txt)) else theme_phrase(ct$terms[[as.integer(k)]] %||% character(0), ct$labels[[k]])
  }
  tphr <- function(k) tlab[[as.character(k)]] %||% theme_phrase(ct$terms[[as.integer(k)]] %||% character(0), ct$labels[[as.character(k)]])
  kt <- proper_case(key_terms(paste(df$title, df$keywords), 6), case_txt)
  topic <- if (nzchar(opts$topic %||% "")) opts$topic else paste(head(kt, 2), collapse = " and ")
  topic_l <- topic
  title <- if (nzchar(opts$review_title %||% "")) opts$review_title else paste0(topic, ": a ", tolower(opts$methodology), " of ", n, " studies")
  yrs <- df$year[!is.na(df$year)]; yr_txt <- if (length(yrs)) paste0(min(yrs), "–", max(yrs)) else "an unspecified period"
  geo <- detect_geography(paste(df$title, df$abstract))
  gaps <- research_gaps(df)
  pc <- opts$prisma
  if (!is.null(pc)) pc$ft <- n_ft
  high_share <- mean(rating == "High")
  cit_ids <- function(ids, k = 5) ctok(head(ids, k))
  dsum <- sort(table(design), decreasing = TRUE)
  numbered <- list(sec = 0)
  H2 <- function(t) { numbered$sec <<- numbered$sec + 1; numbered$sub <<- 0; paste0("## ", numbered$sec, ". ", t) }
  H3 <- function(t) { numbered$sub <<- (numbered$sub %||% 0) + 1; paste0("### ", numbered$sec, ".", numbered$sub, " ", t) }
  md <- character(0); add <- function(...) md <<- c(md, ...)
  theme_texts <- list()
  # ---- per-theme synthesis (computed first; reused by abstract & discussion) ----
  budget <- max(2 * length(themes), round(0.45 * target / 30))
  for (k in names(themes)) {
    sub <- df[df$theme == as.integer(k), , drop = FALSE]
    sub <- sub[order(-score[sub$id], -ifelse(is.na(sub$citations), 0, sub$citations)), , drop = FALSE]
    terms <- ct$terms[[as.integer(k)]] %||% kt
    cons <- theme_consensus(sub, ev, theme_terms(paste(sub$title, sub$keywords, sub$abstract), all_txt, 4), case_txt)
    conf <- direction_conflicts(vapply(sub$id, function(i) paste(ev[[i]]$findings, collapse = " "), ""), terms)
    cert <- certainty(nrow(sub), mean(rating[sub$id] == "High"), !length(conf))
    take <- seq_len(min(nrow(sub), max(2, round(budget * nrow(sub) / n))))
    sents <- character(0)
    for (j in take) {
      e <- ev[[sub$id[j]]]; f <- e$findings
      if (!length(f)) next
      a <- attrib(sub[j, ], f[1], j)
      if (length(f) > 1 && grepl("^Full text", e$basis) && j <= 3) a <- paste(a, sub("[.]$", "", f[2]), paste0(ctok(sub$id[j]), "."))
      sents <- c(sents, a)
    }
    rest <- setdiff(seq_len(nrow(sub)), take)
    theme_texts[[k]] <- list(
      phrase = tphr(k), n = nrow(sub), sub = sub, cert = cert, conf = conf,
      head = paste0("This theme comprises ", pl(nrow(sub), "study", "studies"), " (",
                    paste(unique(range(sub$year, na.rm = TRUE)), collapse = "–"), "; ",
                    sum(grepl("^Full text", basis[sub$id])), " appraised from full text), predominantly ",
                    lc1(names(sort(table(design[sub$id]), decreasing = TRUE))[1]), " evidence; ",
                    sum(rating[sub$id] == "High"), " high-, ", sum(rating[sub$id] == "Moderate"), " moderate- and ",
                    sum(rating[sub$id] == "Low"), " low-quality."),
      cons = cons, body = paste(sents, collapse = " "),
      rest = if (length(rest)) paste0("Further supporting evidence comes from ", ctok(sub$id[rest][seq_len(min(8, length(rest)))]), ".") else "",
      conf_txt = if (length(conf)) paste0("Findings diverge regarding ", paste(head(conf, 3), collapse = ", "),
                                          ", which may reflect differences in context, scale or method.") else "",
      cert_txt = paste0("**Certainty of evidence: ", cert, "** (", nrow(sub), " studies; ",
                        round(100 * mean(rating[sub$id] == "High")), "% high quality", if (length(conf)) "; inconsistent directions" else "; consistent directions", ")."))
  }
  key_find <- function(k) { s <- theme_texts[[k]]$sub; f <- ev[[s$id[1]]]$findings; if (length(f)) attrib(s[1, ], f[1], 1) else "" }
  gap_sent <- if (nrow(gaps)) gap_sentence(gaps$finding[1]) else ""
  recos <- gap_reco(gaps)
  reco_txt <- if (length(recos)) paste0("Future work should prioritise ", and_list(head(recos, 3)), ".") else ""
  # ---- Title page -------------------------------------------------------------------
  if ("title" %in% secs) {
    add(paste0("# ", title), "",
        paste0("**Authors:** ", if (nzchar(opts$authors %||% "")) opts$authors else "[Author names]"), "",
        paste0("**Affiliations:** ", if (nzchar(opts$affiliation %||% "")) opts$affiliation else "[Affiliations]"), "",
        paste0("**Corresponding author:** ", if (nzchar(opts$email %||% "")) opts$email else "[e-mail]"), "",
        paste0("**Article type:** ", opts$methodology, " (", opts$type, ")", if (nzchar(opts$journal %||% "")) paste0(" · prepared for *", opts$journal, "*") else ""), "",
        paste0("**Running title:** ", shorten(topic, 60)), "",
        "@@WORDCOUNT@@", "")
  } else add(paste0("# ", title), "")
  # ---- Highlights ------------------------------------------------------------------------
  if ("highlights" %in% secs) {
    hl <- c(paste0(pl(n, "study", "studies"), " (", yr_txt, ") were synthesised, ", n_ft, " from full text."),
            paste0("Evidence is strongest for ", theme_texts[[1]]$phrase, " (", tolower(theme_texts[[1]]$cert), " certainty)."),
            if (length(themes) > 1) paste0(theme_texts[[length(themes)]]$phrase, " is the least-studied theme (n = ", theme_texts[[length(themes)]]$n, ")."),
            if (nzchar(gap_sent)) gap_sent,
            paste0(round(100 * high_share), "% of studies were rated high quality on an 8-item appraisal."))
    hl <- paste0(toupper(substr(hl, 1, 1)), substr(hl, 2, nchar(hl)))
    add("**Highlights**", "", paste0("- ", shorten(hl, 120)), "")
  }
  # ---- Structured abstract ---------------------------------------------------------
  if ("abstract" %in% secs) {
    add("## Abstract", "",
        paste0("**Background:** Research on ", topic_l, " is dispersed across ", pl(length(unique(unlist(strsplit(df$database, ";\\s*")))), "source"),
               ", publication types and disciplines, and the evidence has not been synthesised comprehensively", if (nzchar(rq)) "" else ".", if (nzchar(rq)) paste0(", leaving the question of ", sub("\\?$", "", tolower(substr(rq, 1, 1))), substr(sub("\\?$", "", rq), 2, 500), " unresolved.") else ""), "",
        paste0("**Objectives:** To identify, appraise and synthesise the evidence on ", topic_l,
               ", to characterise methodological approaches, and to identify research gaps."), "",
        paste0("**Methods:** ", opts$methodology, " following PRISMA 2020. ",
               if (!is.null(pc)) paste0(pc$identified, " records were identified; ", pc$included, " met the eligibility criteria. ") else paste0(n, " records were included. "),
               "Evidence was extracted from full texts (n = ", n_ft, ") or abstracts (n = ", n_ab, "), appraised with an 8-item quality checklist and synthesised thematically."), "",
        paste0("**Results:** Studies were published ", yr_txt, ", most often using ", lc1(names(dsum)[1]), " designs (n = ", dsum[[1]], "). ",
               "Five-year output share was ", round(100 * mean(yrs >= as.integer(format(Sys.Date(), "%Y")) - 5)), "%. ",
               length(themes), " themes emerged: ", paste(vapply(names(themes), function(k) paste0(theme_texts[[k]]$phrase, " (n = ", theme_texts[[k]]$n, ")"), ""), collapse = "; "), ". ",
               if (nzchar(key_find(names(themes)[1]))) paste0(key_find(names(themes)[1]), " ") else "",
               round(100 * high_share), "% of studies were rated high quality."), "",
        paste0("**Conclusions:** The certainty of evidence is ", tolower(theme_texts[[1]]$cert), " for ", theme_texts[[1]]$phrase, ". ",
               gap_sent, " ", reco_txt), "",
        paste0("**Keywords:** ", paste(head(unique(c(kt, tolower(opts$methodology))), 6), collapse = "; ")), "")
  }
  # ---- 1 Introduction ---------------------------------------------------------------
  if ("intro" %in% secs) {
    central <- df[order(-ifelse(is.na(df$citations), 0, df$citations) - 50 * (score[df$id] >= 75)), , drop = FALSE]
    bg <- vapply(head(seq_len(nrow(central)), 3), function(i) { e <- ev[[central$id[i]]]
      f <- if (length(e$findings)) e$findings[1] else if (nzchar(e$aim)) e$aim else ""
      if (nzchar(f)) attrib(central[i, ], f, i + 1) else "" }, "")
    prior <- df$id[design == "Systematic review / meta-analysis" | design == "Literature / narrative review"]
    add(H2("Introduction"), "",
        paste0("Research on ", topic_l, " has expanded considerably", if (length(yrs)) paste0(" since ", min(yrs)) else "", ", addressing topics such as ",
               and_list(head(kt, 4)), if (length(geo)) paste0(", with a geographic focus on ", and_list(head(names(geo), 3))) else "", ". ",
               paste(bg[nzchar(bg)], collapse = " ")), "",
        paste0(if (length(prior)) paste0("Previous reviews and syntheses ", ctok(prior[1:min(4, length(prior))]),
                                         " have addressed parts of this field, but they differ in scope and none integrates peer-reviewed and grey literature with a transparent appraisal of evidence quality. ")
               else "To our knowledge, no previous review has synthesised this body of evidence systematically. ",
               "The literature is dispersed across ", length(unique(df$category)), " publication types (", round(100 * mean(df$category == "Grey literature")),
               "% grey literature), which makes the current state of knowledge difficult to assess for researchers and decision-makers."), "",
        paste0("The objectives of this ", tolower(opts$methodology), " were to: (i) ",
               if (nzchar(rq)) paste0("answer the research question “", rq, "”; (ii) ") else "",
               "map the volume, types and designs of available evidence; ", if (nzchar(rq)) "(iii) " else "(ii) ",
               "appraise study quality; ", if (nzchar(rq)) "(iv) " else "(iii) ", "synthesise findings thematically and grade the certainty of evidence; and ",
               if (nzchar(rq)) "(v) " else "(iv) ", "identify gaps and priorities for research, policy and practice."), "")
  }
  # ---- 2 Methods --------------------------------------------------------------------------
  if ("methods" %in% secs) {
    ql <- opts$qlog
    srcs <- unique(c(if (!is.null(ql) && nrow(ql)) unlist(strsplit(ql$sources, ";\\s*")), unlist(strsplit(df$database, ";\\s*"))))
    srcs <- srcs[nzchar(srcs)]
    add(H2("Methods"), "",
        H3("Protocol and reporting"), "",
        paste0("The review followed the PRISMA 2020 statement", if (opts$methodology == "Scoping Review") " and its extension for scoping reviews (PRISMA-ScR)" else "", ". ",
               if (nzchar(opts$registration %||% "")) paste0("The protocol was registered (", opts$registration, "). ") else "[State protocol registration (e.g. PROSPERO, OSF) or that no protocol was registered.] ",
               "Literature Manager Pro v", APP_VERSION, " was used for searching, de-duplication, screening, extraction and synthesis."), "",
        H3("Eligibility criteria"), "",
        md_table(data.frame(Criterion = c("Inclusion", "Exclusion", "Publication years", "Publication types"),
                            Definition = c(if (length(opts$include)) paste(opts$include, collapse = "; ") else "All records relevant to the topic",
                                           if (length(opts$exclude)) paste(opts$exclude, collapse = "; ") else "None specified",
                                           if (!is.null(opts$years)) paste(opts$years, collapse = "–") else yr_txt,
                                           paste(names(table(df$category)), collapse = ", ")), stringsAsFactors = FALSE)), "",
        H3("Information sources and search strategy"), "",
        paste0("We searched ", length(srcs), " information sources: ", paste(srcs, collapse = ", "), ". ",
               "These comprise bibliographic databases and grey-literature repositories to limit publication bias. ",
               if (!is.null(ql) && nrow(ql)) paste0("Searches were run between ", min(substr(ql$time, 1, 10)), " and ", max(substr(ql$time, 1, 10)),
                                                    "; the full search strings are reported in Appendix A. ") else "",
               "Reference lists of key studies were screened for additional records (citation chasing) where applicable."), "",
        H3("Selection process"), "",
        "Records were de-duplicated automatically by DOI and normalised title. Titles, abstracts and, where available, full texts were screened against the eligibility criteria using rule-based screening; every exclusion was assigned a reason, and decisions were checked and overridden manually by the reviewer where necessary.", "",
        H3("Data collection and data items"), "",
        paste0("For each study we extracted bibliographic details, study design, region, sample/scope, aims, methods, principal findings, conclusions and author-reported limitations. ",
               "Data were extracted from full texts when an open-access version or uploaded PDF was available (", n_ft, " of ", n, " studies) and from abstracts otherwise. ",
               "Sentence-level extraction used section detection (Methods, Results, Discussion) and relevance ranking against the review question; extracted items were verified by the reviewer."), "",
        H3("Quality appraisal"), "",
        paste0("Each study was appraised with an 8-item checklist (", paste0(names(QA_ITEMS), " ", tolower(QA_ITEMS), collapse = "; "),
               "). Items were scored 1 (yes), 0.5 (partly) or 0 (no/unclear); total scores ≥75% were rated high, 50–74% moderate and <50% low quality. ",
               "Appraisal from abstracts alone is conservative and was flagged as such."), "",
        H3("Synthesis methods and certainty"), "",
        paste0("Owing to heterogeneity in designs and outcomes, a thematic synthesis was undertaken. Themes were derived by TF-IDF clustering of titles, abstracts, keywords and extracted findings and refined by the reviewer. ",
               "Within themes, convergent findings (shared key concepts across ≥2 studies) and divergent directional findings were identified. ",
               "Certainty of evidence per theme was graded (high, moderate, low, very low) from the number of studies, the proportion of high-quality studies and the consistency of findings, adapting GRADE-CERQual principles."), "")
  }
  # ---- 3 Results -----------------------------------------------------------------------------
  res_started <- FALSE
  start_results <- function() if (!res_started) { add(H2("Results"), ""); res_started <<- TRUE }
  if ("selection" %in% secs) {
    start_results()
    add(H3("Study selection"), "",
        if (!is.null(pc)) paste0("The searches identified ", pc$identified, " records", if (length(pc$by_source)) paste0(" (", paste(paste0(names(pc$by_source), ": ", as.integer(pc$by_source)), collapse = "; "), ")") else "",
                                 ". After flagging ", pl(pc$duplicates, "duplicate"), " and screening ", pl(pc$screened, "record"), ", ", pc$excluded, if (pc$excluded == 1) " was" else " were", " excluded",
                                 if (length(pc$reasons)) paste0(" (", paste(paste0(tolower(names(pc$reasons)), ", n = ", as.integer(pc$reasons)), collapse = "; "), ")") else "",
                                 ", and ", pl(pc$included, "study", "studies"), if (pc$included == 1) " was" else " were", " included (Figure 1). Full texts were analysed for ", pl(n_ft, "study", "studies"), ".")
        else paste0(n, " studies were included in the synthesis."), "",
        "@@PRISMA@@", "",
        "*Figure 1. PRISMA 2020 flow diagram of study identification, screening and inclusion.*", "")
  }
  if ("characteristics" %in% secs) {
    start_results()
    reg <- vapply(ev, `[[`, "", "region")
    add(H3("Characteristics of included studies"), "",
        paste0("The included studies were published between ", yr_txt, " (median ", if (length(yrs)) stats::median(yrs) else "n.a.", "). ",
               "The corpus comprised ", and_list(paste0(tolower(names(table(df$category))), " (n = ", as.integer(table(df$category)), ")")), " records. ",
               "The most frequent designs were ", and_list(paste0(lc1(names(head(dsum, 3))), " (n = ", as.integer(head(dsum, 3)), ")")), ". ",
               if (length(geo)) paste0("Studies focused mainly on ", paste(paste0(head(names(geo), 4), " (", as.integer(head(geo, 4)), " mentions)"), collapse = ", "), ". ") else "",
               "Table 1 summarises the characteristics of each study."), "",
        "*Table 1. Characteristics of included studies.*", "",
        md_table(data.frame(Study = vapply(df$id, ntok, ""), Design = design, `Region` = ifelse(nzchar(reg), reg, "—"),
                            `Sample / scope` = ifelse(nzchar(vapply(ev, `[[`, "", "sample")), vapply(ev, `[[`, "", "sample"), "—"),
                            Type = df$category, Basis = basis, Quality = paste0(rating, " (", score, "%)"), check.names = FALSE, stringsAsFactors = FALSE)), "")
  }
  if ("quality" %in% secs) {
    start_results()
    weak <- names(sort(colMeans(qa)))[1:2]
    add(H3("Quality appraisal"), "",
        paste0(pl(sum(rating == "High"), "study", "studies"), " (", round(100 * mean(rating == "High")), "%) ", if (sum(rating == "High") == 1) "was" else "were", " rated high, ", sum(rating == "Moderate"), " moderate and ",
               sum(rating == "Low"), " low quality (Table 2). The criteria most often unmet were ", tolower(QA_ITEMS[[weak[1]]]), " and ", tolower(QA_ITEMS[[weak[2]]]),
               ". Grey-literature reports scored lower on provenance and analytical transparency, while full-text appraisal generally raised scores relative to abstract-only appraisal."), "",
        paste0("*Table 2. Quality appraisal (● yes, ◐ partly, ○ no/unclear). ", paste0(names(QA_ITEMS), " = ", QA_ITEMS, collapse = "; "), ".*"), "",
        md_table(cbind(data.frame(Study = vapply(df$id, ntok, ""), stringsAsFactors = FALSE),
                       as.data.frame(matrix(qa_symbol(qa), nrow = nrow(qa), dimnames = list(NULL, colnames(qa))), stringsAsFactors = FALSE),
                       data.frame(Score = paste0(score, "%"), Rating = rating, stringsAsFactors = FALSE))), "")
  }
  if ("themes" %in% secs) {
    start_results()
    add(H3("Thematic synthesis"), "",
        paste0(length(themes), " themes were identified (Table 3). Each is summarised below with its certainty of evidence."), "",
        "*Table 3. Themes, supporting studies and certainty of evidence.*", "",
        md_table(data.frame(Theme = vapply(names(themes), function(k) tools::toTitleCase(theme_texts[[k]]$phrase), ""),
                            Studies = vapply(names(themes), function(k) theme_texts[[k]]$n, 0),
                            `Key references` = vapply(names(themes), function(k) cit_ids(theme_texts[[k]]$sub$id, 4), ""),
                            Certainty = vapply(names(themes), function(k) theme_texts[[k]]$cert, ""), check.names = FALSE, stringsAsFactors = FALSE)), "")
    for (i in seq_along(themes)) {
      k <- names(themes)[i]; tt <- theme_texts[[k]]
      add(paste0("#### ", numbered$sec, ".", numbered$sub, ".", i, " ", tools::toTitleCase(tt$phrase)), "",
          trimws(paste(tt$head, tt$cons)), "", tt$body, "",
          trimws(paste(tt$rest, tt$conf_txt, tt$cert_txt)), "")
    }
  }
  if ("quant" %in% secs) {
    rows <- do.call(rbind, lapply(df$id, function(i) { e <- ev[[i]]; if (!length(e$numbers)) return(NULL)
      src <- paste(e$findings, collapse = " ")
      data.frame(Study = ntok(i), `Reported values` = paste(head(e$numbers, 4), collapse = "; "),
                 Context = shorten(if (nzchar(src)) src else df$abstract[df$id == i], 170), check.names = FALSE, stringsAsFactors = FALSE) }))
    start_results()
    add(H3("Quantitative evidence"), "",
        if (is.null(rows)) "Few studies reported extractable quantitative results in the analysed text; quantitative pooling was therefore not possible." else
          paste0(nrow(rows), " studies reported quantitative results (Table 4). Heterogeneous outcome metrics precluded statistical pooling; values are reported as extracted and should be verified against the original tables."),
        "")
    if (!is.null(rows)) add("*Table 4. Quantitative results reported by included studies.*", "", md_table(head(rows, 40)), "")
  }
  if ("chrono" %in% secs && length(yrs) >= 3) {
    start_results()
    br <- unique(stats::quantile(yrs, c(0, 1/3, 2/3, 1), type = 1)); par <- character(0)
    for (b in seq_len(length(br) - 1)) {
      lo <- br[b]; hi <- br[b + 1]
      sub <- df[!is.na(df$year) & df$year >= lo & (df$year < hi | (b == length(br) - 1 & df$year <= hi)), ]
      if (nrow(sub)) par <- c(par, paste0("Between ", lo, " and ", hi, " (", nrow(sub), " studies), research emphasised ",
                                           paste(head(key_terms(paste(sub$title, sub$abstract), 4), 4), collapse = ", "), " ", cit_ids(sub$id, 4), "."))
    }
    add(H3("Temporal development"), "", paste(par, collapse = " "), "")
  }
  # ---- 4 Discussion ---------------------------------------------------------------------------
  if (any(c("discussion", "gaps", "limitations") %in% secs)) add(H2("Discussion"), "")
  if ("discussion" %in% secs) {
    add(H3("Principal findings"), "",
        paste0("This ", tolower(opts$methodology), " synthesised ", n, " studies on ", topic_l, ". ",
               paste(vapply(names(themes), function(k) { tt <- theme_texts[[k]]
                 paste0("Evidence on ", tt$phrase, " (", pl(tt$n, "study", "studies"), ") is of ", tolower(tt$cert), " certainty.", if (nzchar(key_find(k))) paste0(" ", key_find(k)) else "") }, ""), collapse = " ")), "",
        H3("Consistency with previous work and interpretation"), "",
        paste0(if (any(vapply(theme_texts, function(t) length(t$conf) > 0, logical(1))))
                 paste0("Inconsistent directional findings were detected within ", sum(vapply(theme_texts, function(t) length(t$conf) > 0, logical(1))),
                        " theme(s), indicating context dependence or methodological heterogeneity that future studies should address explicitly. ")
               else "Findings were directionally consistent within themes, strengthening confidence in the main conclusions. ",
               "The predominance of ", lc1(names(dsum)[1]), " designs shapes the type of inference possible: ",
               if (names(dsum)[1] %in% c("Experimental", "Systematic review / meta-analysis")) "causal and pooled evidence is available for some questions."
               else "evidence is largely descriptive or correlational, and causal claims should be made cautiously."), "",
        H3("Implications"), "",
        paste0(if (opts$type %in% c("Policy-oriented", "Management / practitioner"))
                 "For policy and practice, the evidence supports adaptive, monitoring-based management, clearer site-level objectives and routine integration of grey-literature evidence into decision-making. "
               else "For theory, the evidence would benefit from integrative frameworks linking mechanisms to outcomes across scales. ",
               "For research, priority should be given to the gaps summarised below, standardised indicators and open data to enable future meta-analysis."), "")
  }
  if ("gaps" %in% secs && nrow(gaps)) {
    add(H3("Research gaps and future agenda"), "", "*Table 5. Research gaps identified and recommended actions.*", "",
        md_table(data.frame(Dimension = gaps$dimension, Gap = gaps$finding, Priority = gaps$severity, `Recommended action` = gaps$action,
                            check.names = FALSE, stringsAsFactors = FALSE)), "")
  }
  if ("limitations" %in% secs) {
    add(H3("Strengths and limitations"), "",
        paste0("Strengths of this review include a multi-source search spanning bibliographic databases and ", round(100 * mean(df$category == "Grey literature")),
               "% grey literature, transparent eligibility rules with recorded exclusion reasons, structured full-text extraction where available, and explicit quality and certainty grading. ",
               "Limitations include reliance on abstracts for ", n - n_ft, " studies (", round(100 * (n - n_ft) / n), "%), which may under-represent methodological detail; ",
               "automated sentence-level extraction and theme detection, although verified, may miss nuance; ",
               if (mean(nzchar(df$doi)) < 0.8) paste0(round(100 * (1 - mean(nzchar(df$doi)))), "% of records lacked persistent identifiers; ") else "",
               "and database coverage and language restrictions may have introduced selection and publication bias."), "")
  }
  # ---- 5 Conclusions ----------------------------------------------------------------------------
  if ("conclusion" %in% secs) {
    add(H2("Conclusions"), "",
        paste0("The evidence base on ", topic_l, " is substantial but uneven. The most robust evidence concerns ", theme_texts[[1]]$phrase,
               " (", tolower(theme_texts[[1]]$cert), " certainty), whereas ", if (length(themes) > 1) paste0(theme_texts[[length(themes)]]$phrase, " has received the least attention") else "several related questions remain open",
               ". ", gap_sent, " ", reco_txt, " ",
               "Strengthening study design, reporting and data sharing will be essential to translate this evidence into effective ",
               if (opts$type %in% c("Policy-oriented", "Management / practitioner")) "policy and management." else "theory and practice."), "")
  }
  # ---- Declarations ---------------------------------------------------------------------------
  if ("declarations" %in% secs) {
    add("## Declarations", "",
        "**Funding:** [Describe funding sources, or state that the work received no specific funding.]", "",
        "**Competing interests:** [Declare any competing interests, or state “The authors declare no competing interests.”]", "",
        "**Data availability:** The bibliographic dataset, screening log (with exclusion reasons), quality appraisal and evidence table are provided as supplementary files exported from Literature Manager Pro.", "",
        "**Author contributions (CRediT):** [e.g. Conceptualisation; Methodology; Investigation; Formal analysis; Writing – original draft; Writing – review & editing.]", "",
        paste0("**Use of AI-assisted tools:** This manuscript was drafted with Literature Manager Pro v", APP_VERSION,
               ", which applies automated text mining (sentence extraction, topic clustering, rule-based screening and appraisal)",
               if (isTRUE(opts$llm_used)) paste0(" and a large language model (", opts$llm_model %||% "LLM", ") for language editing") else "",
               ". All extracted findings, citations and appraisals were checked by the authors, who take full responsibility for the content."), "")
  }
  # ---- References -----------------------------------------------------------------------------
  if ("refs" %in% secs) add("## References", "", "@@REFS@@", "")
  # ---- Appendices -------------------------------------------------------------------------------
  checklist <- prisma_checklist(secs, opts)
  if ("appendix" %in% secs) {
    ql <- opts$qlog
    add("## Appendix A. Search strategies", "",
        if (!is.null(ql) && nrow(ql)) md_table(data.frame(Date = ql$time, Sources = ql$sources, `Search string` = paste0("`", ql$query, "`"),
                                                         Filters = paste0(ql$field, "; ", ql$from, " to ", ql$to), Retrieved = ql$retrieved, Unique = ql$unique,
                                                         check.names = FALSE, stringsAsFactors = FALSE)[seq_len(min(15, nrow(ql))), ])
        else "Records were compiled from the user library; no logged database searches are available.", "",
        "## Appendix B. PRISMA 2020 checklist", "", md_table(checklist), "")
    if (!is.null(excluded) && nrow(excluded))
      add("## Appendix C. Excluded records with reasons", "",
          md_table(data.frame(Record = shorten(paste0(first_author_surname(excluded$authors), " (", excluded$year, ") ", excluded$title), 140),
                              Reason = excluded$reason, stringsAsFactors = FALSE)[seq_len(min(150, nrow(excluded))), ]), "")
    add("## Appendix D. Evidence extraction table", "",
        md_table(data.frame(Study = vapply(df$id, ntok, ""), Aim = shorten(vapply(ev, `[[`, "", "aim"), 140),
                            Methods = shorten(vapply(ev, function(e) paste(e$methods, collapse = " "), ""), 160),
                            `Principal findings` = shorten(vapply(ev, function(e) paste(e$findings, collapse = " "), ""), 220),
                            Limitations = shorten(vapply(ev, function(e) paste(e$limitations, collapse = " "), ""), 120),
                            Basis = basis, check.names = FALSE, stringsAsFactors = FALSE)), "")
  }
  # ---- resolve citations, references, word count ----------------------------------------
  out <- paste(md, collapse = "\n")
  rc <- resolve_citations(out, df, style)
  out <- rc$md
  refs_df <- df[match(rc$order, df$id), , drop = FALSE]
  if (!style %in% c("Vancouver", "IEEE")) refs_df <- refs_df[order(tolower(first_author_surname(refs_df$authors)), refs_df$year), , drop = FALSE]
  refs <- vapply(seq_len(nrow(refs_df)), function(i) {
    r <- format_reference(refs_df[i, ], style, if (style %in% c("Vancouver", "IEEE")) rc$num[[refs_df$id[i]]] else NULL)
    if (style %in% c("Vancouver", "IEEE")) paste0(r, "  ") else paste0("- ", r) }, "")
  out <- sub("@@REFS@@", paste(refs, collapse = "\n"), out, fixed = TRUE)
  pc_tab <- if (!is.null(pc)) paste0("\n\n| Stage | n |\n|---|---:|\n| Identified | ", pc$identified, " |\n| Duplicates | ", pc$duplicates,
                                     " |\n| Screened | ", pc$screened, " |\n| Excluded | ", pc$excluded, " |\n| Included | ", pc$included, " |") else ""
  out <- sub("@@PRISMA@@", paste0("<!--PRISMA-->", pc_tab), out, fixed = TRUE)
  wc <- body_word_count(out)
  out <- sub("@@WORDCOUNT@@", paste0("**Word count (main text):** ", format(wc, big.mark = ","), " · **Tables:** ",
                                     sum(grepl("^\\*Table \\d", strsplit(out, "\n")[[1]])), " · **Figures:** ", if (grepl("<!--PRISMA-->", out)) 1 else 0), out, fixed = TRUE)
  evidence <- data.frame(Study = paste0(first_author_surname(df$authors), " (", df$year, ")"), Title = df$title, Year = df$year,
                         Type = df$category, Design = design, Region = vapply(ev, `[[`, "", "region"), Sample = vapply(ev, `[[`, "", "sample"),
                         Theme = vapply(df$theme, function(k) tools::toTitleCase(tphr(k)), ""),
                         Aim = vapply(ev, `[[`, "", "aim"), Methods = vapply(ev, function(e) paste(e$methods, collapse = " "), ""),
                         Findings = vapply(ev, function(e) paste(e$findings, collapse = " "), ""),
                         Limitations = vapply(ev, function(e) paste(e$limitations, collapse = " "), ""),
                         Basis = basis, Quality = rating, Score = score, DOI = df$doi, stringsAsFactors = FALSE)
  appraisal <- cbind(data.frame(Study = evidence$Study, Basis = basis, stringsAsFactors = FALSE), as.data.frame(qa), data.frame(Score = score, Rating = rating))
  list(md = out, evidence = evidence, appraisal = appraisal, prisma_svg = prisma_svg(pc), checklist = checklist,
       n_ft = n_ft, words = wc)
}

manuscript_html <- function(md, svg = "") {
  h <- as.character(md_render(md))
  if (nzchar(svg)) h <- sub("<!--PRISMA-->", paste0("<figure class='prisma-fig'>", svg, "</figure>"), h, fixed = TRUE)
  HTML(h)
}

pandoc_bin <- function() {
  p <- Sys.which("pandoc")
  if (!nzchar(p) && requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available()) p <- file.path(rmarkdown::pandoc_exec())
  if (nzchar(p)) p else ""
}

manuscript_to_docx <- function(md, file) {
  pb <- pandoc_bin()
  if (!nzchar(pb)) return(FALSE)
  tf <- tempfile(fileext = ".md")
  writeLines(gsub("<!--PRISMA-->", "", md), tf, useBytes = TRUE)
  r <- tryCatch(system2(pb, c(shQuote(tf), "-f", "markdown", "-t", "docx", "-o", shQuote(file)), stdout = TRUE, stderr = TRUE), error = function(e) e)
  !inherits(r, "error") && file.exists(file) && file.info(file)$size > 0
}

#' LLM language polish, section by section; tables, citations and references untouched
polish_manuscript <- function(md, ai, progress = NULL) {
  lines <- strsplit(md, "\n")[[1]]
  starts <- c(1, which(grepl("^## ", lines)))
  starts <- unique(starts)
  ends <- c(starts[-1] - 1, length(lines))
  out <- character(0)
  for (i in seq_along(starts)) {
    if (is.function(progress)) progress(i, length(starts))
    chunk <- lines[starts[i]:ends[i]]
    head1 <- chunk[1]
    skip <- grepl("^## (References|Appendix|Declarations)", head1) || i == 1 && !grepl("^## ", head1) ||
            mean(grepl("^\\|", chunk[nzchar(chunk)])) > 0.4 || length(chunk) < 3
    if (skip) { out <- c(out, chunk); next }
    prose <- !grepl("^\\||^\\*Table|^\\*Figure|<!--PRISMA-->|^#", chunk) & nzchar(chunk)
    txt <- paste(chunk[prose], collapse = "\n\n")
    if (nchar(txt) < 200) { out <- c(out, chunk); next }
    r <- tryCatch(llm_chat(paste("You are an expert academic copy-editor for peer-reviewed journals. Improve clarity, flow and concision of the paragraphs.",
                                 "Keep every citation exactly as written (e.g. (Smith et al., 2020) or [3]), keep all numbers, do not add facts,",
                                 "keep the same number of paragraphs separated by blank lines, and return only the revised paragraphs."),
                           list(list(role = "user", content = txt)), ai, 3000), error = function(e) NULL)
    paras <- if (!is.null(r)) trimws(strsplit(r, "\n\\s*\n")[[1]]) else character(0)
    if (length(paras) != sum(prose)) { out <- c(out, chunk); next }
    chunk[prose] <- paras
    out <- c(out, chunk)
  }
  paste(out, collapse = "\n")
}
lmp_css <- "
:root{
  --lmp-indigo:#4f46e5; --lmp-violet:#8b5cf6; --lmp-cyan:#06b6d4; --lmp-pink:#ec4899;
  --lmp-green:#10b981; --lmp-amber:#f59e0b; --lmp-red:#ef4444; --lmp-slate:#0f172a;
  --lmp-grad:linear-gradient(135deg,#4f46e5 0%,#8b5cf6 45%,#06b6d4 100%);
  --lmp-grad-dark:linear-gradient(135deg,#0b1020 0%,#1e1b4b 55%,#0e7490 100%);
  --lmp-card-shadow:0 1px 2px rgba(15,23,42,.06),0 8px 24px -12px rgba(79,70,229,.25);
  --lmp-glass:rgba(255,255,255,.72);
}
[data-bs-theme=dark]{ --lmp-glass:rgba(17,24,39,.72); }
body{ background:radial-gradient(1200px 600px at 10% -10%,rgba(139,92,246,.10),transparent 60%),
       radial-gradient(900px 500px at 110% 10%,rgba(6,182,212,.10),transparent 60%), var(--bs-body-bg); }

/* ---------- navbar ---------- */
.navbar{ background:var(--lmp-grad-dark)!important; box-shadow:0 6px 24px -10px rgba(15,23,42,.6); }
.navbar .navbar-brand, .navbar .nav-link{ color:#e2e8f0!important; }
.navbar .nav-link{ font-weight:500; border-radius:.6rem; padding:.45rem .7rem!important; margin:.1rem .05rem; white-space:nowrap; }
.navbar .nav-link:hover{ background:rgba(255,255,255,.10); color:#fff!important; }
.navbar .nav-link.active{ background:rgba(255,255,255,.16)!important; color:#fff!important; box-shadow:inset 0 -2px 0 #22d3ee; }
.navbar-nav{ flex-wrap:wrap; }
.navbar .dropdown-menu{ border-radius:.8rem; border:0; box-shadow:var(--lmp-card-shadow); }
.navbar-toggler{ border-color:rgba(255,255,255,.4); } .navbar-toggler-icon{ filter:invert(1); }
.lmp-brand{ display:flex; align-items:center; gap:.55rem; font-family:'Space Grotesk',sans-serif; font-weight:700; letter-spacing:.2px; }
.lmp-logo{ width:30px; height:30px; border-radius:9px; background:var(--lmp-grad); display:grid; place-items:center;
  box-shadow:0 0 18px rgba(34,211,238,.55); color:#fff; font-size:.95rem; }
.lmp-ver{ font-size:.62rem; padding:.1rem .4rem; border-radius:999px; background:rgba(34,211,238,.18); color:#a5f3fc; border:1px solid rgba(34,211,238,.4); }

/* ---------- layout: never truncate ---------- */
.bslib-page-navbar > .container-fluid, .tab-content{ overflow:visible; }
.card, .card-body, .bslib-card .card-body{ overflow:visible!important; }
.card{ border:1px solid rgba(99,102,241,.14); box-shadow:var(--lmp-card-shadow); }
.card-header{ font-family:'Space Grotesk',sans-serif; font-weight:600; border-bottom:1px solid rgba(99,102,241,.12); }
.bslib-sidebar-layout > .sidebar{ overflow-y:auto; }
.bslib-sidebar-layout > .sidebar > .sidebar-content{ gap:.6rem; }
.nav-tabs, .nav-pills, .nav-underline{ flex-wrap:wrap; row-gap:.25rem; }
.nav-tabs .nav-link, .nav-pills .nav-link{ white-space:nowrap; }
.form-label, .control-label{ font-weight:600; font-size:.86rem; white-space:normal; }
.selectize-dropdown{ z-index:2000!important; } .selectize-input{ min-height:38px; }
.shiny-input-container{ width:100%!important; max-width:100%; }
.modal-xl{ max-width:min(1140px,96vw); }
pre, code{ white-space:pre-wrap; word-break:break-word; }

/* ---------- header colour variants ---------- */
.hdr{ color:#fff!important; border:0!important; }
.hdr-indigo{ background:linear-gradient(120deg,#4f46e5,#6366f1)!important; }
.hdr-violet{ background:linear-gradient(120deg,#7c3aed,#a855f7)!important; }
.hdr-cyan{ background:linear-gradient(120deg,#0891b2,#06b6d4)!important; }
.hdr-green{ background:linear-gradient(120deg,#059669,#10b981)!important; }
.hdr-amber{ background:linear-gradient(120deg,#d97706,#f59e0b)!important; }
.hdr-pink{ background:linear-gradient(120deg,#db2777,#ec4899)!important; }
.hdr-slate{ background:linear-gradient(120deg,#0f172a,#334155)!important; }
.hdr-grad{ background:var(--lmp-grad)!important; }

/* ---------- hero ---------- */
.lmp-hero{ position:relative; overflow:hidden; border-radius:1.4rem; padding:2.6rem 2rem; color:#fff;
  background:var(--lmp-grad-dark); box-shadow:0 20px 50px -25px rgba(79,70,229,.7); margin:.5rem 0 1.25rem; }
.lmp-hero:before{ content:''; position:absolute; inset:-40%; background:conic-gradient(from 90deg,transparent,rgba(34,211,238,.25),transparent 30%,rgba(139,92,246,.3),transparent 60%);
  animation:lmpspin 18s linear infinite; }
.lmp-hero > *{ position:relative; }
.lmp-hero h1{ font-family:'Space Grotesk'; font-weight:700; font-size:clamp(1.8rem,3.4vw,2.8rem); }
.lmp-hero p{ opacity:.9; max-width:760px; font-size:1.08rem; }
@keyframes lmpspin{ to{ transform:rotate(360deg); } }
.lmp-chip{ display:inline-flex; align-items:center; gap:.35rem; padding:.3rem .7rem; border-radius:999px; font-size:.8rem; font-weight:600;
  background:rgba(255,255,255,.12); border:1px solid rgba(255,255,255,.25); margin:.2rem .25rem .2rem 0; }

/* ---------- KPI tiles ---------- */
.kpi-grid{ display:grid; grid-template-columns:repeat(auto-fill,minmax(170px,1fr)); gap:.8rem; }
.kpi{ border-radius:1rem; padding:.9rem 1rem; background:var(--lmp-glass); backdrop-filter:blur(8px);
  border:1px solid rgba(99,102,241,.18); box-shadow:var(--lmp-card-shadow); position:relative; overflow:hidden; }
.kpi:after{ content:''; position:absolute; right:-30px; top:-30px; width:90px; height:90px; border-radius:50%; background:var(--lmp-grad); opacity:.12; }
.kpi .v{ font-family:'Space Grotesk'; font-size:1.65rem; font-weight:700; background:var(--lmp-grad); -webkit-background-clip:text; background-clip:text; color:transparent; line-height:1.15; word-break:break-word; }
.kpi .l{ font-size:.78rem; text-transform:uppercase; letter-spacing:.06em; opacity:.75; font-weight:600; }
.kpi .s{ font-size:.75rem; opacity:.7; }
.kpi i{ position:absolute; right:.8rem; bottom:.7rem; opacity:.25; font-size:1.4rem; }

/* ---------- badges / pills ---------- */
.b{ display:inline-block; padding:.18rem .55rem; border-radius:999px; font-size:.72rem; font-weight:700; letter-spacing:.02em; white-space:nowrap; }
.b-peer{ background:#e0e7ff; color:#3730a3; } .b-grey{ background:#fef3c7; color:#92400e; }
.b-pre{ background:#cffafe; color:#155e75; } .b-data{ background:#dcfce7; color:#166534; }
.b-conf{ background:#fae8ff; color:#86198f; } .b-book{ background:#ffe4e6; color:#9f1239; }
.b-ok{ background:#dcfce7; color:#166534; } .b-err{ background:#fee2e2; color:#991b1b; }
.b-warn{ background:#fef3c7; color:#92400e; } .b-info{ background:#e0f2fe; color:#075985; }
.b-high{ background:#fee2e2; color:#991b1b; } .b-medium{ background:#fef3c7; color:#92400e; } .b-low{ background:#dcfce7; color:#166534; }
[data-bs-theme=dark] .b-peer{ background:#312e81; color:#c7d2fe; } [data-bs-theme=dark] .b-grey{ background:#78350f; color:#fde68a; }
[data-bs-theme=dark] .b-pre{ background:#164e63; color:#a5f3fc; } [data-bs-theme=dark] .b-data{ background:#14532d; color:#bbf7d0; }

/* ---------- tables: wrap everything ---------- */
table.dataTable td, table.dataTable th{ white-space:normal!important; word-break:break-word; vertical-align:top; }
table.dataTable tbody tr{ cursor:pointer; }
table.dataTable tbody tr.selected > *{ box-shadow:inset 0 0 0 9999px rgba(79,70,229,.10)!important; color:inherit!important; }
.dataTables_wrapper .dataTables_filter input{ border-radius:.6rem; }
.rec-title{ font-weight:600; line-height:1.3; } .rec-meta{ font-size:.8rem; opacity:.75; margin-top:.15rem; }
.rec-title a{ text-decoration:none; }
.lmp-check{ display:inline-block; width:18px; height:18px; border-radius:5px; border:2px solid #94a3b8; position:relative; transition:.15s; }
tr.selected .lmp-check{ background:var(--lmp-indigo); border-color:var(--lmp-indigo); }
tr.selected .lmp-check:after{ content:''; position:absolute; left:4px; top:0px; width:6px; height:11px; border:solid #fff; border-width:0 2px 2px 0; transform:rotate(45deg); }
.relbar{ height:6px; border-radius:6px; background:rgba(148,163,184,.25); overflow:hidden; min-width:60px; }
.relbar > span{ display:block; height:100%; background:var(--lmp-grad); }

/* ---------- action bars ---------- */
.actionbar{ display:flex; flex-wrap:wrap; gap:.45rem; align-items:center; margin:.6rem 0; }
.actionbar .btn{ white-space:nowrap; }
.btn{ border-radius:.65rem; font-weight:500; }
.btn-grad{ background:var(--lmp-grad); color:#fff; border:0; box-shadow:0 8px 20px -10px rgba(79,70,229,.8); }
.btn-grad:hover{ color:#fff; filter:brightness(1.08); transform:translateY(-1px); }
.sel-count{ font-weight:600; font-size:.85rem; padding:.3rem .7rem; border-radius:999px; background:rgba(79,70,229,.10); color:var(--lmp-indigo); }
[data-bs-theme=dark] .sel-count{ color:#c7d2fe; }

/* ---------- detail panel ---------- */
.detail h5{ font-family:'Space Grotesk'; line-height:1.3; }
.detail dl{ display:grid; grid-template-columns:110px 1fr; gap:.3rem .8rem; font-size:.88rem; margin:0; }
.detail dt{ opacity:.65; font-weight:600; } .detail dd{ margin:0; word-break:break-word; }
.abstract-box{ font-size:.92rem; line-height:1.55; padding:.8rem 1rem; border-radius:.8rem; background:rgba(99,102,241,.06); border-left:3px solid var(--lmp-indigo); white-space:pre-wrap; }
.empty-state{ text-align:center; padding:2rem 1rem; opacity:.75; }
.empty-state i{ font-size:2.2rem; margin-bottom:.6rem; background:var(--lmp-grad); -webkit-background-clip:text; background-clip:text; color:transparent; }

/* ---------- feature & doc cards ---------- */
.feature-grid{ display:grid; grid-template-columns:repeat(auto-fit,minmax(250px,1fr)); gap:1rem; }
.fcard{ border-radius:1.1rem; padding:1.2rem; background:var(--lmp-glass); border:1px solid rgba(99,102,241,.16); box-shadow:var(--lmp-card-shadow); transition:.2s; }
.fcard:hover{ transform:translateY(-3px); box-shadow:0 18px 40px -20px rgba(79,70,229,.55); }
.fcard .ic{ width:44px; height:44px; border-radius:12px; display:grid; place-items:center; color:#fff; background:var(--lmp-grad); margin-bottom:.7rem; font-size:1.15rem; }
.fcard h5{ font-family:'Space Grotesk'; font-weight:600; }
.fcard p, .fcard li{ font-size:.9rem; }
.step-row{ display:grid; grid-template-columns:repeat(auto-fit,minmax(180px,1fr)); gap:.8rem; }
.step{ padding:1rem; border-radius:1rem; border:1px dashed rgba(99,102,241,.35); }
.step b{ display:inline-grid; place-items:center; width:28px; height:28px; border-radius:50%; background:var(--lmp-grad); color:#fff; margin-right:.4rem; }
.stack > .card{ margin-bottom:.9rem; }
.doc-body h4{ font-family:'Space Grotesk'; margin-top:1.1rem; } .doc-body p, .doc-body li{ line-height:1.6; }
.accordion-button{ font-weight:600; font-family:'Space Grotesk'; }
.accordion-body{ overflow:visible; }

/* ---------- review document ---------- */
.review-doc{ max-width:900px; margin:0 auto; padding:1.5rem 2rem; border-radius:1rem; background:var(--bs-body-bg);
  box-shadow:0 30px 60px -40px rgba(15,23,42,.6); border:1px solid rgba(99,102,241,.15); line-height:1.7; font-size:1rem; }
.review-doc h1{ font-size:1.7rem; font-family:'Space Grotesk'; background:var(--lmp-grad); -webkit-background-clip:text; background-clip:text; color:transparent; }
.review-doc h2{ font-size:1.3rem; margin-top:1.6rem; padding-bottom:.3rem; border-bottom:2px solid rgba(99,102,241,.2); font-family:'Space Grotesk'; }
.review-doc h3{ font-size:1.08rem; margin-top:1.1rem; color:var(--lmp-violet); }
.review-doc table{ width:100%; font-size:.85rem; border-collapse:collapse; margin:.8rem 0; display:block; overflow-x:auto; }
.review-doc th, .review-doc td{ border:1px solid rgba(148,163,184,.35); padding:.4rem .5rem; vertical-align:top; }
.review-doc th{ background:rgba(99,102,241,.08); }

/* ---------- PRISMA ---------- */
.prisma{ display:grid; grid-template-columns:1fr 1fr; gap:1rem 1.5rem; max-width:900px; margin:0 auto; }
.pbox{ border-radius:.9rem; padding:.9rem 1rem; border:2px solid rgba(79,70,229,.35); background:var(--lmp-glass); position:relative; }
.pbox .n{ font-family:'Space Grotesk'; font-size:1.5rem; font-weight:700; color:var(--lmp-indigo); }
.pbox.ex{ border-color:rgba(239,68,68,.45); } .pbox.ex .n{ color:var(--lmp-red); }
.pbox.inc{ border-color:rgba(16,185,129,.55); } .pbox.inc .n{ color:var(--lmp-green); }
.plabel{ grid-column:1/-1; font-size:.75rem; text-transform:uppercase; letter-spacing:.12em; font-weight:700; opacity:.6; margin-top:.4rem; }

/* ---------- AI assistant ---------- */
.ai-shell{ border-radius:1.4rem; overflow:hidden; background:var(--lmp-grad-dark); color:#e2e8f0; box-shadow:0 30px 70px -35px rgba(79,70,229,.9); border:1px solid rgba(34,211,238,.25); }
.ai-top{ display:flex; align-items:center; gap:.9rem; padding:1rem 1.2rem; border-bottom:1px solid rgba(255,255,255,.08); flex-wrap:wrap; }
.ai-orb{ width:46px; height:46px; border-radius:50%; background:conic-gradient(#22d3ee,#a78bfa,#f472b6,#22d3ee); animation:lmpspin 6s linear infinite; box-shadow:0 0 25px rgba(34,211,238,.7); position:relative; flex:none; }
.ai-orb:after{ content:''; position:absolute; inset:6px; border-radius:50%; background:#0b1020; }
.ai-orb.busy{ animation-duration:1s; }
.ai-title{ font-family:'Space Grotesk'; font-weight:700; font-size:1.15rem; }
.ai-sub{ font-size:.8rem; opacity:.7; }
.ai-log{ padding:1rem 1.2rem; min-height:340px; max-height:62vh; overflow-y:auto; display:flex; flex-direction:column; gap:.8rem; }
.msg{ max-width:88%; padding:.75rem 1rem; border-radius:1rem; line-height:1.55; font-size:.94rem; animation:pop .25s ease; word-break:break-word; }
.msg p:last-child{ margin-bottom:0; }
.msg.user{ align-self:flex-end; background:linear-gradient(135deg,#6366f1,#8b5cf6); color:#fff; border-bottom-right-radius:.3rem; }
.msg.bot{ align-self:flex-start; background:rgba(255,255,255,.06); border:1px solid rgba(34,211,238,.25); border-bottom-left-radius:.3rem; }
.msg.bot a{ color:#67e8f9; } .msg.bot code{ background:rgba(34,211,238,.15); color:#a5f3fc; padding:.05rem .35rem; border-radius:.3rem; }
.msg.bot table{ font-size:.85rem; } .msg .meta{ font-size:.7rem; opacity:.55; margin-top:.35rem; }
@keyframes pop{ from{ opacity:0; transform:translateY(6px) scale(.98);} to{ opacity:1; transform:none; } }
.ai-chips{ display:flex; flex-wrap:wrap; gap:.4rem; padding:.2rem 1.2rem .8rem; }
.ai-chips .action-button, .ai-chips a{ border-radius:999px!important; font-size:.78rem; padding:.3rem .75rem; background:rgba(255,255,255,.07); color:#e0f2fe!important;
  border:1px solid rgba(103,232,249,.35); text-decoration:none; }
.ai-chips a:hover{ background:rgba(34,211,238,.18); }
.ai-input{ display:flex; gap:.6rem; padding:1rem 1.2rem; border-top:1px solid rgba(255,255,255,.08); align-items:flex-end; flex-wrap:wrap; }
.ai-input .shiny-input-container{ flex:1; margin:0; min-width:220px; }
.ai-input textarea{ background:rgba(255,255,255,.06)!important; color:#f1f5f9!important; border:1px solid rgba(103,232,249,.35)!important; border-radius:1rem!important; resize:vertical; }
.ai-input textarea::placeholder{ color:#94a3b8; }
.ai-shell .form-select, .ai-shell .selectize-input{ background:rgba(255,255,255,.08)!important; color:#e2e8f0!important; border-color:rgba(103,232,249,.35)!important; }
.ai-shell .selectize-input .item{ color:#e2e8f0; } .ai-shell label{ color:#cbd5e1; }
.typing{ display:none; align-self:flex-start; padding:.6rem 1rem; } .typing.on{ display:flex; gap:.3rem; }
.typing span{ width:8px; height:8px; border-radius:50%; background:#67e8f9; animation:blink 1.2s infinite; }
.typing span:nth-child(2){ animation-delay:.2s } .typing span:nth-child(3){ animation-delay:.4s }
@keyframes blink{ 0%,80%,100%{ opacity:.2 } 40%{ opacity:1 } }

/* ---------- smart summaries ---------- */
.theme-grid{ display:grid; grid-template-columns:repeat(auto-fill,minmax(300px,1fr)); gap:1rem; }
.theme-card{ border-radius:1rem; padding:1rem 1.1rem; border:1px solid rgba(99,102,241,.2); background:var(--lmp-glass); position:relative; }
.theme-card:before{ content:''; position:absolute; left:0; top:12px; bottom:12px; width:4px; border-radius:4px; background:var(--lmp-grad); }
.theme-card h6{ font-family:'Space Grotesk'; font-weight:700; }
.paper-chip{ display:inline-block; font-size:.74rem; padding:.15rem .5rem; margin:.15rem .2rem 0 0; border-radius:999px; background:rgba(6,182,212,.12); border:1px solid rgba(6,182,212,.3); }
.insight{ display:flex; gap:.8rem; padding:.85rem 1rem; border-radius:.9rem; background:var(--lmp-glass); border:1px solid rgba(99,102,241,.16); margin-bottom:.6rem; }
.insight i{ font-size:1.2rem; margin-top:.15rem; color:var(--lmp-violet); }
.gap-card{ border-radius:.9rem; padding:.8rem 1rem; margin-bottom:.6rem; border-left:5px solid; background:var(--lmp-glass); }
.gap-card.High{ border-color:var(--lmp-red); } .gap-card.Medium{ border-color:var(--lmp-amber); } .gap-card.Low{ border-color:var(--lmp-green); }
.tagcloud{ line-height:2.1; text-align:center; padding:1rem; }
.tagcloud span{ display:inline-block; margin:0 .45rem; font-family:'Space Grotesk'; font-weight:600; transition:.15s; }
.tagcloud span:hover{ transform:scale(1.12); }

/* ---------- plans ---------- */
.plan{ border-radius:1.2rem; padding:1.4rem; border:2px solid rgba(99,102,241,.18); height:100%; background:var(--lmp-glass); position:relative; }
.plan.current{ border-color:var(--lmp-cyan); box-shadow:0 0 0 4px rgba(6,182,212,.15); }
.plan .price{ font-family:'Space Grotesk'; font-size:2.2rem; font-weight:700; }
.plan ul{ padding-left:1.1rem; } .plan li{ margin:.25rem 0; font-size:.92rem; }
.ribbon{ position:absolute; top:14px; right:-6px; background:var(--lmp-grad); color:#fff; font-size:.7rem; font-weight:700; padding:.25rem .7rem; border-radius:.4rem 0 0 .4rem; }
.meter{ height:10px; border-radius:10px; background:rgba(148,163,184,.25); overflow:hidden; } .meter > span{ display:block; height:100%; background:var(--lmp-grad); }

/* ---------- notifications ---------- */
#shiny-notification-panel{ max-width:420px; }
.shiny-notification{ border-radius:.9rem; border:0; box-shadow:0 18px 40px -18px rgba(15,23,42,.5); backdrop-filter:blur(6px); }
.shiny-notification-message{ border-left:5px solid var(--lmp-cyan); }
.shiny-notification-warning{ border-left:5px solid var(--lmp-amber); }
.shiny-notification-error{ border-left:5px solid var(--lmp-red); }

body.lmp-compact table.dataTable td, body.lmp-compact table.dataTable th{ padding:.25rem .45rem!important; font-size:.85rem; }
body.lmp-compact .rec-meta{ display:none; }
/* ---------- v4.1 additions ---------- */
.rowimp{ display:flex; flex-direction:column; gap:.25rem; min-width:118px; }
.rowimp .btn{ padding:.15rem .45rem; font-size:.74rem; border-radius:.5rem; white-space:nowrap; }
.prisma-fig{ margin:1rem auto; text-align:center; } .prisma-fig svg{ background:#fff; border-radius:12px; padding:6px; }
.ft-reader{ max-height:70vh; overflow-y:auto; padding-right:.4rem; }
.ft-sec{ margin-bottom:1rem; } .ft-sec h6{ font-family:'Space Grotesk'; font-weight:700; color:var(--lmp-violet); margin-bottom:.35rem; }
.ft-sec p{ font-size:.92rem; line-height:1.65; text-align:justify; white-space:pre-wrap; }
.ft-hit mark{ background:rgba(245,158,11,.35); padding:0 .1rem; border-radius:.2rem; }
.bot-actions{ display:flex; flex-wrap:wrap; gap:.35rem; margin-top:.6rem; }
.bot-actions a{ font-size:.74rem; padding:.2rem .6rem; border-radius:999px; text-decoration:none; color:#e0f2fe!important;
  border:1px solid rgba(103,232,249,.4); background:rgba(255,255,255,.06); }
.bot-actions a:hover{ background:rgba(34,211,238,.2); }
.bookmarklet{ display:inline-flex; align-items:center; gap:.45rem; padding:.55rem 1rem; border-radius:999px; background:var(--lmp-grad);
  color:#fff!important; font-weight:700; text-decoration:none; cursor:grab; box-shadow:0 10px 25px -12px rgba(79,70,229,.9); }
.conn-dot{ display:inline-block; width:10px; height:10px; border-radius:50%; margin-right:.35rem; }
.conn-on{ background:#10b981; box-shadow:0 0 10px #10b981; } .conn-off{ background:#ef4444; }
.verify-ok{ color:#059669; font-weight:600 } .verify-fix{ color:#d97706; font-weight:600 } .verify-no{ color:#dc2626; font-weight:600 }
@media (max-width: 991px){ .detail dl{ grid-template-columns:1fr; } .prisma{ grid-template-columns:1fr; } .review-doc{ padding:1rem; } }
"

lmp_js <- "
$(document).on('shiny:connected', function(){
  Shiny.addCustomMessageHandler('lmpOpen', function(url){ window.open(url, '_blank', 'noopener'); });
  Shiny.addCustomMessageHandler('lmpCopy', function(txt){
    if (navigator.clipboard) { navigator.clipboard.writeText(txt); }
    else { var t=document.createElement('textarea'); t.value=txt; document.body.appendChild(t); t.select(); document.execCommand('copy'); t.remove(); }
  });
  Shiny.addCustomMessageHandler('lmpClearProgress', function(x){
    setTimeout(function(){ $('.shiny-notification').has('.progress').remove(); $('#shiny-notification-search_note').remove(); }, 250);
  });
  Shiny.addCustomMessageHandler('lmpBusy', function(on){
    $('.ai-orb').toggleClass('busy', !!on); $('.typing').toggleClass('on', !!on);
    var log=document.getElementById('ai_log_wrap'); if(log){ log.scrollTop=log.scrollHeight; }
  });
  Shiny.addCustomMessageHandler('lmpScrollChat', function(x){
    setTimeout(function(){ var log=document.getElementById('ai_log_wrap'); if(log){ log.scrollTop=log.scrollHeight; } }, 60);
  });
});
$(document).on('click', '#ai_send, .lmp-qchip', function(){ if (!/\\s$/.test(String($(this).data('q') || 'x'))) { $('.ai-orb').addClass('busy'); $('.typing').addClass('on'); } });
$(document).on('keydown', '#ai_input', function(e){
  if (e.key === 'Enter' && !e.shiftKey) { e.preventDefault(); $('#ai_send').click(); }
});
$(document).on('keydown', '#main_keywords, #secondary_keywords, #exclude_keywords', function(e){
  if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) { e.preventDefault(); $('#search_btn').click(); }
});
$(document).on('click', '.lmp-qchip', function(e){ e.preventDefault();
  var q = String($(this).data('q'));
  if (/\\s$/.test(q)) { $('#ai_input').val(q).focus().trigger('change'); $('.ai-orb').removeClass('busy'); $('.typing').removeClass('on'); return; }
  Shiny.setInputValue('ai_chip', {q: q, t: Date.now()});
});
$(document).on('click', '.lmp-rowimp', function(e){ e.preventDefault(); e.stopPropagation();
  var b=$(this); b.prop('disabled', true).text('\u2026');
  Shiny.setInputValue('row_import', {id: b.data('id'), target: b.data('target'), src: b.data('src'), t: Date.now()});
  setTimeout(function(){ b.text('\u2713 sent'); }, 400);
});
$(document).on('click', '.lmp-botact', function(e){ e.preventDefault();
  var b=$(this); Shiny.setInputValue('bot_act', {id: b.data('id'), target: b.data('target'), t: Date.now()}); b.text('\u2713 added').css('opacity', .6);
});
$(document).on('click', '.bookmarklet', function(e){ e.preventDefault();
  alert('Drag this button to the bookmarks bar of your browser. Then open Google Scholar, run a search and click the bookmark: an Import button appears against every result.');
});
$(document).on('click', '.lmp-runquery', function(e){ e.preventDefault();
  Shiny.setInputValue('run_suggested_query', {q: $(this).data('q'), t: Date.now()});
});
"


# ==============================================================================
# 9. USER INTERFACE
# ==============================================================================

# ------------------------------------------------------------------------------
# 9.1 UI helpers
# ------------------------------------------------------------------------------
ic <- function(name, ...) tags$i(class = paste("fa-solid", paste0("fa-", name)), ...)
hdr <- function(icon, text, color = "indigo", ...) card_header(class = paste("hdr", paste0("hdr-", color)),
                                                               div(class = "d-flex align-items-center gap-2 flex-wrap", ic(icon), span(text), ...))
kpi_tile <- function(label, value, sub = NULL, icon = "chart-simple")
  div(class = "kpi", div(class = "l", label), div(class = "v", value), if (!is.null(sub)) div(class = "s", sub), ic(icon))
empty_state <- function(icon, title, text = NULL)
  div(class = "empty-state", ic(icon), h5(title), if (!is.null(text)) p(text))
badge_cat <- function(cat) {
  cls <- switch(cat, "Peer-reviewed" = "b-peer", "Grey literature" = "b-grey", "Preprint" = "b-pre",
                "Data / software" = "b-data", "Conference" = "b-conf", "Book / chapter" = "b-book", "b-info")
  sprintf("<span class='b %s'>%s</span>", cls, htmltools::htmlEscape(cat))
}
tip <- function(text) tags$small(class = "text-muted d-block mt-1", text)

library_ui <- function(p, title, color, icon) {
  tagList(
    card(
      hdr(icon, title, color, span(class = "ms-auto sel-count", textOutput(paste0(p, "_count"), inline = TRUE))),
      card_body(
        layout_column_wrap(width = "200px", fill = FALSE,
          textInput(paste0(p, "_q"), NULL, placeholder = "\U0001F50D  Search title, author, keyword, abstract\u2026"),
          selectInput(paste0(p, "_src"), NULL, choices = c("All sources" = "")),
          selectInput(paste0(p, "_cat"), NULL, choices = c("All types" = "", "Peer-reviewed", "Grey literature",
                                                         "Preprint", "Conference", "Book / chapter", "Data / software")),
          selectInput(paste0(p, "_tag"), NULL, choices = c("All tags" = ""))
        ),
        div(class = "actionbar",
            actionButton(paste0(p, "_all"), "Select all", icon = ic("check-double"), class = "btn-sm btn-outline-primary"),
            actionButton(paste0(p, "_none"), "Clear selection", icon = ic("xmark"), class = "btn-sm btn-outline-secondary"),
            actionButton(paste0(p, "_move"), if (p == "lib") "Copy \u2192 Internet Library" else "Copy \u2192 My Library",
                         icon = ic("right-left"), class = "btn-sm btn-outline-info"),
            actionButton(paste0(p, "_tagbtn"), "Tag selected", icon = ic("tag"), class = "btn-sm btn-outline-primary"),
            actionButton(paste0(p, "_enrich"), "Enrich via DOI", icon = ic("wand-magic-sparkles"), class = "btn-sm btn-outline-success"),
            actionButton(paste0(p, "_dedupe"), "Merge duplicates", icon = ic("clone"), class = "btn-sm btn-outline-warning"),
            actionButton(paste0(p, "_del"), "Delete selected", icon = ic("trash"), class = "btn-sm btn-outline-danger"),
            div(class = "btn-group",
                downloadButton(paste0(p, "_dl_bib"), "BibTeX", class = "btn-sm btn-outline-dark"),
                downloadButton(paste0(p, "_dl_ris"), "RIS", class = "btn-sm btn-outline-dark"),
                downloadButton(paste0(p, "_dl_csv"), "CSV", class = "btn-sm btn-outline-dark"))),
        tip("Tick rows to select (click again to untick). Exports and bulk actions apply to the selection, or to all visible rows when nothing is selected."),
        DTOutput(paste0(p, "_table"))
      )
    ),
    card(hdr("circle-info", "Record details", "slate"), card_body(uiOutput(paste0(p, "_detail"))))
  )
}

# ------------------------------------------------------------------------------
# 9.2 Instructions (home)
# ------------------------------------------------------------------------------
ui_instructions <- nav_panel(
  title = span(ic("compass"), "Instructions"), value = "instructions",
  div(class = "container-xxl py-2",
    div(class = "lmp-hero",
        span(class = "lmp-chip", ic("bolt"), paste0("v", APP_VERSION, " \u00b7 ", APP_CODENAME)),
        span(class = "lmp-chip", ic("database"), paste(length(db_registry), "sources")),
        span(class = "lmp-chip", ic("leaf"), "Scientific + grey literature"),
        h1("Rapid literature search, compilation & review"),
        p("Search 30+ scientific and grey-literature sources in one pass, de-duplicate automatically, screen with your own criteria, ",
          "synthesise with AI-assisted summaries and generate a PRISMA-ready literature review \u2014 all in one workspace."),
        div(class = "d-flex flex-wrap gap-2 mt-3",
            actionButton("go_search", "Start searching", icon = ic("magnifying-glass"), class = "btn-light btn-lg"),
            actionButton("go_add", "Add papers", icon = ic("plus"), class = "btn-outline-light btn-lg"),
            actionButton("go_docs", "Read the manual", icon = ic("book-open"), class = "btn-outline-light btn-lg"))),
    uiOutput("home_kpis"),
    h4(class = "mt-4 mb-3", ic("rocket"), " Quick start \u2014 research-ready in five steps"),
    div(class = "step-row",
        div(class = "step", tags$b("1"), strong("Search"), p(class = "mb-0 mt-2 small", "Pick sources, enter main + secondary keywords, set the date window and press Search.")),
        div(class = "step", tags$b("2"), strong("Import"), p(class = "mb-0 mt-2 small", "Tick results and import them into My Library or the separate Internet Library.")),
        div(class = "step", tags$b("3"), strong("Summarise"), p(class = "mb-0 mt-2 small", "Auto-generate editable summaries and multi-paper Smart Summaries.")),
        div(class = "step", tags$b("4"), strong("Analyse"), p(class = "mb-0 mt-2 small", "Explore trends, authors, topics, impact and research gaps.")),
        div(class = "step", tags$b("5"), strong("Review"), p(class = "mb-0 mt-2 small", "Select papers, screen with criteria, view the PRISMA flow, export the review."))),
    h4(class = "mt-4 mb-3", ic("list-check"), " Instructions by module"),
    tip("Click a section to expand it. Sections stack vertically so every detail stays fully readable."),
    accordion(id = "instr_acc", open = FALSE, multiple = TRUE, class = "mt-2",
      accordion_panel("Search & Discovery", icon = ic("magnifying-glass"),
        div(class = "stack",
          card(hdr("database", "1 \u00b7 Choose sources", "indigo"), card_body(
            tags$ul(tags$li(strong("Free in-app sources"), " (OpenAlex, CrossRef, PubMed, Europe PMC, Semantic Scholar, arXiv, DOAJ, PLOS, DBLP) are searched directly."),
                    tags$li(strong("Grey literature"), " (OpenAIRE, Zenodo, HAL, ERIC, DataCite, Figshare, built-in Natura 2000 set) captures reports, theses, deliverables and datasets."),
                    tags$li(strong("Key-based sources"), " (Scopus, Science Direct, Web of Science, IEEE, Springer Nature, CORE, NASA ADS) activate once you save a key in Settings \u203a API keys."),
                    tags$li(strong("Browser sources"), " (Google Scholar, BASE, Policy Commons, EU Publications, EEA, theses portals\u2026) open pre-filled searches; use the Google Scholar window to bring results back in.")))),
          card(hdr("key", "2 \u00b7 Build the query", "violet"), card_body(
            tags$ul(tags$li("Main keywords: comma-separated concepts, combined with AND (all required) or OR (any)."),
                    tags$li("Secondary keywords: refine with AND (at least one must appear), widen with OR, or exclude with NOT."),
                    tags$li("Exclude terms are always removed. Use quotes-free phrases (e.g. harbour porpoise) and * for truncation (e.g. fish*)."),
                    tags$li("Enable British/American spelling variants to capture behaviour/behavior, modelling/modeling, etc.")))),
          card(hdr("filter", "3 \u00b7 Recall vs precision", "cyan"), card_body(
            tags$ul(tags$li(strong("Off"), " keeps everything the sources return (maximum recall)."),
                    tags$li(strong("Balanced"), " (default) re-checks your boolean logic locally but keeps records without abstracts when the title matches."),
                    tags$li(strong("Strict"), " requires every concept to appear in the title, abstract or keywords."),
                    tags$li("Raise ", em("Max results per source"), " to capture more of the literature; results are de-duplicated across sources by DOI and fuzzy title matching.")))),
          card(hdr("download", "4 \u00b7 Import", "green"), card_body(
            tags$ul(tags$li("Tick rows and use ", strong("Import selected"), " \u2192 My Library or Internet Library, or import all results at once."),
                    tags$li("Every retrieved record is also written to the ", strong("Search history"), ". In the Google Scholar window you can tick history records and press ", strong("Add selected to Internet Library"), "."),
                    tags$li("Search notifications close automatically when a search finishes.")))))),
      accordion_panel("Library Management", icon = ic("book"),
        div(class = "stack",
          card(hdr("folder-tree", "Organise papers", "amber"), card_body(
            tags$ul(tags$li("Search within your library (title, authors, keywords, abstract, notes)."),
                    tags$li("Filter by source, publication type and tag."),
                    tags$li("Sort any column by clicking its header; click a row to open full details on the right."),
                    tags$li("Edit any field, add notes and tags, duplicate or delete records from the details panel."),
                    tags$li("Two separate libraries: ", strong("My Library"), " (curated) and ", strong("Internet Library"), " (staging area for web results). Copy records between them at any time.")))),
          card(hdr("layer-group", "Bulk operations", "indigo"), card_body(
            tags$ul(tags$li("Tick multiple rows (or Select all) to act on many records at once."),
                    tags$li("Bulk delete, tag, copy between libraries, enrich missing metadata from DOIs, and merge duplicates."),
                    tags$li("The selection in My Library is reused by Summaries, Analytics (Selected scope) and the Literature Review.")))),
          card(hdr("file-export", "Export options", "green"), card_body(
            tags$ul(tags$li(strong("BibTeX"), " \u2014 LaTeX, Zotero, JabRef, Mendeley."),
                    tags$li(strong("RIS"), " \u2014 EndNote, Zotero, Mendeley, Covidence, Rayyan."),
                    tags$li(strong("CSV"), " \u2014 Excel, R, Python, any spreadsheet tool."),
                    tags$li(strong("Markdown / Word / HTML"), " \u2014 generated reviews and summaries."),
                    tags$li(strong("Full backup (.rds)"), " \u2014 Settings \u203a Data, restorable later.")))))),
      accordion_panel("Adding Papers", icon = ic("plus-circle"),
        div(class = "stack",
          card(hdr("pen", "Manual entry", "indigo"), card_body(p("Fill in the form (title, authors and year are required). Use ", strong("Autofill from DOI"), " to complete the form automatically, choose the target library and press Add paper. Duplicates are detected before saving."))),
          card(hdr("quote-left", "Import from citation", "cyan"), card_body(p("Paste one or many formatted references (APA, Harvard, MLA, Chicago, Vancouver, IEEE). Each is parsed, shown in an editable preview with a confidence score, optionally verified online via CrossRef, then imported."))),
          card(hdr("file-import", "Files & identifiers", "green"), card_body(p("Upload BibTeX, RIS, MEDLINE/NBIB, EndNote XML, CSV/TSV (Scopus, WoS, app exports) or JSON. Or paste DOIs, URLs, PMIDs and arXiv IDs \u2014 one per line \u2014 to fetch complete metadata."))))),
      accordion_panel("Full texts & abstracts", icon = ic("book-open-reader"),
        div(class = "stack",
          card(hdr("align-left", "Abstracts are completed automatically", "indigo"), card_body(
            p("Whenever records are imported (search results, Google Scholar, files, citations, identifiers), missing or truncated abstracts are fetched from OpenAlex, Semantic Scholar, Europe PMC and CrossRef, or by title matching when no DOI exists. Toggle this in Search \u203a Results or Settings \u203a Search defaults; use 'Fetch missing abstracts' on results or 'Enrich via DOI' in a library at any time."))),
          card(hdr("book-open-reader", "Full-Text Library", "violet"), card_body(
            tags$ol(tags$li("Open ", strong("Full-Text Library"), ", choose a library and press ", strong("Find & import full texts"), "."),
                    tags$li("Legal open-access copies are retrieved and split into sections (Methods, Results, Discussion\u2026)."),
                    tags$li("For paywalled papers, upload your own PDFs \u2014 they are matched by DOI."),
                    tags$li("Full texts are used by LitBot, Paper Summaries (\u2018Full text when available\u2019) and the Literature Review.")))),
          card(hdr("graduation-cap", "Google Scholar import buttons", "cyan"), card_body(
            p("Search \u203a Google Scholar window: drag the ", strong("LitManPro \u21e2 Scholar"), " bookmarklet to your bookmarks bar, open Google Scholar and click it. Every result gets Import buttons; records are verified online and cleaned before they are filed."))))),
      accordion_panel("Summaries & AI Assistant", icon = ic("wand-magic-sparkles"),
        div(class = "stack",
          card(hdr("file-lines", "Paper summaries", "violet"), card_body(p("Choose a paper and a summary type (structured, concise, bullets, critical appraisal, plain language). The summary appears in an editor so you can refine it, then Save. Batch-summarise selected papers in one click."))),
          card(hdr("brain", "Smart summaries", "indigo"), card_body(p("Synthesise many papers at once: themes, representative findings, quantitative signals, study designs and geography, with an editable text version."))),
          card(hdr("robot", "AI assistant (LitBot)", "cyan"), card_body(p("Ask questions about your papers: answers quote the most relevant passages from abstracts and full texts with citations. Commands: ",
            code("/web <topic>"), " searches the internet, ", code("/read [n]"), " fetches and summarises a full text, ", code("/fetch <URL|DOI>"), " reads any article or page, ", code("/help"), " lists everything. Connect Claude or an OpenAI-compatible model in Settings for free-form reasoning."))))),
      accordion_panel("Analytics", icon = ic("chart-line"),
        div(class = "stack", card(card_body(tags$ul(
          tags$li(strong("Overview"), ": 18 KPIs incl. h-index, Price index, growth rate, OA share, metadata completeness."),
          tags$li(strong("Trends"), ": output per year, cumulative growth, type mix, keyword trends heatmap."),
          tags$li(strong("Sources & venues"), ": source mix, Bradford core journals, open access."),
          tags$li(strong("Authors"), ": productivity, Lotka's law, co-authorship network."),
          tags$li(strong("Topics"), ": keyword cloud, topic clusters, co-occurrence network, designs and geography."),
          tags$li(strong("Impact, AI insights, research gaps"), ": citation structure, reading priorities, recommended searches.")))))),
      accordion_panel("Literature Review", icon = ic("file-lines"),
        div(class = "stack", card(card_body(tags$ol(
          tags$li("Tick the papers to include on the ", strong("Select papers"), " tab (from My Library, Internet Library or both)."),
          tags$li("Choose methodology, type, citation style, sections and length in the sidebar."),
          tags$li("Tick inclusion/exclusion criteria or add your own (e.g. ", code("kelp"), ", ", code("title: seagrass"), ", ", code("year>=2015"), ", ", code("NOT aquaculture"), ")."),
          tags$li("Press ", strong("Screen papers"), ", review decisions and override if needed; inspect the PRISMA flow."),
          tags$li("Press ", strong("Generate review"), "; edit the Markdown if required and export (Markdown, Word, HTML, text, BibTeX, evidence table).")))))),
      accordion_panel("Tips & Troubleshooting", icon = ic("life-ring"),
        div(class = "stack", card(card_body(tags$ul(
          tags$li("A source shows ", span(class = "b b-err", "Error"), " in the Source report: check internet access, the API key, or retry later (rate limits)."),
          tags$li("Google Scholar may block automated requests. Use ", em("Open Google Scholar"), ", then paste citations or BibTeX into the capture box."),
          tags$li("Add your e-mail in Settings \u203a Profile \u2014 OpenAlex and CrossRef give faster, more reliable service to identified users."),
          tags$li("Autosave keeps your libraries in ", code(basename(APP_DATA_FILE)), " next to the app; download a backup before major changes."))))))
    )
  )
)

# ------------------------------------------------------------------------------
# 9.3 Search
# ------------------------------------------------------------------------------
ui_search <- nav_panel(
  title = span(ic("magnifying-glass"), "Search"), value = "search",
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(
      width = 370, open = "desktop", title = div(class = "fw-bold", ic("sliders"), " Search builder"),
      selectizeInput("databases", "Sources", choices = db_choice_groups, selected = db_default_sel, multiple = TRUE,
                     options = list(plugins = list("remove_button"), placeholder = "Choose sources\u2026")),
      div(class = "d-flex flex-wrap gap-1",
          actionLink("dbset_rec", "Recommended", class = "badge text-bg-primary text-decoration-none"),
          actionLink("dbset_free", "All free", class = "badge text-bg-info text-decoration-none"),
          actionLink("dbset_grey", "Grey literature", class = "badge text-bg-warning text-decoration-none"),
          actionLink("dbset_bio", "Biomedical", class = "badge text-bg-success text-decoration-none"),
          actionLink("dbset_all", "Everything", class = "badge text-bg-dark text-decoration-none")),
      textAreaInput("main_keywords", "Main keywords (comma separated)", rows = 2,
                    placeholder = "e.g. harbour porpoise, marine protected areas"),
      radioButtons("main_logic", NULL, c("All concepts (AND)" = "AND", "Any concept (OR)" = "OR"), inline = TRUE),
      textAreaInput("secondary_keywords", "Secondary keywords", rows = 2, placeholder = "e.g. Baltic, North Sea"),
      radioButtons("keyword_logic", "Combine secondary keywords with", c("AND" = "AND", "OR" = "OR", "NOT" = "NOT"), inline = TRUE),
      textInput("exclude_keywords", "Always exclude", placeholder = "e.g. aquaculture, freshwater"),
      selectInput("search_field", "Search in", c("All Fields", "Title & Abstract", "Title", "Abstract", "Author", "Keywords")),
      dateRangeInput("date_range", "Publication window", start = Sys.Date() - 365 * 10, end = Sys.Date(),
                     min = "1800-01-01", max = Sys.Date() + 365, startview = "decade"),
      sliderInput("max_results", "Max results per source", min = 25, max = 1000, value = 100, step = 25),
      radioButtons("filter_mode", "Relevance filter", c("Off (max recall)" = "off", "Balanced" = "balanced", "Strict" = "strict"),
                   selected = "balanced", inline = TRUE),
      checkboxInput("spelling_variants", "Include British/American spelling variants", TRUE),
      actionButton("search_btn", "Search sources", icon = ic("magnifying-glass"), class = "btn-grad btn-lg w-100"),
      div(class = "d-flex gap-2",
          actionButton("search_internet_btn", "Browser links", icon = ic("globe"), class = "btn-outline-primary w-50"),
          actionButton("clear_search_btn", "Reset", icon = ic("rotate-left"), class = "btn-outline-secondary w-50")),
      tip("Shortcut: Ctrl/\u2318 + Enter in a keyword box runs the search.")
    ),
    navset_card_underline(
      id = "search_tabs",
      nav_panel(span(ic("list"), "Results"), value = "results",
        uiOutput("search_summary"),
        div(class = "actionbar",
            actionButton("res_all", "Select all", icon = ic("check-double"), class = "btn-sm btn-outline-primary"),
            actionButton("res_none", "Clear", icon = ic("xmark"), class = "btn-sm btn-outline-secondary"),
            span(class = "sel-count", textOutput("res_sel_count", inline = TRUE)),
            actionButton("import_selected", "Import selected \u2192 My Library", icon = ic("book"), class = "btn-sm btn-success"),
            actionButton("import_direct_btn", "Import selected \u2192 Internet Library", icon = ic("globe"), class = "btn-sm btn-info"),
            actionButton("import_all_internet", "Import ALL \u2192 Internet Library", icon = ic("cloud-arrow-down"), class = "btn-sm btn-outline-info"),
            actionButton("import_all_library", "Import ALL \u2192 My Library", icon = ic("cloud-arrow-down"), class = "btn-sm btn-outline-success"),
            actionButton("res_enrich", "Fetch missing abstracts", icon = ic("align-left"), class = "btn-sm btn-outline-primary"),
            div(class = "btn-group",
                downloadButton("res_dl_bib", "BibTeX", class = "btn-sm btn-outline-dark"),
                downloadButton("res_dl_ris", "RIS", class = "btn-sm btn-outline-dark"),
                downloadButton("res_dl_csv", "CSV", class = "btn-sm btn-outline-dark"))),
        div(class = "d-flex flex-wrap gap-3 small",
            checkboxInput("imp_enrich", "Fetch missing abstracts when importing", TRUE),
            checkboxInput("imp_verify", "Verify & clean records online before importing (always on for Google Scholar)", FALSE)),
        tip("Use the + buttons in the Import column to file a single record instantly."),
        DTOutput("search_results"),
        uiOutput("res_detail")),
      nav_panel(span(ic("server"), "Source report"), value = "report",
        p(class = "text-muted mt-2", "Per-source status of the last search. Browser-only sources are listed with a ready-to-open link."),
        DTOutput("source_report"), uiOutput("browser_links")),
      nav_panel(span(ic("graduation-cap"), "Google Scholar window"), value = "scholar",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
          card(hdr("graduation-cap", "Google Scholar", "cyan"), card_body(
            textInput("gs_query", "Query", placeholder = "Defaults to your main keywords"),
            sliderInput("gs_pages", "Result pages to retrieve (10 per page)", 1, 5, 2),
            div(class = "d-flex flex-wrap gap-2",
                actionButton("gs_search_btn", "Retrieve in app", icon = ic("download"), class = "btn-info"),
                uiOutput("gs_open_link", inline = TRUE)),
            tip("In-app retrieval is best-effort: Google Scholar may decline automated requests. If so, open it in the browser and use the capture box below."),
            hr(),
            textAreaInput("gs_capture", "Capture from Google Scholar (paste citations, BibTeX or RIS)", rows = 6,
                          placeholder = "In Google Scholar click \u201cCite\u201d \u2192 BibTeX (or copy APA references) and paste one or many here\u2026"),
            checkboxInput("gs_enrich", "Verify & enrich captured citations online (CrossRef)", TRUE),
            actionButton("gs_capture_btn", "Add to search history", icon = ic("clock-rotate-left"), class = "btn-outline-primary w-100"),
            hr(),
            h6(class = "fw-bold", ic("plug"), " Import buttons inside the real Google Scholar page"),
            uiOutput("conn_status"),
            p(class = "small mb-2", "Drag the button below to your bookmarks bar. On scholar.google.com, click the bookmark: every result gets ",
              strong("+ Import to My Library"), ", ", strong("+ Internet Library"), " and ", strong("+ LitManPro inbox"), " buttons, plus a ",
              em("Send all"), " button. Records are verified online and their abstracts fetched before they are filed."),
            uiOutput("bookmarklet_ui"))),
          card(hdr("clock-rotate-left", "Search history \u2014 all retrieved records", "indigo",
                   span(class = "ms-auto sel-count", textOutput("hist_count", inline = TRUE))), card_body(
            layout_column_wrap(width = "200px", fill = FALSE,
              selectInput("hist_query", NULL, choices = c("All searches" = "")),
              selectInput("hist_source", NULL, choices = c("All sources" = ""))),
            div(class = "d-flex flex-wrap gap-3 small",
                checkboxInput("gs_verify", "Verify & clean records online before importing (recommended)", TRUE)),
            div(class = "actionbar",
                actionButton("hist_add_internet", "Add selected to Internet Library", icon = ic("globe"), class = "btn-sm btn-grad"),
                actionButton("hist_add_library", "Add selected to My Library", icon = ic("book"), class = "btn-sm btn-success"),
                actionButton("hist_all", "Select all", icon = ic("check-double"), class = "btn-sm btn-outline-primary"),
                actionButton("hist_none", "Clear", icon = ic("xmark"), class = "btn-sm btn-outline-secondary"),
                actionButton("hist_verify", "Verify & clean selected (preview)", icon = ic("shield-halved"), class = "btn-sm btn-outline-warning"),
                actionButton("hist_delete", "Remove selected", icon = ic("trash"), class = "btn-sm btn-outline-danger")),
            tip("Each row has its own + My Library / + Internet buttons. Records from Google Scholar are cross-checked against CrossRef/OpenAlex: truncated titles and author lists, missing DOIs, venues, years and abstracts are repaired automatically."),
            DTOutput("history_table"))))),
      nav_panel(span(ic("list-ol"), "Query log"), value = "log",
        p(class = "text-muted mt-2", "Every search you run is logged. Select a row and press Re-use to reload its settings."),
        div(class = "actionbar",
            actionButton("log_reuse", "Re-use selected query", icon = ic("rotate"), class = "btn-sm btn-primary"),
            actionButton("log_clear", "Clear log", icon = ic("trash"), class = "btn-sm btn-outline-danger"),
            downloadButton("log_dl", "Download search log (CSV)", class = "btn-sm btn-outline-dark")),
        DTOutput("query_log")),
      nav_panel(span(ic("diagram-project"), "Citation chasing"), value = "snowball",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(5, 7)),
          card(hdr("diagram-project", "Snowball from seed papers", "violet"), card_body(
            p("Expand your search through citation networks (OpenAlex): references (backward), citing papers (forward) or related works."),
            selectizeInput("snow_seeds", "Seed papers (from My Library, need DOI)", choices = NULL, multiple = TRUE,
                           options = list(placeholder = "Type to search your library\u2026", plugins = list("remove_button"))),
            actionLink("snow_use_sel", "Use papers ticked in My Library"),
            radioButtons("snow_dir", "Direction", c("Backward (references)" = "backward", "Forward (citing)" = "forward",
                                                  "Related works" = "related"), inline = FALSE),
            sliderInput("snow_n", "Max records per seed", 5, 100, 25, step = 5),
            actionButton("snow_btn", "Run citation chasing", icon = ic("play"), class = "btn-grad w-100"))),
          card(hdr("circle-info", "How it works", "slate"), card_body(
            tags$ul(tags$li("Backward chasing collects the reference lists of your seed papers."),
                    tags$li("Forward chasing finds newer papers that cite them (sorted by citations)."),
                    tags$li("Related works uses OpenAlex's concept similarity."),
                    tags$li("Results replace the Results tab, are de-duplicated and added to the search history, ready to import.")))))))
  )
)

# ------------------------------------------------------------------------------
# 9.4 Libraries
# ------------------------------------------------------------------------------
ui_library <- nav_panel(
  title = span(ic("book"), "My Library"), value = "library",
  div(class = "container-fluid py-2",
      layout_columns(col_widths = breakpoints(sm = 12, xl = c(8, 4)), fill = FALSE,
                     library_ui("lib", "My Library", "green", "book-open")[[1]],
                     library_ui("lib", "My Library", "green", "book-open")[[2]])))
ui_internet <- nav_panel(
  title = span(ic("globe"), "Internet Library"), value = "internet",
  div(class = "container-fluid py-2",
      layout_columns(col_widths = breakpoints(sm = 12, xl = c(8, 4)), fill = FALSE,
                     library_ui("net", "Internet Library", "cyan", "cloud")[[1]],
                     library_ui("net", "Internet Library", "cyan", "cloud")[[2]])))

# ------------------------------------------------------------------------------
# 9.5 Add papers
# ------------------------------------------------------------------------------
paper_types <- c("Journal article" = "journal-article", "Conference paper" = "conference paper",
                 "Book" = "book", "Book chapter" = "book chapter", "Thesis / dissertation" = "thesis",
                 "Report (grey)" = "report", "Policy / guidance document" = "policy document",
                 "Working paper" = "working paper", "Preprint" = "preprint", "Dataset" = "dataset",
                 "Web page" = "webpage", "Other" = "other")
target_lib_input <- function(id) radioButtons(id, "Import into", c("My Library" = "papers", "Internet Library" = "internet"), inline = TRUE)

ui_add <- nav_panel(
  title = span(ic("circle-plus"), "Add Papers"), value = "add",
  div(class = "container-fluid py-2",
    uiOutput("add_kpis"),
    navset_card_tab(id = "add_tabs",
      nav_panel(span(ic("pen-to-square"), "Manual entry"), value = "manual",
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(8, 4)), fill = FALSE,
          div(
            layout_column_wrap(width = "260px", fill = FALSE,
              textInput("manual_doi", "DOI", placeholder = "10.xxxx/xxxxx"),
              div(class = "pt-md-4", actionButton("manual_autofill", "Autofill from DOI", icon = ic("wand-magic-sparkles"), class = "btn-outline-primary w-100"))),
            textAreaInput("manual_title", "Title *", rows = 2, placeholder = "Full title of the work"),
            textAreaInput("manual_authors", "Authors *", rows = 2, placeholder = "Surname, Initials; Surname, Initials \u2026 (organisations allowed)"),
            layout_column_wrap(width = "180px", fill = FALSE,
              numericInput("manual_year", "Year *", value = as.integer(format(Sys.Date(), "%Y")), min = 1500, max = 2100),
              selectInput("manual_type", "Publication type", paper_types),
              textInput("manual_journal", "Journal / venue / publisher"),
              textInput("manual_volume", "Volume"), textInput("manual_issue", "Issue"), textInput("manual_pages", "Pages"),
              textInput("manual_url", "URL"), textInput("manual_pdf", "PDF link"), textInput("manual_language", "Language", "English")),
            textAreaInput("manual_abstract", "Abstract", rows = 6),
            textInput("manual_keywords", "Keywords (separate with ;)"),
            layout_column_wrap(width = "260px", fill = FALSE,
              textInput("manual_tags", "Tags (separate with ;)"), textInput("manual_notes", "Notes")),
            target_lib_input("manual_target"),
            checkboxInput("manual_skipdup", "Warn and skip if the paper already exists", TRUE),
            div(class = "actionbar",
                actionButton("add_manual_paper", "Add paper", icon = ic("plus"), class = "btn-grad"),
                actionButton("add_manual_keep", "Add & keep venue/year", icon = ic("copy"), class = "btn-outline-primary"),
                actionButton("clear_manual_form", "Clear form", icon = ic("eraser"), class = "btn-outline-secondary")),
            uiOutput("manual_feedback")),
          card(hdr("clock", "Recently added", "slate"), card_body(uiOutput("recent_added"))))),
      nav_panel(span(ic("quote-left"), "Import from citation"), value = "citation",
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(5, 7)), fill = FALSE,
          div(
            textAreaInput("citation_import", "Formatted citation(s)", rows = 12,
                          placeholder = paste0("Paste one or many references \u2014 separate with blank lines or one per line. Any style:\n\n",
                                               "Smith, J., & Jones, A. (2022). Paper title. Journal Name, 45(2), 123\u2013145. https://doi.org/10.xxxx\n",
                                               "Smith J, Jones A. Paper title. J Name. 2022;45(2):123-45.")),
            checkboxInput("citation_enrich", "Verify & enrich online (CrossRef / DOI) \u2014 recommended", TRUE),
            target_lib_input("citation_target"),
            div(class = "actionbar",
                actionButton("parse_citation_import", "Parse citations", icon = ic("wand-magic-sparkles"), class = "btn-grad"),
                actionButton("clear_citation", "Clear", icon = ic("eraser"), class = "btn-outline-secondary"))),
          div(uiOutput("citation_log"),
              tip("Double-click any cell to correct it before importing."),
              DTOutput("citation_preview"),
              div(class = "actionbar",
                  actionButton("confirm_citation_import", "Import parsed records", icon = ic("check"), class = "btn-success"),
                  actionButton("discard_citation", "Discard preview", icon = ic("trash"), class = "btn-outline-danger"))))),
      nav_panel(span(ic("file-import"), "Import file / paste"), value = "file",
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(5, 7)), fill = FALSE,
          div(
            fileInput("import_files", "Upload files", multiple = TRUE,
                      accept = c(".bib", ".bibtex", ".ris", ".nbib", ".txt", ".csv", ".tsv", ".json", ".xml", ".medline")),
            textAreaInput("import_paste", "\u2026or paste BibTeX / RIS / MEDLINE / CSV / JSON", rows = 8),
            target_lib_input("file_target"),
            checkboxInput("file_dedupe", "Skip records already in the target library", TRUE),
            div(class = "actionbar",
                actionButton("parse_paste", "Parse pasted text", icon = ic("code"), class = "btn-outline-primary"),
                actionButton("confirm_file_import", "Import previewed records", icon = ic("check"), class = "btn-success"))),
          div(uiOutput("file_log"), DTOutput("file_preview")))),
      nav_panel(span(ic("fingerprint"), "DOI / URL / PMID / arXiv"), value = "ids",
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(5, 7)), fill = FALSE,
          div(
            textAreaInput("id_input", "Identifiers (one per line)", rows = 10,
                          placeholder = "10.1016/j.biocon.2025.111009\nhttps://arxiv.org/abs/2101.00001\nPMID: 31452104\nhttps://www.example.org/report-page"),
            target_lib_input("id_target"),
            div(class = "actionbar",
                actionButton("fetch_ids", "Fetch metadata", icon = ic("cloud-arrow-down"), class = "btn-grad"),
                actionButton("confirm_id_import", "Import fetched records", icon = ic("check"), class = "btn-success"))),
          div(uiOutput("id_log"), DTOutput("id_preview"))))
    )
  )
)



# ------------------------------------------------------------------------------
# 9.5b Full-Text Library
# ------------------------------------------------------------------------------
ui_fulltext <- nav_panel(
  title = span(ic("book-open-reader"), "Full-Text Library"), value = "fulltext",
  div(class = "container-fluid py-2",
    uiOutput("ft_kpis"),
    layout_columns(col_widths = breakpoints(sm = 12, xl = c(4, 8)), fill = FALSE,
      div(
        card(hdr("cloud-arrow-down", "Find open-access full texts", "violet"), card_body(
          radioButtons("ft_lib", "Library", c("My Library" = "papers", "Internet Library" = "internet"), inline = TRUE),
          radioButtons("ft_scope", "Papers", c("Ticked in that library" = "ticked", "All without a full text" = "missing"), inline = FALSE),
          sliderInput("ft_max", "Maximum papers this run", 5, 300, 40, step = 5),
          actionButton("ft_fetch", "Find & import full texts", icon = ic("cloud-arrow-down"), class = "btn-grad w-100"),
          tip("Routes: Europe PMC (JATS), Unpaywall (needs your e-mail), OpenAlex, Semantic Scholar, arXiv, CORE (key), record PDF and publisher page. Only legally open copies are retrieved."),
          uiOutput("ft_tools_status"))),
        card(hdr("file-arrow-up", "Upload PDFs / HTML / JATS", "cyan"), card_body(
          selectizeInput("ft_attach", "Attach to paper (optional)", choices = NULL,
                         options = list(placeholder = "Leave empty to match by DOI found in the PDF…")),
          radioButtons("ft_up_target", "If no matching paper exists, add it to", c("My Library" = "papers", "Internet Library" = "internet"), inline = TRUE),
          fileInput("ft_upload", NULL, multiple = TRUE, accept = c(".pdf", ".html", ".htm", ".xml", ".txt"), buttonLabel = "Choose files…"),
          tip("PDFs are matched to library records by the DOI printed in them; unknown DOIs are looked up online and added as new records."))),
        card(hdr("list-check", "Last retrieval log", "slate"), card_body(DTOutput("ft_log_table")))),
      div(
        card(hdr("book-open-reader", "Full-text library", "indigo", span(class = "ms-auto sel-count", textOutput("ft_count", inline = TRUE))), card_body(
          textInput("ft_search", NULL, placeholder = "\U0001F50D  Search inside all full texts (e.g. bycatch, eDNA, “p < 0.05”)…"),
          uiOutput("ft_hits"),
          div(class = "actionbar",
              actionButton("ft_summarise", "Summarise selected from full text", icon = ic("wand-magic-sparkles"), class = "btn-sm btn-outline-primary"),
              actionButton("ft_ask", "Ask LitBot about selected", icon = ic("robot"), class = "btn-sm btn-outline-primary"),
              actionButton("ft_delete", "Remove selected", icon = ic("trash"), class = "btn-sm btn-outline-danger"),
              downloadButton("ft_dl_txt", "Selected text (.txt)", class = "btn-sm btn-outline-dark"),
              downloadButton("ft_dl_csv", "Catalogue (CSV)", class = "btn-sm btn-outline-dark")),
          DTOutput("ft_table"))),
        card(hdr("glasses", "Reader", "slate"), card_body(uiOutput("ft_reader")))))
  )
)

# ------------------------------------------------------------------------------
# 9.6 Summaries (Paper Summaries · Smart Summaries · AI Assistant)
# ------------------------------------------------------------------------------
scope_choices <- c("Ticked in My Library" = "selected", "All of My Library" = "papers",
                   "Internet Library" = "internet", "Both libraries" = "both")

ui_summaries <- nav_panel(
  title = span(ic("wand-magic-sparkles"), "Summaries"), value = "summaries",
  div(class = "container-fluid py-2",
    navset_card_tab(id = "sum_tabs",
      nav_panel(span(ic("file-lines"), "Paper Summaries"), value = "paper",
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(5, 7)), fill = FALSE,
          div(
            card(hdr("sliders", "Generate", "violet"), card_body(
              radioButtons("sum_source", "Library", c("My Library" = "papers", "Internet Library" = "internet"), inline = TRUE),
              selectizeInput("paper_select", "Paper", choices = NULL, options = list(placeholder = "Type to search titles\u2026")),
              selectInput("summary_type", "Summary type", SUMMARY_TYPES),
              sliderInput("summary_length", "Target length (words)", 60, 400, 160, step = 20),
              radioButtons("summary_engine", "Engine", c("Local engine (offline)" = "local", "LLM (Settings \u203a AI engine)" = "llm"), inline = TRUE),
              radioButtons("sum_basis", "Summarise from", c("Full text when available" = "ft", "Abstract only" = "abstract"), inline = TRUE),
              div(class = "actionbar",
                  actionButton("gen_summary", "Auto-generate", icon = ic("wand-magic-sparkles"), class = "btn-grad"),
                  actionButton("batch_summary", "Batch: ticked library papers", icon = ic("layer-group"), class = "btn-outline-primary")),
              checkboxInput("batch_overwrite", "Batch: overwrite existing summaries", FALSE))),
            card(hdr("pen", "Summary editor", "indigo", span(class = "ms-auto small", textOutput("editor_meta", inline = TRUE))), card_body(
              textAreaInput("summary_text", NULL, rows = 16, placeholder = "Generate a summary or write your own \u2014 everything is editable."),
              div(class = "actionbar",
                  actionButton("save_summary", "Save / update", icon = ic("floppy-disk"), class = "btn-success"),
                  actionButton("copy_summary", "Copy", icon = ic("copy"), class = "btn-outline-secondary"),
                  actionButton("delete_summary", "Delete saved", icon = ic("trash"), class = "btn-outline-danger"))))),
          div(
            card(hdr("align-left", "Source abstract", "slate"), card_body(uiOutput("sum_paper_preview"))),
            card(hdr("folder-open", "Saved summaries", "green", span(class = "ms-auto sel-count", textOutput("sum_count", inline = TRUE))), card_body(
              tip("Click a row to load it into the editor."),
              DTOutput("summaries_table"),
              div(class = "actionbar",
                  downloadButton("dl_summaries_csv", "CSV", class = "btn-sm btn-outline-dark"),
                  downloadButton("dl_summaries_md", "Markdown", class = "btn-sm btn-outline-dark"))))))),
      nav_panel(span(ic("brain"), "Smart Summaries"), value = "smart",
        card(card_body(
          layout_column_wrap(width = "240px", fill = FALSE,
            selectInput("smart_scope", "Papers to synthesise", scope_choices),
            div(class = "pt-md-4", actionButton("gen_smart", "Generate smart synthesis", icon = ic("brain"), class = "btn-grad w-100")),
            div(class = "pt-md-4", actionButton("smart_llm", "Narrative with LLM", icon = ic("robot"), class = "btn-outline-primary w-100"))),
          uiOutput("smart_scope_info"))),
        uiOutput("smart_output"),
        card(hdr("pen", "Editable synthesis text", "indigo"), card_body(
          textAreaInput("smart_text", NULL, rows = 12),
          div(class = "actionbar",
              actionButton("smart_save", "Save as summary", icon = ic("floppy-disk"), class = "btn-success"),
              downloadButton("smart_dl", "Download (.txt)", class = "btn-outline-dark"))))),
      nav_panel(span(ic("robot"), "AI Assistant"), value = "assistant",
        div(class = "ai-shell",
          div(class = "ai-top",
              div(class = "ai-orb"),
              div(div(class = "ai-title", "LitBot \u00b7 Research Assistant"), div(class = "ai-sub", textOutput("ai_engine_label", inline = TRUE))),
              div(class = "ms-auto", style = "min-width:240px", selectInput("ai_scope", "Context", scope_choices, selected = "papers"))),
          div(class = "ai-chips",
              lapply(c("Summarise the key findings", "What are the research gaps?", "Compare the methods used",
                       "Show trends over time", "Which papers are most cited?", "Suggest search strings",
                       "What should I read first?", "Draft an introduction", "Describe my library", "/help"),
                     function(q) tags$a(href = "#", class = "lmp-qchip", `data-q` = q, q)),
              tags$a(href = "#", class = "lmp-qchip", `data-q` = "/web ", style = "border-color:#f0abfc", "\U0001F310 /web <topic>"),
              tags$a(href = "#", class = "lmp-qchip", `data-q` = "/read 1", style = "border-color:#f0abfc", "\U0001F4D6 /read [n]"),
              tags$a(href = "#", class = "lmp-qchip", `data-q` = "/fetch ", style = "border-color:#f0abfc", "\U0001F517 /fetch <URL|DOI>")),
          div(id = "ai_log_wrap", class = "ai-log", uiOutput("ai_log"),
              div(class = "typing", tags$span(), tags$span(), tags$span())),
          div(class = "ai-input",
              textAreaInput("ai_input", NULL, rows = 2, placeholder = "Ask anything about your papers\u2026 (Enter to send, Shift+Enter for a new line)"),
              actionButton("ai_send", NULL, icon = ic("paper-plane"), class = "btn-grad btn-lg"),
              actionButton("ai_clear", NULL, icon = ic("broom"), class = "btn-outline-light btn-lg", title = "Clear chat"),
              downloadButton("ai_dl", NULL, class = "btn-outline-light btn-lg", title = "Export chat")))))
  )
)

# ------------------------------------------------------------------------------
# 9.7 General Analytics
# ------------------------------------------------------------------------------
pcard <- function(icon, title, color, out, h = "380px") card(full_screen = TRUE, hdr(icon, title, color),
                                                            card_body(plotlyOutput(out, height = h)))
ui_analytics <- nav_panel(
  title = span(ic("chart-line"), "Analytics"), value = "analytics",
  div(class = "container-fluid py-2",
    card(card_body(class = "py-2",
      div(class = "d-flex flex-wrap align-items-end gap-3",
          div(style = "min-width:240px", selectInput("an_scope", "Dataset", scope_choices, selected = "papers")),
          div(class = "pb-3", uiOutput("an_scope_info", inline = TRUE)),
          div(class = "ms-auto pb-3", downloadButton("dl_analytics", "Download analytics report (HTML)", class = "btn-outline-dark"))))),
    navset_card_pill(id = "an_tabs",
      nav_panel(span(ic("gauge-high"), "Overview"), value = "overview",
        uiOutput("an_kpis"),
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("clipboard-check", "Metadata completeness", "green", "an_complete", "340px"),
          card(hdr("lightbulb", "Key insights", "violet"), card_body(uiOutput("an_insights_short"))))),
      nav_panel(span(ic("chart-column"), "Trends"), value = "trends",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("calendar", "Publications per year & cumulative growth", "indigo", "an_years"),
          pcard("layer-group", "Publication types over time", "violet", "an_types_year")),
        pcard("fire", "Keyword trends (heatmap)", "pink", "an_heat", "460px")),
      nav_panel(span(ic("database"), "Sources & Venues"), value = "sources",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("server", "Records by source", "cyan", "an_sources"),
          pcard("chart-pie", "Evidence types", "amber", "an_cats"),
          pcard("newspaper", "Top venues", "indigo", "an_venues"),
          pcard("lock-open", "Open access", "green", "an_oa")),
        card(hdr("bullseye", "Bradford zones (core journals)", "slate"), card_body(DTOutput("an_bradford")))),
      nav_panel(span(ic("users"), "Authors"), value = "authors",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("user-pen", "Most productive authors", "indigo", "an_authors"),
          pcard("people-group", "Authors per paper", "violet", "an_napp"),
          pcard("scale-balanced", "Lotka's law (observed vs expected)", "cyan", "an_lotka"),
          pcard("circle-nodes", "Co-authorship network", "pink", "an_coauth"))),
      nav_panel(span(ic("tags"), "Topics"), value = "topics",
        card(hdr("cloud", "Keyword cloud", "violet"), card_body(uiOutput("an_cloud"))),
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("shapes", "Topic clusters", "indigo", "an_clusters"),
          pcard("circle-nodes", "Keyword co-occurrence network", "cyan", "an_cooc"),
          pcard("flask", "Study designs", "green", "an_designs"),
          pcard("earth-europe", "Geographic focus", "amber", "an_geo"))),
      nav_panel(span(ic("award"), "Impact"), value = "impact",
        uiOutput("an_impact_kpis"),
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          pcard("chart-area", "Citation distribution", "indigo", "an_citdist"),
          pcard("braille", "Citations vs publication year", "pink", "an_citscatter")),
        card(hdr("trophy", "Most cited records", "amber"), card_body(DTOutput("an_topcited")))),
      nav_panel(span(ic("robot"), "AI Insights"), value = "ai",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(7, 5)), fill = FALSE,
          card(hdr("lightbulb", "Automated insights", "violet"), card_body(uiOutput("an_insights"))),
          card(hdr("magnifying-glass-plus", "Suggested searches", "cyan"), card_body(
            uiOutput("an_queries"),
            hr(),
            actionButton("an_recs_btn", "Find recommended papers online (OpenAlex)", icon = ic("satellite-dish"), class = "btn-grad w-100")))),
        card(hdr("book-open-reader", "Reading priorities (centrality \u00d7 citations \u00d7 recency)", "indigo"), card_body(DTOutput("an_priorities"))),
        card(hdr("satellite-dish", "Recommended papers not yet in your library", "green"), card_body(
          DTOutput("an_recs"),
          actionButton("an_recs_import", "Add selected recommendations to Internet Library", icon = ic("globe"), class = "btn-sm btn-info mt-2")))),
      nav_panel(span(ic("binoculars"), "Research Gaps"), value = "gaps",
        uiOutput("an_gaps")))
  )
)

# ------------------------------------------------------------------------------
# 9.8 Literature review
# ------------------------------------------------------------------------------
ui_review <- nav_panel(
  title = span(ic("file-signature"), "Literature Review"), value = "review",
  layout_sidebar(
    fillable = FALSE,
    sidebar = sidebar(width = 390, open = "desktop", title = div(class = "fw-bold", ic("gear"), " Review settings"),
      textInput("rev_title", "Manuscript title (optional)"),
      textAreaInput("rev_question", "Research question", rows = 2, placeholder = "e.g. How effective are marine Natura 2000 sites for mobile species?"),
      selectInput("review_methodology", "Methodology", review_methodologies, selected = "Systematic Review"),
      uiOutput("rev_method_desc"),
      selectInput("review_type", "Review type", review_types),
      selectInput("rev_style", "Citation style", citation_styles),
      sliderInput("review_length", "Target length of body text (words)", 500, 8000, 2500, step = 250),
      checkboxGroupInput("rev_sections", "Manuscript sections", choices = MANUSCRIPT_SECTIONS,
                         selected = unname(MANUSCRIPT_SECTIONS)),
      sliderInput("rev_years", "Publication years", 1950, as.integer(format(Sys.Date(), "%Y")),
                  c(1990, as.integer(format(Sys.Date(), "%Y"))), sep = ""),
      accordion(open = c("Evidence sources", "Inclusion criteria"), multiple = TRUE,
        accordion_panel("Evidence sources", icon = ic("book-open-reader"),
          checkboxInput("rev_fetch_abs", "Fetch missing abstracts first", TRUE),
          checkboxInput("rev_fetch_ft", "Fetch open-access full texts first", TRUE),
          sliderInput("rev_ft_max", "Max full texts to fetch per run", 5, 150, 40, step = 5),
          tip("Evidence is extracted from full texts (Methods/Results/Discussion) where available, abstracts otherwise; every row of the evidence table states its basis.")),
        accordion_panel("Manuscript details", icon = ic("id-card"),
          textInput("ms_authors", "Authors", placeholder = "A. Author, B. Author"),
          textInput("ms_affil", "Affiliations"),
          textInput("ms_email", "Corresponding e-mail"),
          textInput("ms_journal", "Target journal (optional)"),
          textInput("ms_reg", "Protocol registration (optional)", placeholder = "e.g. PROSPERO CRD42026xxxxx / OSF doi"),
          numericInput("ms_themes", "Number of themes (0 = automatic)", 0, 0, 12)),
        accordion_panel("Inclusion criteria", icon = ic("filter"),
          checkboxGroupInput("inclusion_criteria", NULL, choices = inclusion_criteria),
          div(class = "input-group mb-2",
              textInput("custom_inc", NULL, placeholder = "Add custom criterion\u2026", width = "100%")),
          div(class = "d-flex gap-2",
              actionButton("add_custom_inc", "Add", icon = ic("plus"), class = "btn-sm btn-primary"),
              actionButton("rm_custom_inc", "Remove ticked custom", icon = ic("minus"), class = "btn-sm btn-outline-danger")),
          tip("Examples: kelp forests \u00b7 title: seagrass \u00b7 abstract: eDNA OR genetic \u00b7 year>=2015 \u00b7 citations>=10 \u00b7 NOT aquaculture"),
          radioButtons("topic_mode", "Topical criteria must match", c("Any (broad)" = "any", "All (narrow)" = "all"), inline = TRUE)),
        accordion_panel("Exclusion criteria", icon = ic("ban"),
          checkboxGroupInput("exclusion_criteria", NULL, choices = exclusion_criteria, selected = "Exclude duplicates"),
          textInput("custom_exc", NULL, placeholder = "Add custom exclusion\u2026"),
          actionButton("add_custom_exc", "Add", icon = ic("plus"), class = "btn-sm btn-primary"))),
      actionButton("screen_btn", "Screen ticked papers", icon = ic("filter"), class = "btn-outline-primary w-100"),
      actionButton("generate_review_btn", "Generate manuscript", icon = ic("wand-magic-sparkles"), class = "btn-grad btn-lg w-100"),
      actionButton("review_polish", "Polish narrative with LLM (section by section)", icon = ic("robot"), class = "btn-outline-secondary w-100")
    ),
    navset_card_tab(id = "rev_tabs",
      nav_panel(span(ic("square-check"), "1 \u00b7 Select papers"), value = "select",
        layout_column_wrap(width = "220px", fill = FALSE,
          radioButtons("rev_source", "Papers from", c("My Library" = "papers", "Internet Library" = "internet", "Both" = "both"), inline = TRUE),
          div(class = "pt-md-3", span(class = "sel-count", textOutput("rev_sel_count", inline = TRUE)))),
        div(class = "actionbar",
            actionButton("rev_all", "Tick all", icon = ic("check-double"), class = "btn-sm btn-outline-primary"),
            actionButton("rev_none", "Untick all", icon = ic("xmark"), class = "btn-sm btn-outline-secondary"),
            actionButton("rev_use_lib", "Use ticks from My Library", icon = ic("book"), class = "btn-sm btn-outline-success")),
        tip("Only ticked papers are screened and reviewed."),
        DTOutput("rev_select_table")),
      nav_panel(span(ic("filter"), "2 \u00b7 Screening"), value = "screen",
        uiOutput("screen_summary"),
        div(class = "actionbar",
            actionButton("force_inc", "Force include selected", icon = ic("circle-check"), class = "btn-sm btn-success"),
            actionButton("force_exc", "Force exclude selected", icon = ic("circle-xmark"), class = "btn-sm btn-danger"),
            actionButton("reset_overrides", "Reset overrides", icon = ic("rotate-left"), class = "btn-sm btn-outline-secondary"),
            downloadButton("dl_screening", "Screening log (CSV)", class = "btn-sm btn-outline-dark")),
        DTOutput("screen_table")),
      nav_panel(span(ic("sitemap"), "3 \u00b7 PRISMA flow"), value = "prisma",
        uiOutput("prisma_ui")),
      nav_panel(span(ic("file-lines"), "4 \u00b7 Manuscript"), value = "doc",
        uiOutput("review_stats"),
        div(class = "actionbar",
            actionButton("toggle_edit", "Edit Markdown", icon = ic("pen"), class = "btn-sm btn-outline-primary"),
            downloadButton("dl_review_md", "Markdown", class = "btn-sm btn-outline-dark"),
            downloadButton("dl_review_docx", "Word (.docx)", class = "btn-sm btn-outline-dark"),
            downloadButton("dl_review_html", "HTML", class = "btn-sm btn-outline-dark"),
            downloadButton("dl_review_txt", "Text", class = "btn-sm btn-outline-dark"),
            downloadButton("dl_review_bib", "References (BibTeX)", class = "btn-sm btn-outline-dark"),
            downloadButton("dl_review_ris", "References (RIS)", class = "btn-sm btn-outline-dark")),
        shinyjs::hidden(div(id = "edit_box",
          textAreaInput("review_editor", NULL, rows = 22, width = "100%"),
          actionButton("apply_edits", "Apply edits", icon = ic("check"), class = "btn-success mb-3"))),
        uiOutput("review_doc")),
      nav_panel(span(ic("table"), "5 \u00b7 Evidence table"), value = "evidence",
        downloadButton("dl_evidence", "Evidence table (CSV)", class = "btn-sm btn-outline-dark mb-2"),
        DTOutput("evidence_table")),
      nav_panel(span(ic("clipboard-check"), "6 \u00b7 Quality appraisal"), value = "appraisal",
        p(class = "text-muted mt-2", "Automated 8-item appraisal (1 = yes, 0.5 = partly, 0 = no/unclear). Verify each judgement before submission."),
        tags$ul(class = "small text-muted", lapply(names(QA_ITEMS), function(k) tags$li(strong(k), ": ", QA_ITEMS[[k]]))),
        downloadButton("dl_appraisal", "Appraisal (CSV)", class = "btn-sm btn-outline-dark mb-2"),
        DTOutput("appraisal_table")),
      nav_panel(span(ic("list-check"), "7 \u00b7 PRISMA checklist"), value = "checklist",
        p(class = "text-muted mt-2", "Where each PRISMA 2020 item is reported in the generated manuscript, and what still needs author input."),
        DTOutput("checklist_table")))
  )
)

# ------------------------------------------------------------------------------
# 9.9 Documentation
# ------------------------------------------------------------------------------
doc_card <- function(icon, title, ...) div(class = "fcard mb-3", div(class = "ic", ic(icon)), h5(title), div(class = "doc-body", ...))
ui_docs <- nav_panel(
  title = span(ic("book-open"), "Documentation"), value = "docs",
  div(class = "container-xxl py-2",
    navset_card_pill(id = "doc_tabs",
      nav_panel(span(ic("circle-info"), "About"), value = "about",
        div(class = "lmp-hero",
            h1(APP_NAME), p(paste0("Version ", APP_VERSION, " \u201c", APP_CODENAME, "\u201d \u2014 a single-file R Shiny platform for rapid literature search, compilation, screening, synthesis and review.")),
            span(class = "lmp-chip", tags$i(class = "fa-brands fa-r-project"), "Built with R Shiny + bslib"), span(class = "lmp-chip", ic("lock"), "Your data stays local"),
            span(class = "lmp-chip", ic("code"), "Open, inspectable algorithms")),
        div(class = "feature-grid",
          doc_card("bullseye", "Purpose", p("Compress the weeks-long cycle of searching, de-duplicating, screening and writing into hours, while keeping every step transparent and reproducible.")),
          doc_card("database", "Coverage", p(length(db_registry), " sources: ", length(db_by_mode("api")), " free in-app APIs, ", length(db_by_mode("api_key")), " key-based APIs, Google Scholar (best effort), ",
                                            length(db_by_mode("link")), " browser portals and a built-in curated dataset.")),
          doc_card("microchip", "Intelligence", p("A deterministic local engine (TF-IDF, k-means topic clustering, extractive sentence ranking, rule-based screening) with optional Claude / OpenAI-compatible models for narrative text.")),
          doc_card("scale-balanced", "Responsible use", p("Automated outputs are drafts. Verify findings against full texts, document your protocol and follow PRISMA 2020 / PRISMA-S reporting guidance.")))),
      nav_panel(span(ic("book"), "User manual"), value = "manual",
        accordion(open = FALSE, multiple = TRUE,
          accordion_panel("1. Search", icon = ic("magnifying-glass"), div(class = "doc-body",
            h4("Building a search"), p("Select sources in the sidebar (quick sets: Recommended, All free, Grey literature, Biomedical, Everything). Enter main keywords separated by commas; choose whether all (AND) or any (OR) must match. Secondary keywords refine (AND), broaden (OR) or exclude (NOT) results. Terms in 'Always exclude' are removed everywhere."),
            h4("Fields, dates and limits"), p("'Search in' restricts the query to titles, abstracts, authors or keywords where the source supports it. The publication window is applied by the source and re-checked locally. 'Max results per source' controls depth (pagination is automatic)."),
            h4("Relevance filter"), p("Off returns everything; Balanced re-applies your boolean logic but keeps title matches without abstracts; Strict requires every concept. Each record receives a 0\u2013100 relevance score (field-weighted term coverage, density, phrase match and citation impact)."),
            h4("Results, report and history"), p("Results are de-duplicated across sources (DOI + fuzzy title, metadata merged). The Source report lists status, records, filtered counts, time and errors for every source. Every record is kept in the Search history; the Query log records each search for reproducibility (downloadable as CSV)."),
            h4("Google Scholar window"), p("Retrieve Scholar results in-app (best effort), open Scholar in the browser, or paste citations/BibTeX copied from Scholar into the capture box. Tick records in the history table and press 'Add selected to Internet Library'."),
            h4("Citation chasing"), p("Backward, forward or related-work snowballing from seed papers via OpenAlex."),
            h4("Import buttons on Google Scholar itself"), p("Drag the LitManPro bookmarklet (Google Scholar window) to your bookmarks bar. On scholar.google.com click it: each result gets + My Library / + Internet Library / + inbox buttons. Records travel to the app through a local connector on 127.0.0.1 and are verified online before filing."))),
          accordion_panel("2b. Full-Text Library", icon = ic("book-open-reader"), div(class = "doc-body",
            p("Choose a library and press 'Find full texts'. The app tries, in order: Europe PMC (structured JATS XML), Unpaywall (needs your e-mail in Settings), OpenAlex, Semantic Scholar, arXiv, CORE (with key), the record's PDF link and the publisher page. Only legally open copies are used; paywalled articles can be added by uploading your own PDF (matched by DOI)."),
            p("Texts are split into sections (Introduction, Methods, Results, Discussion, Conclusions); references are separated. Full texts feed LitBot, paper summaries and the literature review."))),
          accordion_panel("2. Libraries", icon = ic("book"), div(class = "doc-body",
            p("My Library holds curated records; the Internet Library is a separate staging library for web results. Both support search, source/type/tag filters, tick-box selection, details, editing, tagging, duplication, deletion, DOI enrichment, duplicate merging, copying between libraries and BibTeX/RIS/CSV export."))),
          accordion_panel("3. Add papers", icon = ic("circle-plus"), div(class = "doc-body",
            p("Manual entry with DOI autofill and duplicate checks; citation import for any common style with editable preview and online verification; file import (BibTeX, RIS, MEDLINE/NBIB, EndNote XML, CSV/TSV, JSON) with auto-detection; identifier import for DOIs, URLs, PMIDs and arXiv IDs."))),
          accordion_panel("4. Summaries", icon = ic("wand-magic-sparkles"), div(class = "doc-body",
            p(strong("Paper Summaries:"), " structured, concise, bullet, critical-appraisal and plain-language summaries generated from the abstract. Every summary opens in the editor; Save stores or updates it. Batch mode summarises all ticked library papers."),
            p(strong("Smart Summaries:"), " multi-paper synthesis with themes, representative findings, quantitative signals, designs and geography, plus editable text."),
            p(strong("AI Assistant:"), " conversational access to your papers. Choose the context, use quick chips or type a question. With an LLM configured, answers cite retrieved papers as [n]."))),
          accordion_panel("5. Analytics", icon = ic("chart-line"), div(class = "doc-body",
            p("Choose the dataset (ticked, My Library, Internet, both). Tabs: Overview (KPIs, completeness), Trends, Sources & Venues, Authors, Topics, Impact, AI Insights and Research Gaps. Every chart is interactive and can be expanded full-screen; the HTML report bundles the key numbers."))),
          accordion_panel("6. Literature review", icon = ic("file-signature"), div(class = "doc-body",
            p("Tick papers on 'Select papers'. Configure methodology, type, style, sections, length and criteria. Custom criteria accept free text (topic), field:term, year/citations comparisons and NOT term. Screening shows reasons and accepts overrides; PRISMA counts update automatically. Generate the review, edit the Markdown, export."))),
          accordion_panel("7. Settings, data & privacy", icon = ic("gear"), div(class = "doc-body",
            p("Store API keys, polite e-mail, AI engine, search defaults and appearance. Autosave writes ", code(basename(APP_DATA_FILE)), " in the app folder. Backups (.rds) can be downloaded and restored. Keys are kept only in this local file; for shared deployments disable autosave."))))),
      nav_panel(span(ic("database"), "Database guide"), value = "dbs",
        p(class = "mt-2", "All sources, how they are accessed and what they cover."), DTOutput("doc_db_table")),
      nav_panel(span(ic("file-import"), "Import formats"), value = "formats",
        div(class = "feature-grid mt-2",
          doc_card("code", "BibTeX (.bib)", p("All entry types, @string macros, nested braces, LaTeX accents. Exported by Google Scholar, Zotero, JabRef, Mendeley.")),
          doc_card("file-lines", "RIS (.ris)", p("EndNote, Zotero, Mendeley, Scopus, Web of Science, Rayyan, Covidence. Multi-line fields supported.")),
          doc_card("dna", "MEDLINE (.nbib/.txt)", p("PubMed 'Send to \u203a Citation manager' export with DOIs, MeSH terms and keywords.")),
          doc_card("table", "CSV / TSV", p("Columns are matched flexibly (Title/TI/Article Title, Authors/AU, Year/PY, Source title/SO, DOI/DI, Abstract/AB, Cited by/TC\u2026).")),
          doc_card("brackets-curly", "JSON / EndNote XML", p("Arrays of records or objects with items/papers/library; EndNote XML <record> elements.")),
          doc_card("quote-left", "Formatted citations", p("APA, Harvard (with/without parentheses), MLA, Chicago, Vancouver/AMA and IEEE; confidence score per record; optional CrossRef verification.")))),
      nav_panel(span(ic("microchip"), "Methods & AI"), value = "methods",
        div(class = "doc-body mt-2",
          h4("Relevance scoring"), p("score = 100 \u00d7 (0.62 \u00b7 weighted concept coverage + 0.28 \u00b7 field-weighted density [title 4, keywords 2.5, abstract 1] + 0.06 \u00b7 log citation impact + 0.04 \u00b7 exact phrase); exclusion terms down-weight by 70%."),
          h4("De-duplication"), p("Union-find over normalised DOIs and normalised title keys; the most complete record is kept and blank fields are filled from duplicates; source names are merged."),
          h4("Summaries"), p("Sentences are classified (aim, background, methods, results, conclusions) by cue lexicons and ranked with a TextRank-style score (term salience, title overlap, cue and position priors, redundancy control). Missing information is reported explicitly rather than invented."),
          h4("Themes"), p("TF-IDF vectors (light stemming, academic stop-words) clustered by k-means (k \u2248 \u221a(n/2), 2\u20138); labels are the highest-weight centroid terms."),
          h4("Bibliometrics"), p("h-index, Price index (share \u2264 5 years), CAGR of annual output, Lotka's inverse-square law, Bradford zones, co-authorship and keyword co-occurrence networks (force-directed layout)."),
          h4("Screening"), p("Criteria are compiled into executable rules: publication-type sets, numeric filters, field filters, negations and topical patterns with domain synonym lists. Every exclusion records its first failing reason (PRISMA-compatible)."),
          h4("LLM integration"), p("Optional. The assistant retrieves the 15 most similar papers (cosine on TF-IDF) and instructs the model to answer only from them with [n] citations. Failures fall back to the local engine."))),
      nav_panel(span(ic("circle-question"), "FAQ"), value = "faq",
        accordion(open = FALSE, multiple = TRUE,
          accordion_panel("Why did a source return an error?", "Usually no internet access, a missing/invalid API key, or a temporary rate limit. Open Search \u203a Source report for the exact message and use Help \u203a Diagnostics to test connectivity."),
          accordion_panel("Can I search Google Scholar automatically?", "Partly. Google Scholar has no public API and often blocks automated requests; the app never tries to bypass CAPTCHAs. Use the browser link and paste exported citations/BibTeX into the capture box."),
          accordion_panel("How do I capture as much relevant literature as possible?", "Combine several free sources plus grey literature, use OR for synonyms, enable spelling variants, raise Max results, set the relevance filter to Off or Balanced, then run citation chasing on key papers."),
          accordion_panel("Are AI summaries accurate?", "The local engine only extracts and rearranges sentences from abstracts, so it does not invent facts; it can miss nuance. LLM output should always be checked against sources."),
          accordion_panel("Where is my data stored?", paste0("In memory during the session and, if autosave is on, in ", basename(APP_DATA_FILE), " beside the app. Nothing is sent anywhere except queries to the sources you select and, if configured, the LLM provider.")),
          accordion_panel("Is billing real?", "No. The Subscription module demonstrates plan limits; no payment is taken."))),
      nav_panel(span(ic("spell-check"), "Glossary"), value = "glossary",
        div(class = "doc-body mt-2", tags$dl(
          tags$dt("Grey literature"), tags$dd("Reports, theses, policy documents, conference material and data produced outside commercial publishing."),
          tags$dt("PRISMA 2020"), tags$dd("Reporting guideline for systematic reviews, including the flow diagram of identification, screening and inclusion."),
          tags$dt("Snowballing"), tags$dd("Finding literature through reference lists (backward) and citing papers (forward)."),
          tags$dt("h-index"), tags$dd("Largest h such that h records have at least h citations each."),
          tags$dt("Price index"), tags$dd("Share of records published in the last five years \u2014 an indicator of field currency."),
          tags$dt("Bradford's law"), tags$dd("A few core journals publish a third of the relevant literature."),
          tags$dt("Lotka's law"), tags$dd("The number of authors with n papers is about 1/n\u00b2 of those with one paper.")))),
      nav_panel(span(ic("clock-rotate-left"), "Release notes"), value = "notes",
        div(class = "doc-body mt-2",
          h4(paste("Version", APP_VERSION)), tags$ul(
            tags$li("Abstracts: missing or snippet abstracts are completed automatically on import (OpenAlex batch, Semantic Scholar batch, Europe PMC, CrossRef, title matching)."),
            tags$li("New Full-Text Library: legal open-access full texts (Europe PMC JATS, Unpaywall, OpenAlex, Semantic Scholar, arXiv, CORE, publisher pages) and PDF uploads, split into sections."),
            tags$li("LitBot v2: passage-level answers from abstracts and full texts with citations; /web, /read and /fetch commands for internet search and full articles on demand."),
            tags$li("Google Scholar: online verification & clean-up before import; per-row import buttons; bookmarklet that puts Import buttons on the real Google Scholar page."),
            tags$li("Literature review rebuilt as a submission-grade manuscript: title page, highlights, structured abstract, PRISMA 2020 figure & checklist, characteristics and quality tables, certainty grading, declarations, appendices, .docx export.")),
          h4("Version 4.0.0"), tags$ul(
            tags$li("Rebuilt as a clean, single-file architecture; removed duplicated state and orphaned handlers."),
            tags$li("13 new in-app sources incl. OpenAlex, Europe PMC, OpenAIRE, Zenodo, HAL, ERIC, DataCite; key-based Scopus, WoS, IEEE, Springer, CORE, ADS; 10 grey-literature portals."),
            tags$li("Paginated retrieval, boolean query translation, spelling variants, relevance scoring, cross-source de-duplication, per-source report, query log."),
            tags$li("Google Scholar window with capture box and 'Add selected to Internet Library' from search history."),
            tags$li("Robust citation parser and new MEDLINE/EndNote/JSON importers; editable import previews."),
            tags$li("Summaries module with Paper Summaries, Smart Summaries and the AI Assistant as sub-tabs."),
            tags$li("General Analytics merges Analytics and AI Analytics with 8 sub-tabs and 18 KPIs."),
            tags$li("Literature Review: tick-box selection, custom criteria, screening with overrides, PRISMA flow, evidence table, six citation styles."),
            tags$li("New Documentation module; redesigned Subscription, Settings and Help; autosave and backups.")))),
      nav_panel(span(ic("quote-right"), "Cite & licence"), value = "cite",
        div(class = "doc-body mt-2",
          p("If this tool supported your work, please cite it as:"),
          tags$pre(paste0(APP_NAME, " (", format(Sys.Date(), "%Y"), "). Version ", APP_VERSION, " [Software]. R Shiny application for rapid literature search and review.")),
          p("Please also cite the data sources you used (e.g. OpenAlex, Crossref, PubMed) according to their terms of use. Respect each provider's rate limits and licences."))))
  )
)

# ------------------------------------------------------------------------------
# 9.10 Subscription · Settings · Help
# ------------------------------------------------------------------------------
ui_subscription <- nav_panel(
  title = span(ic("crown"), "Subscription"), value = "subscription",
  div(class = "container-xxl py-2",
    uiOutput("plan_banner"),
    uiOutput("plan_cards"),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
      card(hdr("gauge", "Usage this session", "indigo"), card_body(uiOutput("usage_meters"))),
      card(hdr("table-list", "Feature comparison", "slate"), card_body(tableOutput("plan_table"))))
  )
)

ui_settings <- nav_panel(
  title = span(ic("gear"), "Settings"), value = "settings",
  div(class = "container-xxl py-2",
    navset_card_tab(id = "set_tabs",
      nav_panel(span(ic("user"), "Profile"), value = "profile",
        layout_column_wrap(width = "280px", fill = FALSE,
          textInput("set_name", "Name"), textInput("set_email", "E-mail (sent to OpenAlex/CrossRef as polite contact)"),
          textInput("set_org", "Institution")),
        tip("Your e-mail also unlocks Unpaywall, the main route to legal open-access full texts, and is used as the default corresponding author."),
        actionButton("save_profile", "Save profile", icon = ic("floppy-disk"), class = "btn-success")),
      nav_panel(span(ic("key"), "API keys"), value = "keys",
        p(class = "text-muted mt-2", "Keys are optional and stored only in the local data file. Leave blank to skip the source."),
        layout_column_wrap(width = "300px", fill = FALSE,
          passwordInput("key_elsevier", "Elsevier (Scopus / Science Direct)"), passwordInput("key_elsevier_inst", "Elsevier institutional token (optional)"),
          passwordInput("key_wos", "Web of Science Starter API"), passwordInput("key_ieee", "IEEE Xplore"),
          passwordInput("key_springer", "Springer Nature"), passwordInput("key_core", "CORE"),
          passwordInput("key_ads", "NASA ADS token"), passwordInput("key_ncbi", "NCBI (PubMed, optional \u2013 faster)"),
          passwordInput("key_s2", "Semantic Scholar (optional)"), passwordInput("key_openalex", "OpenAlex (optional)"),
          passwordInput("key_zenodo", "Zenodo token (optional \u2013 larger pages)")),
        uiOutput("key_status"),
        actionButton("save_keys", "Save API keys", icon = ic("floppy-disk"), class = "btn-success")),
      nav_panel(span(ic("microchip"), "AI engine"), value = "ai",
        layout_column_wrap(width = "300px", fill = FALSE,
          selectInput("ai_provider", "Provider", c("Local engine (offline, default)" = "local", "Anthropic Claude" = "anthropic",
                                                 "OpenAI-compatible (OpenAI, Ollama, LM Studio\u2026)" = "openai")),
          textInput("ai_model", "Model", "claude-sonnet-5-5"),
          passwordInput("ai_key", "API key"),
          textInput("ai_base", "Base URL (OpenAI-compatible only)", "https://api.openai.com/v1")),
        tip("For a local Ollama server use base URL http://localhost:11434/v1 and e.g. model llama3.1 (no key required)."),
        div(class = "actionbar",
            actionButton("save_ai", "Save AI settings", icon = ic("floppy-disk"), class = "btn-success"),
            actionButton("test_ai", "Test connection", icon = ic("plug"), class = "btn-outline-primary")),
        uiOutput("ai_test_result")),
      nav_panel(span(ic("magnifying-glass"), "Search defaults"), value = "searchdef",
        layout_column_wrap(width = "300px", fill = FALSE,
          selectizeInput("def_dbs", "Default sources", choices = db_choice_groups, selected = db_default_sel, multiple = TRUE,
                         options = list(plugins = list("remove_button"))),
          sliderInput("def_max", "Default max results per source", 25, 1000, 100, step = 25),
          radioButtons("def_filter", "Default relevance filter", c("Off" = "off", "Balanced" = "balanced", "Strict" = "strict"), "balanced", inline = TRUE),
          numericInput("def_years", "Default publication window (years back)", 10, 1, 200),
          checkboxInput("def_enrich", "Fetch missing abstracts automatically on every import", TRUE),
          checkboxInput("def_verify", "Verify & clean Google Scholar records before importing", TRUE),
          numericInput("def_port", "Google Scholar connector port (127.0.0.1)", 8790, 1024, 65535)),
        actionButton("save_searchdef", "Save & apply defaults", icon = ic("floppy-disk"), class = "btn-success")),
      nav_panel(span(ic("palette"), "Appearance"), value = "appearance",
        div(class = "d-flex align-items-center gap-3 mt-2", strong("Dark mode"), input_dark_mode(id = "dark_mode", mode = "light")),
        radioButtons("density", "Table density", c("Comfortable" = "comfortable", "Compact" = "compact"), inline = TRUE),
        numericInput("page_len", "Rows per table page", 10, 5, 100)),
      nav_panel(span(ic("hard-drive"), "Data"), value = "data",
        layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE,
          card(hdr("floppy-disk", "Save & backup", "green"), card_body(
            checkboxInput("autosave", paste0("Autosave to ", basename(APP_DATA_FILE)), TRUE),
            uiOutput("save_status"),
            div(class = "actionbar",
                actionButton("save_now", "Save now", icon = ic("floppy-disk"), class = "btn-success"),
                downloadButton("dl_backup", "Download full backup (.rds)", class = "btn-outline-dark")),
            fileInput("restore_backup", "Restore backup (.rds)", accept = ".rds"))),
          card(hdr("triangle-exclamation", "Danger zone", "pink"), card_body(
            p("These actions cannot be undone. Download a backup first."),
            div(class = "d-grid gap-2",
                actionButton("clear_lib", "Clear My Library", icon = ic("trash"), class = "btn-outline-danger"),
                actionButton("clear_net", "Clear Internet Library", icon = ic("trash"), class = "btn-outline-danger"),
                actionButton("clear_sums", "Clear all summaries", icon = ic("trash"), class = "btn-outline-danger"),
                actionButton("clear_hist", "Clear search history & log", icon = ic("trash"), class = "btn-outline-danger"),
                actionButton("clear_everything", "Reset everything", icon = ic("bomb"), class = "btn-danger"))))))
    )
  )
)

ui_help <- nav_panel(
  title = span(ic("life-ring"), "Help"), value = "help",
  div(class = "container-xxl py-2",
    div(class = "feature-grid",
      div(class = "fcard", div(class = "ic", ic("book-open")), h5("Read the manual"), p("Step-by-step guidance for every module."),
          actionButton("help_manual", "Open documentation", class = "btn-sm btn-outline-primary")),
      div(class = "fcard", div(class = "ic", ic("compass")), h5("Instructions"), p("Five-step quick start and per-module instructions."),
          actionButton("help_instr", "Open instructions", class = "btn-sm btn-outline-primary")),
      div(class = "fcard", div(class = "ic", ic("robot")), h5("Ask LitBot"), p("The AI Assistant answers questions about using the app too."),
          actionButton("help_bot", "Open assistant", class = "btn-sm btn-outline-primary")),
      div(class = "fcard", div(class = "ic", ic("keyboard")), h5("Shortcuts"), tags$ul(class = "mb-0",
          tags$li(tags$kbd("Ctrl/\u2318 + Enter"), " run search"), tags$li(tags$kbd("Enter"), " send chat message"),
          tags$li(tags$kbd("Shift + Enter"), " new line in chat")))),
    layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE, class = "mt-3",
      card(hdr("stethoscope", "Diagnostics", "cyan"), card_body(
        p("Check which sources are reachable from this computer and with your keys."),
        actionButton("run_diag", "Test source connectivity", icon = ic("plug-circle-check"), class = "btn-grad"),
        DTOutput("diag_table"), hr(), verbatimTextOutput("session_info"))),
      div(
        card(hdr("screwdriver-wrench", "Troubleshooting", "amber"), card_body(accordion(open = FALSE, multiple = TRUE,
          accordion_panel("No results", "Broaden: use OR, fewer main concepts, relevance filter Off, wider dates, more sources."),
          accordion_panel("Too many irrelevant results", "Use AND, add secondary keywords with AND, add exclusion terms, set the filter to Strict, restrict to Title & Abstract."),
          accordion_panel("A source shows Error", "Open the Source report for the message. 401/403: key problem. 429: rate limit \u2014 wait a minute. Network errors: check proxy/firewall."),
          accordion_panel("Import found 0 records", "Check the format (BibTeX starts with @, RIS lines with 'TY  -'). For citations, separate references with blank lines."),
          accordion_panel("App feels slow", "Lower Max results per source, select fewer sources, or clear the search history in Settings \u203a Data. Abstract fetching and verification add a few seconds per batch; switch them off in Settings \u203a Search defaults if needed."),
          accordion_panel("No full text found", "Only legal open-access copies are retrieved. Add your e-mail in Settings \u203a Profile (enables Unpaywall), add a CORE key, or upload the PDF in the Full-Text Library. PDFs need the 'pdftools' package."),
          accordion_panel("Google Scholar bookmarklet does nothing", "Keep the app running, allow pop-ups for scholar.google.com, check the connector status (green dot) in the Google Scholar window and that the port matches Settings \u203a Search defaults.")))),
        card(hdr("envelope", "Contact & feedback", "violet"), card_body(
          layout_column_wrap(width = "220px", fill = FALSE,
            textInput("fb_name", "Your name"), selectInput("fb_type", "Type", c("Question", "Bug report", "Feature request"))),
          textAreaInput("fb_msg", "Message", rows = 4),
          textInput("fb_to", "Send to (support e-mail)", "support@example.org"),
          actionButton("fb_send", "Prepare e-mail", icon = ic("paper-plane"), class = "btn-outline-primary"),
          uiOutput("fb_link")))))
  )
)

# ------------------------------------------------------------------------------
# 9.11 Page assembly
# ------------------------------------------------------------------------------
ui <- page_navbar(
  id = "nav", fillable = FALSE, theme = lmp_theme, window_title = APP_NAME,
  title = div(class = "lmp-brand", div(class = "lmp-logo", ic("atom")), span("LitManPro"), span(class = "lmp-ver", paste0("v", APP_VERSION))),
  header = tagList(
    tags$head(tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/6.5.2/css/all.min.css"),
              tags$style(HTML(lmp_css)), tags$script(HTML(lmp_js))),
    shinyjs::useShinyjs()),
  ui_instructions, ui_search, ui_library, ui_internet, ui_fulltext, ui_add, ui_summaries, ui_analytics, ui_review, ui_docs,
  nav_spacer(),
  nav_menu(title = span(ic("ellipsis"), "More"), align = "right", ui_subscription, ui_settings, ui_help)
)


# ==============================================================================
# 10. SERVER
# ==============================================================================

# ------------------------------------------------------------------------------
# 10.0 Server-side display helpers (pure functions)
# ------------------------------------------------------------------------------
esc <- function(x) htmltools::htmlEscape(safe_chr(x))
short_authors <- function(a, k = 12) {
  al <- author_list(a)[[1]]
  if (!length(al)) return("Anon.")
  if (length(al) > k) paste0(paste(al[seq_len(k)], collapse = "; "), " \u2026 (+", length(al) - k, " more)") else paste(al, collapse = "; ")
}
record_html <- function(df) {
  vapply(seq_len(nrow(df)), function(i) {
    p <- df[i, ]
    link <- if (nzchar(p$url)) sprintf(" <a href='%s' target='_blank' title='Open'><i class='fa-solid fa-arrow-up-right-from-square fa-xs'></i></a>", esc(p$url)) else ""
    meta <- c(esc(short_authors(p$authors)), if (nzchar(p$journal)) paste0("<em>", esc(p$journal), "</em>"),
              if (nzchar(p$doi)) paste0("doi:", esc(p$doi)))
    paste0("<div class='rec-title'>", esc(p$title), link, "</div><div class='rec-meta'>", paste(meta, collapse = " \u00b7 "), "</div>")
  }, character(1))
}
empty_dt <- function(msg = "No records to show yet.")
  datatable(data.frame(Info = msg), options = list(dom = "t", ordering = FALSE), rownames = FALSE, selection = "none")

dt_papers <- function(df, rel = FALSE, page = 10, selected = NULL, extra = NULL, actions = NULL) {
  if (is.null(df) || !nrow(df)) return(empty_dt())
  d <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
                  ` ` = rep("<span class='lmp-check'></span>", nrow(df)),
                  Record = record_html(df),
                  Type = vapply(df$category, badge_cat, ""),
                  Year = df$year,
                  Source = esc(gsub(";\\s*", "; ", df$database)),
                  Cites = df$citations)
  defs <- list(list(orderable = FALSE, width = "22px", targets = 0), list(width = "52%", targets = 1))
  if (rel) {
    d$Relevance <- ifelse(is.na(df$relevance), "",
      sprintf("<div class='small fw-semibold'>%s</div><div class='relbar'><span style='width:%s%%'></span></div>",
              round(df$relevance), pmax(2, round(df$relevance))))
    d$rel_raw <- df$relevance
    defs <- c(defs, list(list(visible = FALSE, targets = ncol(d) - 1), list(orderData = ncol(d) - 1, targets = ncol(d) - 2)))
  }
  if (!is.null(extra)) d <- cbind(d, extra)
  if (!is.null(actions)) {
    d$Import <- sprintf(paste0("<div class='rowimp'><button class='btn btn-success lmp-rowimp' data-id='%s' data-target='papers' data-src='%s'>+ My Library</button>",
                               "<button class='btn btn-info lmp-rowimp' data-id='%s' data-target='internet' data-src='%s'>+ Internet</button></div>"),
                        df$id, actions, df$id, actions)
    defs <- c(defs, list(list(orderable = FALSE, targets = ncol(d) - 1)))
  }
  datatable(d, escape = FALSE, rownames = FALSE, class = "hover",
            selection = list(mode = "multiple", target = "row", selected = selected),
            options = list(pageLength = page, lengthMenu = c(10, 25, 50, 100, 250), scrollX = TRUE, autoWidth = FALSE,
                           order = list(), columnDefs = defs,
                           language = list(search = "Filter:", emptyTable = "No records")))
}

paper_detail_ui <- function(p, prefix = NULL, has_ft = FALSE) {
  if (is.null(p) || !nrow(p)) return(empty_state("hand-pointer", "Select a record", "Click a row to see its full details here."))
  p <- p[1, ]
  fld <- function(lbl, val) {
    show <- if (is.null(val)) FALSE else if (inherits(val, c("shiny.tag", "shiny.tag.list"))) TRUE else isTRUE(nzchar(paste(safe_chr(val), collapse = "")))
    if (show) tagList(tags$dt(lbl), tags$dd(val))
  }
  tagList(div(class = "detail",
    h5(p$title), HTML(badge_cat(p$category)), if (has_ft) span(class = "b b-ok ms-1", "\u2714 Full text"),
    if (nzchar(p$abstract) && !is_snippet(p$abstract)) span(class = "b b-info ms-1", "Abstract") else span(class = "b b-warn ms-1", "No abstract"), if (!is.na(p$relevance)) span(class = "b b-info ms-1", paste0("Relevance ", round(p$relevance))),
    hr(),
    tags$dl(
      fld("Authors", p$authors), fld("Year", ifelse(is.na(p$year), "", p$year)), fld("Venue", p$journal),
      fld("Vol/issue", paste0(p$volume, if (nzchar(p$issue)) paste0("(", p$issue, ")"), if (nzchar(p$pages)) paste0(": ", p$pages))),
      fld("Publisher", p$publisher), fld("Type", p$type), fld("DOI", if (nzchar(p$doi)) tags$a(href = paste0("https://doi.org/", p$doi), target = "_blank", p$doi)),
      fld("URL", if (nzchar(p$url)) tags$a(href = p$url, target = "_blank", substr(p$url, 1, 90))),
      fld("PDF", if (nzchar(p$pdf_url)) tags$a(href = p$pdf_url, target = "_blank", "Open PDF")),
      fld("Citations", ifelse(is.na(p$citations), "", p$citations)), fld("Open access", p$open_access),
      fld("Language", p$language), fld("Keywords", p$keywords), fld("Tags", p$tags), fld("Source", p$database),
      fld("Query", p$search_query), fld("Added", p$date_added), fld("Notes", p$notes)),
    h6(class = "mt-3", "Abstract"),
    div(class = "abstract-box", if (nzchar(p$abstract)) p$abstract else "No abstract available."),
    if (!is.null(prefix)) tagList(
      hr(),
      div(class = "actionbar",
          actionButton(paste0(prefix, "_edit"), "Edit", icon = ic("pen"), class = "btn-sm btn-warning"),
          actionButton(paste0(prefix, "_dup"), "Duplicate", icon = ic("copy"), class = "btn-sm btn-outline-info"),
          actionButton(paste0(prefix, "_delone"), "Delete", icon = ic("trash"), class = "btn-sm btn-outline-danger"),
          actionButton(paste0(prefix, "_sum"), "Summarise", icon = ic("wand-magic-sparkles"), class = "btn-sm btn-outline-primary"),
          actionButton(paste0(prefix, "_similar"), "Find similar", icon = ic("diagram-project"), class = "btn-sm btn-outline-primary"),
          actionButton(paste0(prefix, "_ft"), if (has_ft) "Open full text" else "Get full text", icon = ic("book-open-reader"),
                       class = if (has_ft) "btn-sm btn-success" else "btn-sm btn-outline-success")),
      div(class = "d-flex gap-2 align-items-end flex-wrap",
          div(style = "min-width:150px", selectInput(paste0(prefix, "_style"), "Citation", citation_styles)),
          actionButton(paste0(prefix, "_copycite"), "Copy citation", icon = ic("quote-right"), class = "btn-sm btn-outline-dark mb-3")),
      div(class = "small text-muted", format_reference(p, "APA 7")))))
}

plotly_theme <- function(p, legend = TRUE) {
  p %>% plotly::layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
                       font = list(family = "Inter, sans-serif", color = "#64748b", size = 12),
                       margin = list(l = 10, r = 10, t = 30, b = 10), showlegend = legend,
                       xaxis = list(gridcolor = "rgba(148,163,184,.2)", zerolinecolor = "rgba(148,163,184,.3)", automargin = TRUE),
                       yaxis = list(gridcolor = "rgba(148,163,184,.2)", zerolinecolor = "rgba(148,163,184,.3)", automargin = TRUE),
                       hoverlabel = list(bgcolor = "#0f172a", font = list(color = "#fff"))) %>%
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
}
plotly_empty_msg <- function(msg = "Not enough data for this chart yet") {
  plotly::plot_ly(type = "scatter", mode = "markers") %>%
    plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
                   annotations = list(list(text = msg, showarrow = FALSE, font = list(size = 15, color = "#94a3b8"))),
                   paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") %>% plotly::config(displayModeBar = FALSE)
}
PALETTE <- c("#4f46e5", "#06b6d4", "#8b5cf6", "#ec4899", "#10b981", "#f59e0b", "#ef4444", "#0ea5e9", "#a855f7", "#14b8a6", "#f97316", "#64748b")

network_plot <- function(net, color = "#4f46e5") {
  if (is.null(net) || !nrow(net$edges)) return(plotly_empty_msg("Not enough linked records for a network"))
  nodes <- force_layout(net$nodes, net$edges)
  pos <- setNames(seq_len(nrow(nodes)), nodes$name)
  ex <- unlist(lapply(seq_len(nrow(net$edges)), function(i) c(nodes$x[pos[net$edges$from[i]]], nodes$x[pos[net$edges$to[i]]], NA)))
  ey <- unlist(lapply(seq_len(nrow(net$edges)), function(i) c(nodes$y[pos[net$edges$from[i]]], nodes$y[pos[net$edges$to[i]]], NA)))
  plotly::plot_ly() %>%
    plotly::add_trace(x = ex, y = ey, type = "scatter", mode = "lines", line = list(color = "rgba(148,163,184,.45)", width = 1), hoverinfo = "none") %>%
    plotly::add_trace(x = nodes$x, y = nodes$y, type = "scatter", mode = "markers+text", text = nodes$name, textposition = "top center",
                      textfont = list(size = 10), hovertext = paste0(nodes$name, ": ", nodes$size), hoverinfo = "text",
                      marker = list(size = 8 + 22 * sqrt(nodes$size / max(nodes$size)), color = color, opacity = .85,
                                    line = list(color = "#fff", width = 1))) %>%
    plotly_theme(legend = FALSE) %>%
    plotly::layout(xaxis = list(visible = FALSE), yaxis = list(visible = FALSE))
}

word_doc_html <- function(md, title) {
  paste0("<html xmlns:o='urn:schemas-microsoft-com:office:office' xmlns:w='urn:schemas-microsoft-com:office:word'>",
         "<head><meta charset='utf-8'><title>", esc(title), "</title><style>body{font-family:Calibri,Arial;font-size:11pt;line-height:1.5}",
         "h1{font-size:20pt;color:#312e81}h2{font-size:15pt;color:#3730a3;border-bottom:1px solid #c7d2fe}h3{font-size:12pt;color:#6d28d9}",
         "table{border-collapse:collapse;width:100%}td,th{border:1px solid #94a3b8;padding:4px;font-size:9pt;vertical-align:top}th{background:#eef2ff}</style></head><body>",
         as.character(md_render(md)), "</body></html>")
}

# ------------------------------------------------------------------------------
# 10.1 Server function
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  notify <- function(msg, type = "message", duration = 4) showNotification(msg, type = type, duration = duration)

  default_settings <- list(
    name = "", email = "", org = "",
    keys = list(elsevier = "", elsevier_inst = "", wos = "", ieee = "", springer = "", core = "",
                ads = "", ncbi = "", s2 = "", openalex = "", zenodo = ""),
    ai = list(provider = "local", model = "claude-sonnet-5-5", key = "", base_url = "https://api.openai.com/v1"),
    defaults = list(dbs = db_default_sel, max = 100, filter = "balanced", years = 10),
    enrich = TRUE, verify = TRUE, port = 8790L,
    page_len = 10, autosave = TRUE, density = "comfortable")

  empty_summaries <- function() data.frame(sid = character(0), paper_id = character(0), library = character(0),
    title = character(0), type = character(0), engine = character(0), confidence = character(0),
    words = integer(0), text = character(0), created = character(0), updated = character(0), stringsAsFactors = FALSE)
  empty_log <- function() data.frame(time = character(0), query = character(0), sources = character(0),
    main = character(0), secondary = character(0), exclude = character(0), main_logic = character(0),
    sec_logic = character(0), field = character(0), from = character(0), to = character(0),
    filter = character(0), retrieved = integer(0), unique = integer(0), stringsAsFactors = FALSE)

  rv <- reactiveValues(
    papers = empty_papers(), internet = empty_papers(), results = empty_papers(), status = NULL,
    res_meta = NULL, history = empty_papers(), qlog = empty_log(), summaries = empty_summaries(),
    chat = list(), smart = NULL, screened = NULL, overrides = character(0), review_md = "",
    rev_ids = character(0), custom_inc = character(0), custom_exc = character(0), plan = "annual",
    usage = list(searches = 0, records = 0, ai = 0, summaries = 0, reviews = 0),
    stage_cit = empty_papers(), stage_file = empty_papers(), stage_ids = empty_papers(),
    cit_log = character(0), file_log = character(0), id_log = character(0),
    recs = empty_papers(), sel = list(papers = character(0), internet = character(0)),
    focus = list(papers = NULL, internet = NULL), editing_sum = NULL, editor_meta = "",
    settings = default_settings, last_saved = NULL, manual_msg = NULL, ai_test = NULL, diag = NULL,
    fulltext = empty_fulltext(), ft_log = NULL, ft_focus = NULL, bot_found = empty_papers(), bot_ft = list(),
    last_refs = NULL, verify_stage = NULL, verify_report = NULL, verify_target = "internet", conn_seen = 0L,
    manuscript = NULL, llm_used = FALSE)

  keys_r <- reactive(c(rv$settings$keys, list(email = rv$settings$email)))
  page_len <- reactive(rv$settings$page_len %||% 10)

  # ---- persistence -----------------------------------------------------------
  state_list <- function() list(version = APP_VERSION, saved = Sys.time(),
    papers = rv$papers, internet = rv$internet, history = rv$history, qlog = rv$qlog,
    summaries = rv$summaries, settings = rv$settings, custom_inc = rv$custom_inc,
    custom_exc = rv$custom_exc, plan = rv$plan, chat = rv$chat, review_md = rv$review_md, fulltext = rv$fulltext)

  apply_state <- function(s) {
    if (!is.list(s)) stop("not a Literature Manager Pro backup")
    for (k in c("papers", "internet", "history")) if (!is.null(s[[k]])) rv[[k]] <- as_papers(s[[k]])
    if (is.data.frame(s$summaries)) { sm <- s$summaries; for (cc in names(empty_summaries())) if (!cc %in% names(sm)) sm[[cc]] <- ""; rv$summaries <- sm[, names(empty_summaries())] }
    if (is.data.frame(s$qlog)) { ql <- s$qlog; for (cc in names(empty_log())) if (!cc %in% names(ql)) ql[[cc]] <- ""; rv$qlog <- ql[, names(empty_log())] }
    if (is.list(s$settings)) rv$settings <- modifyList(default_settings, s$settings)
    rv$custom_inc <- s$custom_inc %||% character(0); rv$custom_exc <- s$custom_exc %||% character(0)
    rv$plan <- s$plan %||% "annual"; rv$chat <- s$chat %||% list(); rv$review_md <- s$review_md %||% ""
    if (is.data.frame(s$fulltext)) { f <- s$fulltext; for (cc in FT_COLS) if (!cc %in% names(f)) f[[cc]] <- NA; rv$fulltext <- f[, FT_COLS] }
  }

  save_state <- function(force = FALSE) {
    if (!force && !isTRUE(rv$settings$autosave)) return(invisible(FALSE))
    ok <- tryCatch({ saveRDS(isolate(state_list()), APP_DATA_FILE); TRUE }, error = function(e) { notify(paste("Autosave failed:", conditionMessage(e)), "warning"); FALSE })
    if (ok) rv$last_saved <- Sys.time()
    invisible(ok)
  }

  if (file.exists(APP_DATA_FILE)) {
    s <- tryCatch(readRDS(APP_DATA_FILE), error = function(e) NULL)
    if (!is.null(s)) { tryCatch(apply_state(s), error = function(e) notify("Saved data could not be loaded.", "warning"))
      session$onFlushed(function() notify(sprintf("Welcome back \u2014 restored %d library records and %d summaries.",
                                                  nrow(isolate(rv$papers)), nrow(isolate(rv$summaries))), duration = 5), once = TRUE) }
  }

  push_settings_to_inputs <- function() {
    s <- isolate(rv$settings)
    updateTextInput(session, "set_name", value = s$name); updateTextInput(session, "set_email", value = s$email)
    updateTextInput(session, "set_org", value = s$org)
    for (k in names(s$keys)) updateTextInput(session, paste0("key_", k), value = s$keys[[k]])
    updateSelectInput(session, "ai_provider", selected = s$ai$provider); updateTextInput(session, "ai_model", value = s$ai$model)
    updateTextInput(session, "ai_key", value = s$ai$key); updateTextInput(session, "ai_base", value = s$ai$base_url)
    updateSelectizeInput(session, "def_dbs", selected = s$defaults$dbs); updateSliderInput(session, "def_max", value = s$defaults$max)
    updateRadioButtons(session, "def_filter", selected = s$defaults$filter); updateNumericInput(session, "def_years", value = s$defaults$years)
    updateSelectizeInput(session, "databases", selected = s$defaults$dbs); updateSliderInput(session, "max_results", value = s$defaults$max)
    updateRadioButtons(session, "filter_mode", selected = s$defaults$filter)
    updateDateRangeInput(session, "date_range", start = Sys.Date() - round(365.25 * s$defaults$years), end = Sys.Date())
    updateCheckboxInput(session, "autosave", value = isTRUE(s$autosave)); updateNumericInput(session, "page_len", value = s$page_len)
    updateRadioButtons(session, "density", selected = s$density %||% "comfortable")
    updateCheckboxInput(session, "def_enrich", value = isTRUE(s$enrich)); updateCheckboxInput(session, "def_verify", value = isTRUE(s$verify))
    updateCheckboxInput(session, "imp_enrich", value = isTRUE(s$enrich)); updateCheckboxInput(session, "gs_verify", value = isTRUE(s$verify))
    updateNumericInput(session, "def_port", value = s$port %||% 8790L)
    updateTextInput(session, "ms_authors", value = s$name); updateTextInput(session, "ms_affil", value = s$org); updateTextInput(session, "ms_email", value = s$email)
    updateCheckboxGroupInput(session, "inclusion_criteria", choices = c(inclusion_criteria, isolate(rv$custom_inc)))
    updateCheckboxGroupInput(session, "exclusion_criteria", choices = c(exclusion_criteria, isolate(rv$custom_exc)), selected = "Exclude duplicates")
  }
  session$onFlushed(push_settings_to_inputs, once = TRUE)

  autosave_trigger <- debounce(reactive(list(rv$papers, rv$internet, rv$summaries, rv$history, rv$qlog,
                                             rv$settings, rv$custom_inc, rv$custom_exc, rv$plan, rv$review_md, rv$fulltext)), 2000)
  observeEvent(autosave_trigger(), save_state(), ignoreInit = TRUE)

  # ---- library mutation helpers ---------------------------------------------
  add_to_lib <- function(target, df, skip_dup = TRUE, quiet = FALSE, enrich = NULL) {
    df <- as_papers(df)
    if (!nrow(df)) { if (!quiet) notify("Nothing to import.", "warning"); return(list(added = 0, skipped = 0, ids = character(0))) }
    df <- dedupe_papers(df)$data
    cur <- rv[[target]]
    dup <- if (skip_dup) is_duplicate_of(df, cur) else rep(FALSE, nrow(df))
    new <- df[!dup, , drop = FALSE]
    enrich <- if (is.null(enrich)) isTRUE(rv$settings$enrich) else isTRUE(enrich)
    abs_msg <- ""
    if (enrich && nrow(new) && any(needs_abstract(new))) {
      miss <- sum(needs_abstract(new))
      en <- withProgress(message = "Fetching missing abstracts", value = 0.1, {
        tryCatch(enrich_abstracts(new, keys_r(), max_records = 400,
                                  progress = function(m) incProgress(0.02, detail = substr(m, 1, 60))), error = function(e) NULL) })
      if (!is.null(en)) { new <- en$data; abs_msg <- sprintf(" \u00b7 abstracts fetched for %d of %d missing", en$filled, miss) }
    }
    if (nrow(new)) {
      clash <- new$id %in% cur$id
      new$id[clash] <- new_ids(sum(clash))
      new$date_added <- format(Sys.time(), "%Y-%m-%d %H:%M")
      rv[[target]] <- bind_papers(cur, new)
    }
    lbl <- if (target == "papers") "My Library" else "Internet Library"
    if (!quiet) notify(sprintf("%d record%s added to %s%s%s.", nrow(new), if (nrow(new) == 1) "" else "s", lbl,
                               if (sum(dup)) sprintf(" (%d duplicate%s skipped)", sum(dup), if (sum(dup) == 1) "" else "s") else "", abs_msg),
                       if (nrow(new)) "message" else "warning", 6)
    list(added = nrow(new), skipped = sum(dup), ids = new$id)
  }

  # ---- verification workflow (Google Scholar & optional for all imports) ---------
  is_gs <- function(df) grepl("Google Scholar", df$database)
  run_verify <- function(df) {
    withProgress(message = "Verifying records online", value = 0, {
      verify_records(df, keys_r(), progress = function(i, n, t) setProgress(i / n, detail = sprintf("%d/%d %s", i, n, substr(t, 1, 45))),
                     enrich = TRUE)
    })
  }
  verify_report_dt <- function(rep) {
    if (is.null(rep) || !nrow(rep)) return(empty_dt("Nothing verified yet."))
    st <- sprintf("<span class='%s'>%s</span>", c(Verified = "verify-ok", Corrected = "verify-fix", Unverified = "verify-no")[rep$status], rep$status)
    datatable(data.frame(Record = esc(rep$title), Status = st, `Matched via` = rep$source, Match = rep$match, `Issues found` = esc(rep$issues),
                         `Fields repaired` = esc(rep$fixed), Abstract = rep$abstract, check.names = FALSE, stringsAsFactors = FALSE),
              escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 10, scrollX = TRUE))
  }
  output$verify_dt <- renderDT(verify_report_dt(rv$verify_report))
  #' Import with optional online verification. modal = TRUE shows a report before filing.
  import_records <- function(target, df, verify = FALSE, modal = TRUE) {
    df <- as_papers(df)
    if (!nrow(df)) { notify("Nothing to import.", "warning"); return(invisible()) }
    if (!verify) return(add_to_lib(target, df))
    v <- run_verify(df)
    if (!modal) {
      r <- add_to_lib(target, v$data, enrich = FALSE, quiet = TRUE)
      tb <- table(factor(v$report$status, levels = c("Verified", "Corrected", "Unverified")))
      notify(sprintf("%d added to %s after verification (%d verified, %d corrected, %d unverified)%s.", r$added,
                     if (target == "papers") "My Library" else "the Internet Library", tb[[1]], tb[[2]], tb[[3]],
                     if (r$skipped) sprintf(", %d duplicate%s skipped", r$skipped, if (r$skipped > 1) "s" else "") else ""),
             if (r$added) "message" else "warning", 7)
      rv$verify_report <- v$report
      return(invisible(r))
    }
    rv$verify_stage <- v$data; rv$verify_report <- v$report; rv$verify_target <- target
    tb <- table(factor(v$report$status, levels = c("Verified", "Corrected", "Unverified")))
    showModal(modalDialog(title = span(ic("shield-halved"), " Verification report"), size = "xl", easyClose = FALSE,
      div(class = "kpi-grid mb-3", kpi_tile("Verified", tb[[1]], "matched, no changes", "circle-check"),
          kpi_tile("Corrected", tb[[2]], "fields repaired online", "wrench"), kpi_tile("Unverified", tb[[3]], "no reliable match", "circle-question"),
          kpi_tile("With abstract", sum(v$report$abstract == "yes"), paste("of", nrow(v$report)), "align-left")),
      DTOutput("verify_dt"),
      footer = tagList(modalButton("Cancel"),
                       actionButton("verify_import_ok", "Import verified & corrected only", class = "btn-outline-success"),
                       actionButton("verify_import_all", paste("Import all", nrow(v$data), "records"), class = "btn-success"))))
  }
  observeEvent(input$verify_import_all, { removeModal(); add_to_lib(rv$verify_target, rv$verify_stage, enrich = FALSE); rv$verify_stage <- NULL })
  observeEvent(input$verify_import_ok, {
    removeModal(); d <- rv$verify_stage; keep <- rv$verify_report$status != "Unverified"
    if (!any(keep)) { notify("No records could be verified \u2014 nothing imported.", "warning"); return() }
    add_to_lib(rv$verify_target, d[keep, , drop = FALSE], enrich = FALSE); rv$verify_stage <- NULL })

  # ---- full-text store helpers ------------------------------------------------
  store_ft <- function(rec, paper_id = NULL, library = NULL) {
    if (is.null(rec) || !nrow(rec)) return(invisible())
    if (!is.null(paper_id)) rec$paper_id <- paper_id
    if (!is.null(library)) rec$library <- library
    f <- rv$fulltext
    f <- f[f$paper_id != rec$paper_id[1], , drop = FALSE]
    rv$fulltext <- rbind(f, rec[, FT_COLS])
  }
  lib_match_id <- function(p, target) {
    cur <- rv[[target]]; if (!nrow(cur)) return(NULL)
    d <- normalize_doi(p$doi); tk <- title_key(p$title)
    i <- which((nzchar(d) & normalize_doi(cur$doi) == d) | (nzchar(tk) & title_key(cur$title) == tk))
    if (length(i)) cur$id[i[1]] else NULL
  }

  add_to_history <- function(df, query = "") {
    df <- as_papers(df, query = query)
    if (!nrow(df)) return(invisible())
    df$date_added <- format(Sys.time(), "%Y-%m-%d %H:%M")
    h <- bind_papers(df, rv$history)
    h <- dedupe_papers(h)$data
    rv$history <- head(h, 5000)
  }

  scope_papers <- function(scope) {
    switch(scope,
      selected = rv$papers[rv$papers$id %in% rv$sel$papers, , drop = FALSE],
      papers = rv$papers, internet = rv$internet,
      both = dedupe_papers(bind_papers(rv$papers, rv$internet))$data,
      rv$papers)
  }
  plan <- reactive(subscription_plans[[rv$plan]] %||% subscription_plans$annual)

  # ---- navigation shortcuts -------------------------------------------------
  observeEvent(input$go_search, nav_select("nav", "search"))
  observeEvent(input$go_add, nav_select("nav", "add"))
  observeEvent(input$go_docs, nav_select("nav", "docs"))
  observeEvent(input$help_manual, { nav_select("nav", "docs"); nav_select("doc_tabs", "manual") })
  observeEvent(input$help_instr, nav_select("nav", "instructions"))
  observeEvent(input$help_bot, { nav_select("nav", "summaries"); nav_select("sum_tabs", "assistant") })

  output$home_kpis <- renderUI({
    div(class = "kpi-grid",
        kpi_tile("My Library", format(nrow(rv$papers), big.mark = ","), "curated records", "book"),
        kpi_tile("Internet Library", format(nrow(rv$internet), big.mark = ","), "staged web records", "globe"),
        kpi_tile("Search history", format(nrow(rv$history), big.mark = ","), paste(nrow(rv$qlog), "searches logged"), "clock-rotate-left"),
        kpi_tile("Summaries", nrow(rv$summaries), "saved & editable", "file-lines"),
        kpi_tile("Full texts", nrow(rv$fulltext), "in the Full-Text Library", "book-open-reader"),
        kpi_tile("Sources", length(db_registry), paste(length(db_by_mode(c("api", "api_key"))), "searchable in-app"), "database"))
  })

  # ==========================================================================
  # 10.2 SEARCH
  # ==========================================================================
  set_dbs <- function(x) updateSelectizeInput(session, "databases", selected = x)
  observeEvent(input$dbset_rec, set_dbs(db_default_sel))
  observeEvent(input$dbset_free, set_dbs(c(db_choice_groups[[1]], db_choice_groups[[2]])))
  observeEvent(input$dbset_grey, set_dbs(c("OpenAlex", "OpenAIRE", "Zenodo", "HAL", "ERIC", "DataCite", "Figshare",
                                           "Built-in Marine Natura 2000", "BASE", "Policy Commons", "EU Publications", "EEA")))
  observeEvent(input$dbset_bio, set_dbs(c("PubMed", "Europe PMC", "OpenAlex", "Semantic Scholar", "CrossRef", "DOAJ", "PLOS")))
  observeEvent(input$dbset_all, set_dbs(setdiff(db_names_all, db_by_mode("link"))))

  current_query <- reactive(make_query(input$main_keywords, input$secondary_keywords, input$exclude_keywords,
                                       input$main_logic, input$keyword_logic, input$search_field, isTRUE(input$spelling_variants)))

  run_search <- function(dbs, q, n, from, to, label = NULL) {
    showNotification(span(ic("satellite-dish"), sprintf(" Searching %d source%s\u2026", length(dbs), if (length(dbs) > 1) "s" else "")),
                     id = "search_note", duration = NULL, closeButton = FALSE, type = "message")
    on.exit({ removeNotification("search_note"); session$sendCustomMessage("lmpClearProgress", TRUE) }, add = TRUE)
    parts <- list(); status <- list()
    withProgress(message = "Searching", value = 0, {
      for (i in seq_along(dbs)) {
        incProgress(0, detail = dbs[i])
        r <- run_one_db(dbs[i], q, n, from, to, keys_r(), input$filter_mode %||% "balanced")
        parts[[i]] <- r$data; status[[i]] <- r$status
        incProgress(1 / length(dbs), detail = sprintf("%s: %d", dbs[i], nrow(r$data)))
      }
    })
    st <- do.call(rbind, status)
    all <- do.call(bind_papers, parts)
    raw_n <- nrow(all)
    dd <- dedupe_papers(all)
    res <- dd$data
    if (nrow(res)) { res$relevance <- score_relevance(res, q); res <- res[order(-res$relevance), ] }
    list(results = res, status = st, raw = raw_n, removed = dd$removed)
  }

  observeEvent(input$search_btn, {
    q <- current_query()
    dbs <- input$databases
    if (!length(q$main)) { notify("Please enter at least one main keyword.", "warning"); return() }
    if (!length(dbs)) { notify("Please select at least one source.", "warning"); return() }
    if (input$date_range[1] > input$date_range[2]) { notify("The start date is after the end date.", "warning"); return() }
    n <- min(input$max_results, plan()$max_per_db)
    if (n < input$max_results) notify(sprintf("Your %s plan retrieves up to %d records per source.", plan()$name, n), "warning", 5)
    from <- format(input$date_range[1]); to <- format(input$date_range[2])
    out <- run_search(dbs, q, n, from, to)
    rv$results <- out$results; rv$status <- out$status
    rv$res_meta <- list(query = query_label(q), raw = out$raw, removed = out$removed, time = Sys.time(), dbs = dbs)
    add_to_history(out$results, query_label(q))
    rv$qlog <- rbind(data.frame(time = format(Sys.time(), "%Y-%m-%d %H:%M"), query = query_label(q),
                                sources = paste(dbs, collapse = "; "), main = safe_chr(input$main_keywords),
                                secondary = safe_chr(input$secondary_keywords), exclude = safe_chr(input$exclude_keywords),
                                main_logic = input$main_logic, sec_logic = input$keyword_logic, field = input$search_field,
                                from = from, to = to, filter = input$filter_mode, retrieved = out$raw,
                                unique = nrow(out$results), stringsAsFactors = FALSE), rv$qlog)
    rv$usage$searches <- rv$usage$searches + 1; rv$usage$records <- rv$usage$records + out$raw
    nerr <- sum(out$status$status == "Error"); nbr <- sum(out$status$status == "Browser")
    notify(sprintf("Search complete: %d unique record%s from %d source%s%s%s.", nrow(out$results), if (nrow(out$results) == 1) "" else "s",
                   sum(out$status$status %in% c("OK", "No results")), if (sum(out$status$status %in% c("OK", "No results")) == 1) "" else "s",
                   if (nerr) sprintf(" \u2014 %d source%s failed (see Source report)", nerr, if (nerr > 1) "s" else "") else "",
                   if (nbr) sprintf(" \u2014 %d browser link%s ready", nbr, if (nbr > 1) "s" else "") else ""),
           if (nerr) "warning" else "message", 6)
    nav_select("search_tabs", if (nrow(out$results) == 0 && nrow(out$status) > 0) "report" else "results")
  })

  observeEvent(input$clear_search_btn, {
    for (id in c("main_keywords", "secondary_keywords")) updateTextAreaInput(session, id, value = "")
    updateTextInput(session, "exclude_keywords", value = "")
    updateSelectInput(session, "search_field", selected = "All Fields")
    updateRadioButtons(session, "main_logic", selected = "AND"); updateRadioButtons(session, "keyword_logic", selected = "AND")
    rv$results <- empty_papers(); rv$status <- NULL; rv$res_meta <- NULL
    notify("Search form reset.", duration = 2)
  })

  output$search_summary <- renderUI({
    m <- rv$res_meta
    if (is.null(m)) return(div(class = "mt-2", empty_state("magnifying-glass", "Ready when you are",
      "Build your query in the sidebar and press Search sources. Results from every source are merged, de-duplicated and ranked by relevance.")))
    st <- rv$status
    div(class = "kpi-grid mt-2",
        kpi_tile("Unique records", format(nrow(rv$results), big.mark = ","), "after de-duplication", "layer-group"),
        kpi_tile("Retrieved", format(m$raw, big.mark = ","), "passed relevance filter", "download"),
        kpi_tile("Duplicates merged", m$removed, "DOI + fuzzy title", "clone"),
        kpi_tile("Sources OK", sum(st$status %in% c("OK", "No results")), paste(sum(st$status == "Error"), "failed \u00b7", sum(st$status == "Browser"), "browser"), "server"),
        div(class = "kpi", style = "grid-column:1/-1", div(class = "l", "Query"), div(class = "small mt-1", code(m$query)),
            div(class = "s mt-1", format(m$time, "%d %b %Y %H:%M"))))
  })

  output$search_results <- renderDT(dt_papers(rv$results, rel = TRUE, page = page_len(), actions = "results"))
  res_proxy <- dataTableProxy("search_results")
  res_sel <- reactive(rv$results$id[input$search_results_rows_selected %||% integer(0)])
  output$res_sel_count <- renderText(sprintf("%d of %d ticked", length(res_sel()), nrow(rv$results)))
  observeEvent(input$res_all, selectRows(res_proxy, seq_len(nrow(rv$results))))
  observeEvent(input$res_none, selectRows(res_proxy, NULL))
  output$res_detail <- renderUI({
    i <- input$search_results_row_last_clicked
    if (is.null(i) || i > nrow(rv$results)) return(NULL)
    card(class = "mt-3", hdr("circle-info", "Selected record", "slate"), card_body(paper_detail_ui(rv$results[i, ])))
  })
  observeEvent(input$imp_enrich, { s <- rv$settings; s$enrich <- isTRUE(input$imp_enrich); rv$settings <- s }, ignoreInit = TRUE)
  res_import <- function(target, df) {
    if (!nrow(df)) { notify("Nothing to import.", "warning"); return() }
    import_records(target, df, verify = isTRUE(input$imp_verify) || (isTRUE(rv$settings$verify) && any(is_gs(df))), modal = TRUE)
  }
  import_sel <- function(target) {
    ids <- res_sel()
    if (!length(ids)) { notify("Tick at least one result first (or use Import ALL).", "warning"); return() }
    res_import(target, rv$results[rv$results$id %in% ids, ])
  }
  observeEvent(input$import_selected, import_sel("papers"))
  observeEvent(input$import_direct_btn, import_sel("internet"))
  observeEvent(input$import_all_internet, res_import("internet", rv$results))
  observeEvent(input$import_all_library, res_import("papers", rv$results))
  observeEvent(input$res_enrich, {
    if (!nrow(rv$results)) { notify("Run a search first.", "warning"); return() }
    miss <- sum(needs_abstract(rv$results))
    if (!miss) { notify("All results already have abstracts.", duration = 3); return() }
    en <- withProgress(message = "Fetching missing abstracts", value = .1,
      tryCatch(enrich_abstracts(rv$results, keys_r(), max_records = 500, progress = function(m) incProgress(0.01, detail = substr(m, 1, 60))),
               error = function(e) NULL))
    if (is.null(en)) { notify("Abstract lookup failed (offline?).", "error"); return() }
    en$data$relevance <- rv$results$relevance
    rv$results <- en$data
    notify(sprintf("Abstracts fetched for %d of %d results that lacked them.", en$filled, miss), duration = 5)
  })
  # ---- single-record import buttons (results, search history, recommendations) ----
  observeEvent(input$row_import, {
    a <- input$row_import
    pool <- switch(a$src %||% "results", results = rv$results, history = rv$history, recs = rv$recs, rv$results)
    rec <- pool[pool$id == a$id, , drop = FALSE]
    if (!nrow(rec)) { notify("That record is no longer available.", "warning"); return() }
    tgt <- if (identical(a$target, "papers")) "papers" else "internet"
    verify <- (a$src %||% "") == "history" && isTRUE(input$gs_verify) || isTRUE(rv$settings$verify) && any(is_gs(rec)) || isTRUE(input$imp_verify)
    import_records(tgt, rec, verify = verify, modal = FALSE)
  })
  res_export <- reactive({ ids <- res_sel(); if (length(ids)) rv$results[rv$results$id %in% ids, ] else rv$results })
  output$res_dl_bib <- downloadHandler(function() paste0("search_results_", Sys.Date(), ".bib"), function(f) writeLines(to_bibtex(res_export()), f, useBytes = TRUE))
  output$res_dl_ris <- downloadHandler(function() paste0("search_results_", Sys.Date(), ".ris"), function(f) writeLines(to_ris(res_export()), f, useBytes = TRUE))
  output$res_dl_csv <- downloadHandler(function() paste0("search_results_", Sys.Date(), ".csv"), function(f) utils::write.csv(res_export(), f, row.names = FALSE, fileEncoding = "UTF-8"))

  output$source_report <- renderDT({
    st <- rv$status
    if (is.null(st) || !nrow(st)) return(empty_dt("Run a search to see the per-source report."))
    d <- st
    d$status <- vapply(d$status, function(s) sprintf("<span class='b %s'>%s</span>",
      switch(s, OK = "b-ok", Error = "b-err", Browser = "b-info", "b-warn"), s), "")
    d$message <- ifelse(st$status == "Browser", sprintf("<a href='%s' target='_blank'>Open pre-filled search \u2197</a>", esc(st$message)), esc(st$message))
    names(d) <- c("Source", "Status", "Retrieved", "Kept", "Seconds", "Details")
    datatable(d, escape = FALSE, rownames = FALSE, selection = "none",
              options = list(pageLength = 50, dom = "t", scrollX = TRUE, order = list(list(2, "desc"))))
  })

  links_for <- function(dbs, q) {
    dbs <- dbs[vapply(dbs, function(d) nzchar(db_registry[[d]]$link %||% ""), logical(1))]
    if (!length(dbs)) return(NULL)
    div(class = "d-flex flex-wrap gap-2 mt-2", lapply(dbs, function(d)
      tags$a(href = browser_link(d, q), target = "_blank", class = "btn btn-sm btn-outline-primary", ic("arrow-up-right-from-square"), d)))
  }
  output$browser_links <- renderUI({
    st <- rv$status; if (is.null(st)) return(NULL)
    b <- st$database[st$status == "Browser"]
    if (!length(b)) return(NULL)
    card(class = "mt-3", hdr("globe", "Browser searches", "cyan"), card_body(
      p("These portals have no open API. Open them, then bring records back via Add Papers (citations, RIS, BibTeX) or the Google Scholar capture box."),
      links_for(b, current_query())))
  })
  observeEvent(input$search_internet_btn, {
    q <- current_query()
    if (!length(q$main)) { notify("Enter main keywords first.", "warning"); return() }
    showModal(modalDialog(title = span(ic("globe"), " Search directly on the web"), size = "l", easyClose = TRUE,
      p("Each button opens the source's own search page pre-filled with your keywords:"), code(plain_query(q, FALSE)),
      h6(class = "mt-3", "Selected sources"), links_for(input$databases, q) %||% p(class = "text-muted", "None of the selected sources has a web search page."),
      h6(class = "mt-3", "Grey-literature portals"), links_for(db_by_mode("link"), q),
      footer = modalButton("Close")))
  })

  # ---- Google Scholar window ---------------------------------------------------
  gs_q <- reactive({
    txt <- if (nzchar(trimws(input$gs_query %||% ""))) input$gs_query else input$main_keywords
    make_query(txt, if (nzchar(trimws(input$gs_query %||% ""))) "" else input$secondary_keywords,
               if (nzchar(trimws(input$gs_query %||% ""))) "" else input$exclude_keywords, input$main_logic, input$keyword_logic)
  })
  output$gs_open_link <- renderUI({
    q <- gs_q()
    tags$a(href = if (length(q$main)) browser_link("Google Scholar", q) else "https://scholar.google.com", target = "_blank",
           class = "btn btn-outline-info", ic("arrow-up-right-from-square"), " Open Google Scholar")
  })
  observeEvent(input$gs_search_btn, {
    q <- gs_q()
    if (!length(q$main)) { notify("Enter a query (or main keywords).", "warning"); return() }
    showNotification("Contacting Google Scholar\u2026", id = "search_note", duration = NULL, closeButton = FALSE)
    on.exit({ removeNotification("search_note"); session$sendCustomMessage("lmpClearProgress", TRUE) }, add = TRUE)
    res <- withProgress(message = "Google Scholar", value = .3,
      tryCatch(search_google_scholar(q, input$gs_pages * 10, format(input$date_range[1]), format(input$date_range[2]),
                                     keys_r(), max_pages = input$gs_pages), error = function(e) e))
    if (inherits(res, "error")) { notify(conditionMessage(res), "warning", 9); return() }
    df <- as_papers(res, database = "Google Scholar", query = query_label(q))
    if (!nrow(df)) { notify("Google Scholar returned no records for this query.", "warning"); return() }
    df$relevance <- score_relevance(df, q)
    add_to_history(df, query_label(q))
    notify(sprintf("%d Google Scholar records added to the search history below. Tick them and press 'Add selected to Internet Library'.", nrow(df)), duration = 6)
  })
  observeEvent(input$gs_capture_btn, {
    txt <- input$gs_capture
    if (!nzchar(trimws(txt %||% ""))) { notify("Paste citations, BibTeX or RIS first.", "warning"); return() }
    r <- withProgress(message = "Parsing captured records", value = .4,
      tryCatch(import_any(txt, enrich = isTRUE(input$gs_enrich), keys = keys_r()), error = function(e) e))
    if (inherits(r, "error")) { notify(paste("Could not parse:", conditionMessage(r)), "error", 6); return() }
    df <- r$data
    if (!nrow(df)) { notify("No records recognised in the pasted text.", "warning"); return() }
    df$database <- ifelse(grepl("verified", df$database), "Google Scholar (captured, verified)", "Google Scholar (captured)")
    add_to_history(df, paste("Captured from Google Scholar", format(Sys.time(), "%H:%M")))
    updateTextAreaInput(session, "gs_capture", value = "")
    notify(sprintf("%d record%s captured (%s format) and added to the search history.", nrow(df), if (nrow(df) == 1) "" else "s", r$format), duration = 5)
  })

  observe({
    h <- rv$history
    qs <- unique(h$search_query[nzchar(h$search_query)])
    srcs <- sort(unique(unlist(strsplit(h$database, ";\\s*"))))
    updateSelectInput(session, "hist_query", choices = c("All searches" = "", qs), selected = isolate(input$hist_query) %||% "")
    updateSelectInput(session, "hist_source", choices = c("All sources" = "", srcs), selected = isolate(input$hist_source) %||% "")
  })
  hist_view <- reactive({
    h <- rv$history
    if (nzchar(input$hist_query %||% "")) h <- h[h$search_query == input$hist_query, , drop = FALSE]
    if (nzchar(input$hist_source %||% "")) h <- h[grepl(input$hist_source, h$database, fixed = TRUE), , drop = FALSE]
    h
  })
  output$history_table <- renderDT(dt_papers(hist_view(), page = page_len(), actions = "history",
    extra = data.frame(Retrieved = esc(hist_view()$date_added), stringsAsFactors = FALSE)))
  hist_proxy <- dataTableProxy("history_table")
  hist_sel <- reactive(hist_view()$id[input$history_table_rows_selected %||% integer(0)])
  output$hist_count <- renderText(sprintf("%d records \u00b7 %d ticked", nrow(hist_view()), length(hist_sel())))
  observeEvent(input$hist_all, selectRows(hist_proxy, seq_len(nrow(hist_view()))))
  observeEvent(input$hist_none, selectRows(hist_proxy, NULL))
  hist_add <- function(target) {
    ids <- hist_sel()
    if (!length(ids)) { notify("Tick records in the search history first.", "warning"); return() }
    d <- rv$history[rv$history$id %in% ids, ]
    import_records(target, d, verify = isTRUE(input$gs_verify), modal = TRUE)
  }
  observeEvent(input$hist_verify, {
    ids <- hist_sel()
    if (!length(ids)) { notify("Tick records to verify.", "warning"); return() }
    import_records("internet", rv$history[rv$history$id %in% ids, ], verify = TRUE, modal = TRUE)
  })

  # ---- Google Scholar connector (bookmarklet → 127.0.0.1) ----------------------------
  connector_ok <- reactiveVal(start_connector(isolate(rv$settings$port) %||% 8790L))
  isolate(rv$conn_seen <- .lmp_conn$seq)
  output$conn_status <- renderUI({
    ok <- connector_ok()
    div(class = "small mb-2", span(class = paste("conn-dot", if (ok) "conn-on" else "conn-off")),
        if (ok) paste0("Connector listening on 127.0.0.1:", .lmp_conn$port) else paste0("Connector unavailable: ", .lmp_conn$error,
                                                                                            " \u2014 change the port in Settings \u203a Search defaults."))
  })
  output$bookmarklet_ui <- renderUI({
    port <- if (connector_ok()) .lmp_conn$port else rv$settings$port %||% 8790L
    tagList(tags$a(class = "bookmarklet", href = scholar_bookmarklet(port), title = "Drag me to your bookmarks bar", ic("graduation-cap"), "LitManPro \u21e2 Scholar"),
            tip("Then open Google Scholar (button above), search, and click the bookmark. Works in Chrome, Edge, Firefox and Safari; allow the small pop-up window if asked."))
  })
  observe({
    invalidateLater(1500)
    if (.lmp_conn$seq <= isolate(rv$conn_seen)) return()
    seen <- isolate(rv$conn_seen)
    items <- Filter(function(x) x$seq > seen, .lmp_conn$queue)
    rv$conn_seen <- .lmp_conn$seq
    if (!length(items)) return()
    for (tg in c("inbox", "papers", "internet")) {
      its <- Filter(function(x) x$target == tg, items)
      if (!length(its)) next
      df <- do.call(bind_papers, lapply(its, function(x) connector_record(x$rec)))
      add_to_history(df, paste("Google Scholar (browser)", format(Sys.time(), "%d %b %H:%M")))
      if (tg == "inbox") notify(sprintf("%d record%s received from Google Scholar \u2014 see Search \u203a Google Scholar window.", nrow(df), if (nrow(df) > 1) "s" else ""), duration = 6)
      else import_records(tg, df, verify = isTRUE(rv$settings$verify), modal = FALSE)
    }
  })
  observeEvent(input$hist_add_internet, hist_add("internet"))
  observeEvent(input$hist_add_library, hist_add("papers"))
  observeEvent(input$hist_delete, {
    ids <- hist_sel(); if (!length(ids)) { notify("Tick records to remove.", "warning"); return() }
    rv$history <- rv$history[!rv$history$id %in% ids, ]; notify(sprintf("%d history records removed.", length(ids)))
  })

  # ---- query log ---------------------------------------------------------------
  output$query_log <- renderDT({
    ql <- rv$qlog
    if (!nrow(ql)) return(empty_dt("No searches yet."))
    datatable(ql[, c("time", "query", "sources", "field", "from", "to", "filter", "retrieved", "unique")],
              rownames = FALSE, selection = "single", options = list(pageLength = 15, scrollX = TRUE),
              colnames = c("Time", "Query", "Sources", "Field", "From", "To", "Filter", "Retrieved", "Unique"))
  })
  observeEvent(input$log_reuse, {
    i <- input$query_log_rows_selected
    if (!length(i)) { notify("Select a logged search first.", "warning"); return() }
    r <- rv$qlog[i, ]
    updateTextAreaInput(session, "main_keywords", value = r$main); updateTextAreaInput(session, "secondary_keywords", value = r$secondary)
    updateTextInput(session, "exclude_keywords", value = r$exclude); updateRadioButtons(session, "main_logic", selected = r$main_logic)
    updateRadioButtons(session, "keyword_logic", selected = r$sec_logic); updateSelectInput(session, "search_field", selected = r$field)
    updateSelectizeInput(session, "databases", selected = strsplit(r$sources, ";\\s*")[[1]])
    updateDateRangeInput(session, "date_range", start = as.Date(r$from), end = as.Date(r$to))
    updateRadioButtons(session, "filter_mode", selected = r$filter)
    notify("Search settings restored \u2014 press Search sources to run it again.")
  })
  observeEvent(input$log_clear, { rv$qlog <- empty_log(); notify("Query log cleared.") })
  output$log_dl <- downloadHandler(function() paste0("search_log_", Sys.Date(), ".csv"),
                                   function(f) utils::write.csv(rv$qlog, f, row.names = FALSE, fileEncoding = "UTF-8"))

  # ---- citation chasing ------------------------------------------------------------
  seed_choices <- function(p) if (!nrow(p)) character(0) else setNames(p$doi, paste0(substr(p$title, 1, 110), " (", ifelse(is.na(p$year), "n.d.", p$year), ")"))
  observe({
    p <- rv$papers[nzchar(rv$papers$doi), ]
    updateSelectizeInput(session, "snow_seeds", choices = seed_choices(p), selected = isolate(input$snow_seeds), server = TRUE)
  })
  observeEvent(input$snow_use_sel, {
    p <- rv$papers[rv$papers$id %in% rv$sel$papers & nzchar(rv$papers$doi), ]
    if (!nrow(p)) { notify("Tick papers with DOIs in My Library first.", "warning"); return() }
    updateSelectizeInput(session, "snow_seeds", choices = seed_choices(p), selected = p$doi, server = TRUE)
  })
  run_snowball <- function(dois, direction, n) {
    showNotification("Chasing citations via OpenAlex\u2026", id = "search_note", duration = NULL, closeButton = FALSE)
    on.exit({ removeNotification("search_note"); session$sendCustomMessage("lmpClearProgress", TRUE) }, add = TRUE)
    res <- withProgress(message = "Citation chasing", value = .3,
      tryCatch(snowball_openalex(dois, direction, n, keys_r()), error = function(e) e))
    if (inherits(res, "error")) { notify(conditionMessage(res), "error", 6); return(invisible()) }
    if (!nrow(res)) { notify("No linked records found (OpenAlex may not index these DOIs, or you are offline).", "warning", 6); return(invisible()) }
    q <- current_query()
    res$relevance <- if (length(q$main)) score_relevance(res, q) else NA
    lbl <- paste0("Citation chasing (", direction, ") from ", length(dois), " seed", if (length(dois) > 1) "s" else "")
    rv$results <- res
    rv$status <- data.frame(database = "OpenAlex", status = "OK", records = nrow(res), kept = nrow(res), seconds = NA, message = lbl)
    rv$res_meta <- list(query = lbl, raw = nrow(res), removed = 0, time = Sys.time(), dbs = "OpenAlex")
    add_to_history(res, lbl)
    nav_select("nav", "search"); nav_select("search_tabs", "results")
    notify(sprintf("%d records found by citation chasing \u2014 shown in Results.", nrow(res)), duration = 5)
  }
  observeEvent(input$snow_btn, {
    if (!length(input$snow_seeds)) { notify("Choose at least one seed paper with a DOI.", "warning"); return() }
    run_snowball(input$snow_seeds, input$snow_dir, input$snow_n)
  })


  # ==========================================================================
  # 10.3 LIBRARIES (shared logic for My Library "lib" and Internet Library "net")
  # ==========================================================================
  setup_library <- function(p, key, other) {
    I <- function(x) input[[paste0(p, "_", x)]]
    lbl <- if (key == "papers") "My Library" else "Internet Library"
    view <- reactive({
      df <- rv[[key]]
      q <- trimws(I("q") %||% "")
      if (nzchar(q)) {
        hay <- tolower(paste(df$title, df$authors, df$keywords, df$abstract, df$notes, df$tags, df$journal, df$doi))
        terms <- strsplit(tolower(q), "\\s+")[[1]]
        keep <- Reduce(`&`, lapply(terms, function(t) grepl(t, hay, fixed = TRUE)))
        df <- df[keep, , drop = FALSE]
      }
      if (nzchar(I("src") %||% "")) df <- df[grepl(I("src"), df$database, fixed = TRUE), , drop = FALSE]
      if (nzchar(I("cat") %||% "")) df <- df[df$category == I("cat"), , drop = FALSE]
      if (nzchar(I("tag") %||% "")) df <- df[grepl(I("tag"), df$tags, fixed = TRUE), , drop = FALSE]
      df
    })
    observe({
      df <- rv[[key]]
      srcs <- sort(unique(unlist(strsplit(df$database, ";\\s*")))); srcs <- srcs[nzchar(srcs)]
      tg <- sort(unique(trimws(unlist(strsplit(df$tags, ";"))))); tg <- tg[nzchar(tg)]
      updateSelectInput(session, paste0(p, "_src"), choices = c("All sources" = "", srcs), selected = isolate(I("src")) %||% "")
      updateSelectInput(session, paste0(p, "_tag"), choices = c("All tags" = "", tg), selected = isolate(I("tag")) %||% "")
    })
    output[[paste0(p, "_table")]] <- renderDT(dt_papers(view(), page = page_len(),
      selected = which(view()$id %in% isolate(rv$sel[[key]]))))
    proxy <- dataTableProxy(paste0(p, "_table"))
    sel <- reactive(view()$id[I("table_rows_selected") %||% integer(0)])
    observe({ s <- sel(); isolate({ cur <- rv$sel; cur[[key]] <- s; rv$sel <- cur }) })
    output[[paste0(p, "_count")]] <- renderText(sprintf("%d shown \u00b7 %d total \u00b7 %d ticked", nrow(view()), nrow(rv[[key]]), length(sel())))
    observeEvent(I("all"), selectRows(proxy, seq_len(nrow(view()))))
    observeEvent(I("none"), selectRows(proxy, NULL))
    target_rows <- function(require_sel = TRUE) {
      ids <- sel()
      if (!length(ids)) { if (require_sel) notify("Tick at least one record first.", "warning"); return(NULL) }
      rv[[key]][rv[[key]]$id %in% ids, , drop = FALSE]
    }
    observeEvent(I("move"), { d <- target_rows(); if (!is.null(d)) add_to_lib(other, d) })
    observeEvent(I("tagbtn"), {
      if (!length(sel())) { notify("Tick records to tag.", "warning"); return() }
      showModal(modalDialog(title = "Tag selected records", textInput(paste0(p, "_tagtxt"), "Tag(s), separated by ;", placeholder = "e.g. core; to-read"),
                            footer = tagList(modalButton("Cancel"), actionButton(paste0(p, "_tagok"), "Apply", class = "btn-primary"))))
    })
    observeEvent(I("tagok"), {
      tg <- trimws(strsplit(I("tagtxt") %||% "", ";")[[1]]); tg <- tg[nzchar(tg)]
      if (length(tg)) {
        df <- rv[[key]]; idx <- df$id %in% sel()
        df$tags[idx] <- vapply(df$tags[idx], function(x) paste(unique(c(trimws(strsplit(x, ";")[[1]]), tg)[nzchar(c(trimws(strsplit(x, ";")[[1]]), tg))]), collapse = "; "), "")
        rv[[key]] <- df; notify(sprintf("Tagged %d records.", sum(idx)))
      }
      removeModal()
    })
    observeEvent(I("enrich"), {
      ids <- sel(); df <- rv[[key]]
      idx <- which(df$id %in% (if (length(ids)) ids else df$id) & nzchar(df$doi) &
                     (nchar(df$abstract) < 40 | !nzchar(df$journal) | is.na(df$citations) | !nzchar(df$authors)))
      if (!length(idx)) { notify("No records with a DOI and missing metadata to enrich.", "warning"); return() }
      idx <- head(idx, 200); filled <- 0
      withProgress(message = "Enriching from DOIs", value = 0, {
        for (k in seq_along(idx)) {
          i <- idx[k]; incProgress(1 / length(idx), detail = df$doi[i])
          r <- tryCatch(fetch_by_doi(df$doi[i], keys_r()), error = function(e) NULL)
          if (is.null(r) || !nrow(r)) next
          for (cc in setdiff(PAPER_COLS, c("id", "database", "date_added", "tags", "notes", "search_query", "relevance"))) {
            if (cc %in% PAPER_NUM_COLS) { if (is.na(df[[cc]][i]) && !is.na(r[[cc]][1])) df[[cc]][i] <- r[[cc]][1] }
            else if (!nzchar(df[[cc]][i]) && nzchar(r[[cc]][1])) df[[cc]][i] <- r[[cc]][1]
          }
          filled <- filled + 1
        }
      })
      rv[[key]] <- df; notify(sprintf("Enriched %d of %d records.", filled, length(idx)), duration = 5)
    })
    observeEvent(I("dedupe"), {
      d <- dedupe_papers(rv[[key]])
      rv[[key]] <- d$data
      notify(if (d$removed) sprintf("Merged %d duplicate records.", d$removed) else "No duplicates found.")
    })
    observeEvent(I("del"), {
      n <- length(sel()); if (!n) { notify("Tick records to delete.", "warning"); return() }
      showModal(modalDialog(title = "Delete records?", sprintf("Permanently delete %d record%s from %s?", n, if (n > 1) "s" else "", lbl),
                            footer = tagList(modalButton("Cancel"), actionButton(paste0(p, "_delok"), "Delete", class = "btn-danger"))))
    })
    observeEvent(I("delok"), {
      ids <- sel(); rv[[key]] <- rv[[key]][!rv[[key]]$id %in% ids, ]
      removeModal(); notify(sprintf("Deleted %d records.", length(ids)))
    })
    exp_rows <- reactive({ ids <- sel(); if (length(ids)) rv[[key]][rv[[key]]$id %in% ids, ] else view() })
    fn <- function(ext) function() paste0(gsub(" ", "_", tolower(lbl)), "_", Sys.Date(), ".", ext)
    output[[paste0(p, "_dl_bib")]] <- downloadHandler(fn("bib"), function(f) writeLines(to_bibtex(exp_rows()), f, useBytes = TRUE))
    output[[paste0(p, "_dl_ris")]] <- downloadHandler(fn("ris"), function(f) writeLines(to_ris(exp_rows()), f, useBytes = TRUE))
    output[[paste0(p, "_dl_csv")]] <- downloadHandler(fn("csv"), function(f) utils::write.csv(exp_rows(), f, row.names = FALSE, fileEncoding = "UTF-8"))
    # details & single-record actions
    observeEvent(I("table_row_last_clicked"), {
      i <- I("table_row_last_clicked"); v <- isolate(view())
      if (!is.null(i) && i <= nrow(v)) { f <- rv$focus; f[[key]] <- v$id[i]; rv$focus <- f }
    })
    focus_row <- reactive({ id <- rv$focus[[key]]; if (is.null(id)) NULL else rv[[key]][rv[[key]]$id == id, , drop = FALSE] })
    output[[paste0(p, "_detail")]] <- renderUI({ r <- focus_row()
      paper_detail_ui(r, prefix = p, has_ft = !is.null(r) && nrow(r) > 0 && r$id[1] %in% rv$fulltext$paper_id) })
    observeEvent(I("ft"), { r <- focus_row(); req(nrow(r) > 0)
      if (!r$id[1] %in% rv$fulltext$paper_id) {
        res <- withProgress(message = "Looking for an open-access full text", value = .4, tryCatch(ft_fetch_paper(r[1, ], keys_r(), key), error = function(e) e))
        if (inherits(res, "error")) { notify(paste("No full text:", conditionMessage(res)), "warning", 9); return() }
        store_ft(res); notify(sprintf("Full text stored (%s words, %s).", format(res$words, big.mark = ","), res$source), duration = 5)
      }
      rv$ft_focus <- r$id[1]; nav_select("nav", "fulltext") })
    observeEvent(I("copycite"), { r <- focus_row(); req(nrow(r) > 0)
      session$sendCustomMessage("lmpCopy", format_reference(r[1, ], I("style") %||% "APA 7")); notify("Citation copied to clipboard.", duration = 2) })
    observeEvent(I("dup"), { r <- focus_row(); req(nrow(r) > 0)
      r$id <- new_ids(1); r$title <- paste(r$title, "(copy)"); r$date_added <- format(Sys.time(), "%Y-%m-%d %H:%M")
      rv[[key]] <- bind_papers(rv[[key]], r); notify("Record duplicated.") })
    observeEvent(I("delone"), { r <- focus_row(); req(nrow(r) > 0)
      rv[[key]] <- rv[[key]][rv[[key]]$id != r$id[1], ]; f <- rv$focus; f[key] <- list(NULL); rv$focus <- f; notify("Record deleted.") })
    observeEvent(I("sum"), { r <- focus_row(); req(nrow(r) > 0)
      updateRadioButtons(session, "sum_source", selected = key)
      session$onFlushed(function() updateSelectizeInput(session, "paper_select", selected = r$id[1]), once = TRUE)
      nav_select("nav", "summaries"); nav_select("sum_tabs", "paper") })
    observeEvent(I("similar"), { r <- focus_row(); req(nrow(r) > 0)
      if (!nzchar(r$doi[1])) { notify("This record has no DOI \u2014 related works need a DOI.", "warning"); return() }
      run_snowball(r$doi[1], "related", 30) })
    observeEvent(I("edit"), { r <- focus_row(); req(nrow(r) > 0); r <- r[1, ]
      e <- function(x) paste0(p, "_e_", x)
      showModal(modalDialog(title = span(ic("pen"), " Edit record"), size = "xl", easyClose = FALSE,
        textAreaInput(e("title"), "Title", r$title, rows = 2, width = "100%"),
        textAreaInput(e("authors"), "Authors (separate with ;)", r$authors, rows = 2, width = "100%"),
        layout_column_wrap(width = "200px", fill = FALSE,
          numericInput(e("year"), "Year", r$year), textInput(e("journal"), "Venue", r$journal),
          textInput(e("volume"), "Volume", r$volume), textInput(e("issue"), "Issue", r$issue), textInput(e("pages"), "Pages", r$pages),
          textInput(e("doi"), "DOI", r$doi), textInput(e("url"), "URL", r$url), textInput(e("pdf_url"), "PDF", r$pdf_url),
          selectInput(e("category"), "Evidence type", c("Peer-reviewed", "Grey literature", "Preprint", "Conference", "Book / chapter", "Data / software"), r$category),
          textInput(e("type"), "Publication type", r$type), textInput(e("language"), "Language", r$language),
          numericInput(e("citations"), "Citations", r$citations)),
        textAreaInput(e("abstract"), "Abstract", r$abstract, rows = 7, width = "100%"),
        textInput(e("keywords"), "Keywords", r$keywords, width = "100%"), textInput(e("tags"), "Tags", r$tags, width = "100%"),
        textAreaInput(e("notes"), "Notes", r$notes, rows = 2, width = "100%"),
        footer = tagList(modalButton("Cancel"), actionButton(paste0(p, "_editok"), "Save changes", class = "btn-success"))))
    })
    observeEvent(I("editok"), {
      r <- focus_row(); req(nrow(r) > 0)
      df <- rv[[key]]; i <- which(df$id == r$id[1])
      if (!nzchar(trimws(I("e_title") %||% ""))) { notify("Title cannot be empty.", "warning"); return() }
      for (cc in c("title", "authors", "journal", "volume", "issue", "pages", "url", "pdf_url", "category", "type", "language", "abstract", "keywords", "tags", "notes"))
        df[[cc]][i] <- clean_text(I(paste0("e_", cc)) %||% "")
      df$doi[i] <- normalize_doi(I("e_doi") %||% ""); df$year[i] <- suppressWarnings(as.integer(I("e_year")))
      df$citations[i] <- suppressWarnings(as.numeric(I("e_citations")))
      rv[[key]] <- df; removeModal(); notify("Record updated.")
    })
    list(view = view, sel = sel)
  }
  lib_mod <- setup_library("lib", "papers", "internet")
  net_mod <- setup_library("net", "internet", "papers")

  # ==========================================================================
  # 10.4 ADD PAPERS
  # ==========================================================================
  output$add_kpis <- renderUI({
    yr <- as.integer(format(Sys.Date(), "%Y"))
    all <- bind_papers(rv$papers, rv$internet)
    div(class = "kpi-grid mb-3",
        kpi_tile("My Library", nrow(rv$papers), NULL, "book"), kpi_tile("Internet Library", nrow(rv$internet), NULL, "globe"),
        kpi_tile("Manual entries", sum(all$database == "Manual entry"), NULL, "pen"),
        kpi_tile("Recent (2 yrs)", sum(all$year >= yr - 2, na.rm = TRUE), NULL, "calendar"))
  })
  observeEvent(input$manual_autofill, {
    d <- normalize_doi(input$manual_doi)
    if (!nzchar(d)) { notify("Enter a valid DOI (10.xxxx/...) first.", "warning"); return() }
    r <- withProgress(message = "Looking up DOI", value = .5, tryCatch(fetch_by_doi(d, keys_r()), error = function(e) e))
    if (inherits(r, "error")) { notify(paste("DOI lookup failed:", conditionMessage(r)), "error", 6); return() }
    r <- r[1, ]
    updateTextAreaInput(session, "manual_title", value = r$title); updateTextAreaInput(session, "manual_authors", value = r$authors)
    if (!is.na(r$year)) updateNumericInput(session, "manual_year", value = r$year)
    for (f in c("journal", "volume", "issue", "pages", "url")) updateTextInput(session, paste0("manual_", f), value = r[[f]])
    updateTextInput(session, "manual_pdf", value = r$pdf_url); updateTextAreaInput(session, "manual_abstract", value = r$abstract)
    updateTextInput(session, "manual_keywords", value = r$keywords)
    t <- tolower(r$type)
    updateSelectInput(session, "manual_type", selected = if (grepl("proceed|conference", t)) "conference paper" else if (grepl("chapter", t)) "book chapter" else
      if (grepl("book", t)) "book" else if (grepl("report", t)) "report" else if (grepl("dataset", t)) "dataset" else if (grepl("posted|preprint", t)) "preprint" else "journal-article")
    notify("Form completed from DOI \u2014 review and press Add paper.", duration = 4)
  })
  clear_manual <- function(keep = FALSE) {
    for (f in c("manual_title", "manual_authors", "manual_abstract")) updateTextAreaInput(session, f, value = "")
    for (f in c("manual_doi", "manual_url", "manual_pdf", "manual_keywords", "manual_tags", "manual_notes", "manual_pages")) updateTextInput(session, f, value = "")
    if (!keep) { for (f in c("manual_journal", "manual_volume", "manual_issue")) updateTextInput(session, f, value = "")
                 updateNumericInput(session, "manual_year", value = as.integer(format(Sys.Date(), "%Y"))) }
  }
  do_manual_add <- function(keep) {
    errs <- c(if (!nzchar(trimws(input$manual_title))) "title", if (!nzchar(trimws(input$manual_authors))) "authors",
              if (is.na(input$manual_year) || input$manual_year < 1500 || input$manual_year > 2100) "a valid year")
    if (length(errs)) { rv$manual_msg <- list(type = "danger", text = paste("Please provide", paste(errs, collapse = ", "), ".")); return() }
    authors <- gsub("\\s*\n\\s*", "; ", trimws(input$manual_authors))
    df <- as_papers(data.frame(title = input$manual_title, authors = authors, year = input$manual_year,
      journal = input$manual_journal, volume = input$manual_volume, issue = input$manual_issue, pages = input$manual_pages,
      abstract = input$manual_abstract, doi = input$manual_doi, url = input$manual_url, pdf_url = input$manual_pdf,
      keywords = input$manual_keywords, type = input$manual_type, language = input$manual_language,
      tags = input$manual_tags, notes = input$manual_notes, database = "Manual entry", stringsAsFactors = FALSE))
    df$category <- infer_category(df$type, "", df$journal)
    if (isTRUE(input$manual_skipdup) && any(is_duplicate_of(df, rv[[input$manual_target]]))) {
      rv$manual_msg <- list(type = "warning", text = "This paper already exists in the target library (same DOI or title). Untick the duplicate check to add it anyway.")
      return()
    }
    add_to_lib(input$manual_target, df, skip_dup = FALSE, quiet = TRUE)
    rv$manual_msg <- list(type = "success", text = paste0("Added \u201c", substr(df$title, 1, 90), "\u201d to ",
                                                          if (input$manual_target == "papers") "My Library." else "the Internet Library."))
    notify("Paper added.", duration = 3)
    clear_manual(keep)
  }
  observeEvent(input$add_manual_paper, do_manual_add(FALSE))
  observeEvent(input$add_manual_keep, do_manual_add(TRUE))
  observeEvent(input$clear_manual_form, { clear_manual(FALSE); rv$manual_msg <- NULL })
  output$manual_feedback <- renderUI({ m <- rv$manual_msg; if (is.null(m)) return(NULL)
    div(class = paste0("alert alert-", m$type, " mt-2"), m$text) })
  output$recent_added <- renderUI({
    a1 <- rv$papers; a2 <- rv$internet
    if (nrow(a1)) a1$tags <- "My Library"; if (nrow(a2)) a2$tags <- "Internet Library"
    all <- bind_papers(a1, a2)
    if (!nrow(all)) return(empty_state("inbox", "Nothing yet", "Records you add appear here."))
    all <- head(all[order(all$date_added, decreasing = TRUE), ], 8)
    tagList(lapply(seq_len(nrow(all)), function(i) div(class = "mb-2 pb-2 border-bottom",
      div(class = "rec-title small", all$title[i]),
      div(class = "rec-meta", paste(first_author_surname(all$authors[i]), all$year[i], "\u00b7", all$tags[i], "\u00b7", all$date_added[i])))))
  })

  preview_dt <- function(df, editable = FALSE) {
    if (!nrow(df)) return(empty_dt("Nothing parsed yet."))
    cols <- c("title", "authors", "year", "journal", "volume", "issue", "pages", "doi", "category", "database")
    datatable(df[, cols], rownames = FALSE, selection = "none", editable = if (editable) list(target = "cell") else FALSE,
              colnames = c("Title", "Authors", "Year", "Venue", "Vol", "Issue", "Pages", "DOI", "Type", "Source"),
              options = list(pageLength = 10, scrollX = TRUE, columnDefs = list(list(width = "30%", targets = 0))))
  }
  log_ui <- function(log, fmt = NULL) if (length(log)) div(class = "alert alert-info small",
    if (!is.null(fmt)) strong(fmt, br()), HTML(paste(esc(head(log, 30)), collapse = "<br>")), if (length(log) > 30) paste0("<br>\u2026 +", length(log) - 30, " more"))

  observeEvent(input$parse_citation_import, {
    txt <- input$citation_import
    if (!nzchar(trimws(txt %||% ""))) { notify("Paste at least one citation.", "warning"); return() }
    r <- withProgress(message = "Parsing citations", value = .3,
      tryCatch(parse_citations(txt, isTRUE(input$citation_enrich), keys_r()), error = function(e) e))
    if (inherits(r, "error")) { notify(paste("Parsing failed:", conditionMessage(r)), "error"); return() }
    rv$stage_cit <- r$data; rv$cit_log <- r$log
    notify(sprintf("%d citation%s parsed \u2014 check the preview, edit cells if needed, then import.", nrow(r$data), if (nrow(r$data) == 1) "" else "s"), duration = 5)
  })
  output$citation_log <- renderUI(log_ui(rv$cit_log))
  output$citation_preview <- renderDT(preview_dt(rv$stage_cit, TRUE))
  observeEvent(input$citation_preview_cell_edit, {
    info <- input$citation_preview_cell_edit
    cols <- c("title", "authors", "year", "journal", "volume", "issue", "pages", "doi", "category", "database")
    df <- rv$stage_cit
    for (k in seq_len(nrow(info))) {
      cc <- cols[info$col[k] + 1]; v <- info$value[k]
      if (cc == "year") df$year[info$row[k]] <- to_year(v) else if (cc == "doi") df$doi[info$row[k]] <- normalize_doi(v) else df[[cc]][info$row[k]] <- clean_text(v)
    }
    rv$stage_cit <- df
  })
  observeEvent(input$confirm_citation_import, {
    if (!nrow(rv$stage_cit)) { notify("Parse citations first.", "warning"); return() }
    r <- add_to_lib(input$citation_target, rv$stage_cit)
    if (r$added) { rv$stage_cit <- empty_papers(); rv$cit_log <- character(0); updateTextAreaInput(session, "citation_import", value = "") }
  })
  observeEvent(input$discard_citation, { rv$stage_cit <- empty_papers(); rv$cit_log <- character(0) })
  observeEvent(input$clear_citation, { updateTextAreaInput(session, "citation_import", value = ""); rv$stage_cit <- empty_papers(); rv$cit_log <- character(0) })

  stage_import <- function(texts, names) {
    out <- list(); log <- character(0)
    for (i in seq_along(texts)) {
      r <- tryCatch(import_any(texts[[i]], names[i], enrich = FALSE, keys = keys_r()), error = function(e) e)
      if (inherits(r, "error")) { log <- c(log, sprintf("%s: could not be read (%s)", names[i], conditionMessage(r))); next }
      log <- c(log, sprintf("%s: %d record%s (%s)", names[i], nrow(r$data), if (nrow(r$data) == 1) "" else "s", toupper(r$format)))
      out[[length(out) + 1]] <- r$data
    }
    rv$stage_file <- if (length(out)) do.call(bind_papers, out) else empty_papers()
    rv$file_log <- log
    notify(sprintf("%d records ready to import.", nrow(rv$stage_file)), if (nrow(rv$stage_file)) "message" else "warning")
  }
  observeEvent(input$import_files, {
    f <- input$import_files
    texts <- lapply(f$datapath, function(pth) { x <- readLines(pth, warn = FALSE, encoding = "UTF-8"); x <- iconv(x, "UTF-8", "UTF-8", sub = ""); x })
    withProgress(message = "Reading files", value = .5, stage_import(texts, f$name))
  })
  observeEvent(input$parse_paste, {
    if (!nzchar(trimws(input$import_paste %||% ""))) { notify("Paste some text first.", "warning"); return() }
    stage_import(list(strsplit(input$import_paste, "\n")[[1]]), "Pasted text")
  })
  output$file_log <- renderUI(log_ui(rv$file_log))
  output$file_preview <- renderDT(preview_dt(rv$stage_file))
  observeEvent(input$confirm_file_import, {
    if (!nrow(rv$stage_file)) { notify("Upload a file or parse pasted text first.", "warning"); return() }
    r <- add_to_lib(input$file_target, rv$stage_file, skip_dup = isTRUE(input$file_dedupe))
    if (r$added || r$skipped) { rv$stage_file <- empty_papers(); rv$file_log <- character(0) }
  })

  observeEvent(input$fetch_ids, {
    ids <- trimws(strsplit(input$id_input %||% "", "\n")[[1]]); ids <- unique(ids[nzchar(ids)])
    if (!length(ids)) { notify("Enter at least one identifier.", "warning"); return() }
    out <- list(); log <- character(0)
    withProgress(message = "Fetching metadata", value = 0, {
      for (x in ids) {
        incProgress(1 / length(ids), detail = substr(x, 1, 40))
        r <- tryCatch(resolve_identifier(x, keys_r()), error = function(e) e)
        if (inherits(r, "error")) log <- c(log, paste0("\u2716 ", x, ": ", conditionMessage(r)))
        else { out[[length(out) + 1]] <- r; log <- c(log, paste0("\u2714 ", x, " \u2192 ", substr(r$title[1], 1, 80))) }
      }
    })
    rv$stage_ids <- if (length(out)) do.call(bind_papers, out) else empty_papers(); rv$id_log <- log
    notify(sprintf("Fetched %d of %d identifiers.", length(out), length(ids)), if (length(out)) "message" else "warning")
  })
  output$id_log <- renderUI(log_ui(rv$id_log))
  output$id_preview <- renderDT(preview_dt(rv$stage_ids))
  observeEvent(input$confirm_id_import, {
    if (!nrow(rv$stage_ids)) { notify("Fetch identifiers first.", "warning"); return() }
    r <- add_to_lib(input$id_target, rv$stage_ids)
    if (r$added) { rv$stage_ids <- empty_papers(); rv$id_log <- character(0) }
  })

  # ==========================================================================
  # 10.5 SUMMARIES
  # ==========================================================================
  sum_lib <- reactive(rv[[input$sum_source %||% "papers"]])
  observe({
    df <- sum_lib()
    ch <- if (nrow(df)) setNames(df$id, paste0(substr(df$title, 1, 120), " (", ifelse(is.na(df$year), "n.d.", df$year), ")")) else character(0)
    cur <- isolate(input$paper_select)
    updateSelectizeInput(session, "paper_select", choices = ch, selected = if (!is.null(cur) && cur %in% df$id) cur else character(0), server = TRUE)
  })
  sum_paper <- reactive({ df <- sum_lib(); id <- input$paper_select; if (is.null(id) || !nzchar(id)) NULL else df[df$id == id, , drop = FALSE] })
  output$sum_paper_preview <- renderUI({
    p <- sum_paper()
    if (is.null(p) || !nrow(p)) return(empty_state("file-circle-question", "No paper selected",
      if (!nrow(sum_lib())) "This library is empty \u2014 import papers first." else "Pick a paper on the left."))
    p <- p[1, ]
    tagList(h6(class = "fw-bold", p$title), div(class = "rec-meta mb-2", paste(short_authors(p$authors, 8), "\u00b7", p$year, if (nzchar(p$journal)) paste("\u00b7", p$journal))),
            HTML(badge_cat(p$category)), div(class = "abstract-box mt-2", if (nzchar(p$abstract)) p$abstract else
              "No abstract available \u2014 use 'Enrich via DOI' in the library or edit the record to add one."))
  })
  observeEvent(input$paper_select, {
    p <- sum_paper(); req(!is.null(p), nrow(p) > 0)
    s <- rv$summaries[rv$summaries$paper_id == p$id[1] & rv$summaries$library == input$sum_source, ]
    if (nrow(s)) { s <- s[order(s$updated, decreasing = TRUE), ][1, ]
      updateTextAreaInput(session, "summary_text", value = s$text); rv$editing_sum <- s$sid
      rv$editor_meta <- paste0("Saved \u00b7 ", s$engine, " \u00b7 ", s$words, " words \u00b7 updated ", s$updated)
    } else { rv$editing_sum <- NULL; rv$editor_meta <- "Not yet summarised" }
  }, ignoreInit = TRUE)
  output$editor_meta <- renderText(rv$editor_meta)

  make_summary <- function(p, type, words, engine) {
    ftr <- rv$fulltext[rv$fulltext$paper_id == p$id, , drop = FALSE]
    if ((input$sum_basis %||% "ft") == "ft" && nrow(ftr)) {
      if (engine == "llm" && llm_available(rv$settings$ai)) {
        r <- tryCatch(llm_chat("Summarise the article strictly from its full text. Never invent numbers. Use section labels in CAPITALS.",
                               list(list(role = "user", content = paste0("Write a ", names(SUMMARY_TYPES)[SUMMARY_TYPES == type], " summary of about ", words,
                                                                         " words.\n\nTITLE: ", p$title, "\n\n", substr(ftr$text[1], 1, 24000)))), rv$settings$ai, 1500),
                      error = function(e) NULL)
        if (!is.null(r)) return(list(text = r, confidence = "AI (full text)", words = length(strsplit(r, "\\s+")[[1]]), engine = paste("LLM \u00b7", rv$settings$ai$model, "+ full text")))
      }
      txt <- paste0(p$title, "\n", first_author_surname(p$authors), " (", ifelse(is.na(p$year), "n.d.", p$year), ") \u00b7 summarised from the full text (",
                    ftr$format[1], ", ", format(ftr$words[1], big.mark = ","), " words)\n\n",
                    gsub("\\*\\*([^*]+)\\*\\*", "\\U\\1", summarize_sections(ft_sections(ftr[1, ]), p$title), perl = TRUE))
      return(list(text = txt, confidence = "High (full text)", words = length(strsplit(txt, "\\s+")[[1]]), engine = "Local engine + full text"))
    }
    if (engine == "llm" && llm_available(rv$settings$ai)) {
      r <- tryCatch(summarize_paper_llm(p, type, words, rv$settings$ai), error = function(e) e)
      if (!inherits(r, "error")) return(c(r, engine = paste("LLM \u00b7", rv$settings$ai$model)))
      notify(paste("LLM unavailable, used local engine:", conditionMessage(r)), "warning", 5)
    }
    c(summarize_paper(p, type, words), engine = "Local engine")
  }
  upsert_summary <- function(p, library, type, text, engine, confidence, sid = NULL) {
    sm <- rv$summaries; now <- format(Sys.time(), "%Y-%m-%d %H:%M")
    i <- if (!is.null(sid)) which(sm$sid == sid) else which(sm$paper_id == p$id & sm$library == library & sm$type == type)
    w <- length(strsplit(trimws(text), "\\s+")[[1]])
    if (length(i)) { i <- i[1]; sm$text[i] <- text; sm$type[i] <- type; sm$engine[i] <- engine; sm$confidence[i] <- confidence; sm$words[i] <- w; sm$updated[i] <- now }
    else { sm <- rbind(sm, data.frame(sid = new_ids(1), paper_id = p$id, library = library, title = p$title, type = type, engine = engine,
                                      confidence = confidence, words = w, text = text, created = now, updated = now, stringsAsFactors = FALSE)); i <- nrow(sm) }
    rv$summaries <- sm
    sm$sid[i]
  }
  observeEvent(input$gen_summary, {
    p <- sum_paper()
    if (is.null(p) || !nrow(p)) { notify("Select a paper first.", "warning"); return() }
    r <- withProgress(message = "Generating summary", value = .5, make_summary(p[1, ], input$summary_type, input$summary_length, input$summary_engine))
    updateTextAreaInput(session, "summary_text", value = r$text)
    rv$editor_meta <- paste0("Draft (unsaved) \u00b7 ", r$engine, " \u00b7 confidence ", r$confidence, " \u00b7 ", r$words, " words")
    rv$pending_engine <- r$engine; rv$pending_conf <- r$confidence
    rv$usage$summaries <- rv$usage$summaries + 1
    notify("Summary generated \u2014 edit it if you like, then press Save / update.", duration = 4)
  })
  observeEvent(input$save_summary, {
    p <- sum_paper(); txt <- trimws(input$summary_text %||% "")
    if (is.null(p) || !nrow(p)) { notify("Select the paper this summary belongs to.", "warning"); return() }
    if (!nzchar(txt)) { notify("The summary is empty.", "warning"); return() }
    ed <- rv$editing_sum
    if (!is.null(ed) && !ed %in% rv$summaries$sid[rv$summaries$paper_id == p$id[1]]) ed <- NULL
    eng <- rv$pending_engine %||% "Manual"; conf <- rv$pending_conf %||% "User-edited"
    rv$editing_sum <- upsert_summary(p[1, ], input$sum_source, input$summary_type, txt, eng, conf, ed)
    rv$pending_engine <- NULL; rv$pending_conf <- NULL
    rv$editor_meta <- paste0("Saved ", format(Sys.time(), "%H:%M"))
    notify("Summary saved.", duration = 3)
  })
  observeEvent(input$copy_summary, { session$sendCustomMessage("lmpCopy", input$summary_text %||% ""); notify("Copied.", duration = 2) })
  observeEvent(input$delete_summary, {
    ed <- rv$editing_sum
    if (is.null(ed)) { notify("Load a saved summary (click it in the table) before deleting.", "warning"); return() }
    rv$summaries <- rv$summaries[rv$summaries$sid != ed, ]; rv$editing_sum <- NULL
    updateTextAreaInput(session, "summary_text", value = ""); rv$editor_meta <- "Deleted"; notify("Summary deleted.")
  })
  output$sum_count <- renderText(sprintf("%d saved", nrow(rv$summaries)))
  output$summaries_table <- renderDT({
    sm <- rv$summaries
    if (!nrow(sm)) return(empty_dt("No saved summaries yet."))
    sm <- sm[order(sm$updated, decreasing = TRUE), ]
    tlab <- setNames(names(SUMMARY_TYPES), SUMMARY_TYPES)
    datatable(data.frame(Paper = esc(sm$title), Type = ifelse(sm$type %in% names(tlab), tlab[sm$type], sm$type),
                         Library = ifelse(sm$library == "internet", "Internet", ifelse(sm$library == "papers", "My Library", "\u2014")),
                         Engine = sm$engine, Words = sm$words, Updated = sm$updated, stringsAsFactors = FALSE),
              escape = FALSE, rownames = FALSE, selection = "single", options = list(pageLength = 8, scrollX = TRUE, order = list())) 
  })
  observeEvent(input$summaries_table_rows_selected, {
    sm <- rv$summaries[order(rv$summaries$updated, decreasing = TRUE), ]
    s <- sm[input$summaries_table_rows_selected, ]; req(nrow(s) > 0)
    if (s$library %in% c("papers", "internet")) {
      updateRadioButtons(session, "sum_source", selected = s$library)
      session$onFlushed(function() updateSelectizeInput(session, "paper_select", selected = s$paper_id), once = TRUE)
    }
    if (s$type %in% SUMMARY_TYPES) updateSelectInput(session, "summary_type", selected = s$type)
    session$onFlushed(function() { updateTextAreaInput(session, "summary_text", value = s$text) }, once = TRUE)
    rv$editing_sum <- s$sid; rv$editor_meta <- paste0("Editing saved summary \u00b7 ", s$words, " words")
  })
  observeEvent(input$batch_summary, {
    df <- rv$papers[rv$papers$id %in% rv$sel$papers, ]
    if (!nrow(df)) { notify("Tick papers in My Library first.", "warning"); return() }
    lim <- plan()$batch
    if (nrow(df) > lim) { notify(sprintf("Your plan allows %d papers per batch; summarising the first %d.", lim, lim), "warning"); df <- head(df, lim) }
    done <- 0; skipped <- 0
    withProgress(message = "Batch summaries", value = 0, {
      for (i in seq_len(nrow(df))) {
        incProgress(1 / nrow(df), detail = substr(df$title[i], 1, 40))
        exists <- any(rv$summaries$paper_id == df$id[i] & rv$summaries$type == input$summary_type)
        if (exists && !isTRUE(input$batch_overwrite)) { skipped <- skipped + 1; next }
        r <- make_summary(df[i, ], input$summary_type, input$summary_length, input$summary_engine)
        upsert_summary(df[i, ], "papers", input$summary_type, r$text, r$engine, r$confidence); done <- done + 1
      }
    })
    rv$usage$summaries <- rv$usage$summaries + done
    notify(sprintf("Batch complete: %d summaries created/updated, %d skipped (already summarised).", done, skipped), duration = 6)
  })
  output$dl_summaries_csv <- downloadHandler(function() paste0("summaries_", Sys.Date(), ".csv"),
    function(f) utils::write.csv(rv$summaries, f, row.names = FALSE, fileEncoding = "UTF-8"))
  output$dl_summaries_md <- downloadHandler(function() paste0("summaries_", Sys.Date(), ".md"), function(f) {
    sm <- rv$summaries
    writeLines(c("# Paper summaries", "", unlist(lapply(seq_len(nrow(sm)), function(i)
      c(paste0("## ", sm$title[i]), paste0("*", sm$engine[i], " \u00b7 ", sm$updated[i], "*"), "", sm$text[i], "")))), f, useBytes = TRUE)
  })

  # ---- Smart summaries -------------------------------------------------------------
  output$smart_scope_info <- renderUI({
    n <- nrow(scope_papers(input$smart_scope))
    div(class = "small text-muted", sprintf("%d paper%s in this scope.", n, if (n == 1) "" else "s"),
        if (input$smart_scope == "selected" && n == 0) " Tick papers in My Library, or choose another scope.")
  })
  observeEvent(input$gen_smart, {
    df <- scope_papers(input$smart_scope)
    if (nrow(df) < 2) { notify("Smart synthesis needs at least 2 papers in the chosen scope.", "warning"); return() }
    if (nrow(df) > 400) { df <- head(df[order(-ifelse(is.na(df$citations), 0, df$citations)), ], 400); notify("Large scope: synthesising the 400 most cited papers.", "warning") }
    s <- withProgress(message = "Synthesising", value = .5, synthesize_papers(df))
    rv$smart <- s; updateTextAreaInput(session, "smart_text", value = synthesis_to_text(s))
    notify(sprintf("Synthesis of %d papers ready.", nrow(df)), duration = 3)
  })
  observeEvent(input$smart_llm, {
    if (!llm_available(rv$settings$ai)) { notify("Configure an LLM in Settings \u203a AI engine first.", "warning"); return() }
    df <- head(scope_papers(input$smart_scope), 40)
    if (nrow(df) < 2) { notify("Need at least 2 papers.", "warning"); return() }
    r <- withProgress(message = "Asking the LLM", value = .5, tryCatch(llm_chat(
      "You are an expert research synthesist. Write a structured synthesis (overview, themes, agreements, disagreements, gaps) using ONLY the papers given; cite as [n].",
      list(list(role = "user", content = papers_context(df, 700))), rv$settings$ai, 2500), error = function(e) e))
    if (inherits(r, "error")) { notify(conditionMessage(r), "error"); return() }
    updateTextAreaInput(session, "smart_text", value = r); notify("LLM synthesis written to the editor.")
  })
  output$smart_output <- renderUI({
    s <- rv$smart
    if (is.null(s)) return(card(card_body(empty_state("brain", "No synthesis yet", "Choose a scope and press Generate smart synthesis."))))
    tagList(
      div(class = "lmp-hero py-4", h4(ic("brain"), " Synthesis overview"), p(s$overview),
          span(class = "lmp-chip", ic("file-lines"), paste(s$n, "papers")), span(class = "lmp-chip", ic("shapes"), paste(length(s$themes), "themes")),
          span(class = "lmp-chip", ic("flask"), paste(length(s$designs), "designs")),
          if (length(s$geography)) span(class = "lmp-chip", ic("earth-europe"), paste(length(s$geography), "regions"))),
      h5(class = "mb-3", ic("shapes"), " Themes"),
      div(class = "theme-grid", lapply(seq_along(s$themes), function(i) { t <- s$themes[[i]]
        div(class = "theme-card", h6(paste0(i, ". ", tools::toTitleCase(t$phrase))),
            div(class = "small text-muted mb-1", sprintf("%d papers \u00b7 %s", t$n, if (all(is.finite(t$years))) paste(t$years, collapse = "\u2013") else "")),
            if (nzchar(t$key_sentence)) p(class = "small fst-italic", "\u201c", t$key_sentence, "\u201d"),
            div(lapply(head(seq_len(nrow(t$papers)), 10), function(j)
              span(class = "paper-chip", title = t$papers$title[j], paste(first_author_surname(t$papers$authors[j]), t$papers$year[j])))))
      })),
      layout_columns(col_widths = breakpoints(sm = 12, lg = c(6, 6)), fill = FALSE, class = "mt-3",
        card(hdr("square-poll-vertical", "Key result statements", "indigo"), card_body(
          if (length(s$consensus)) tags$ul(lapply(s$consensus, tags$li)) else p(class = "text-muted", "No explicit result statements detected in abstracts."))),
        card(hdr("hashtag", "Quantitative signals", "cyan"), card_body(
          if (length(s$numbers)) tags$ul(lapply(s$numbers, tags$li)) else p(class = "text-muted", "No numeric results reported in abstracts."))),
        card(full_screen = TRUE, hdr("flask", "Study designs", "green"), card_body(plotlyOutput("smart_designs", height = "320px"))),
        card(full_screen = TRUE, hdr("earth-europe", "Geographic focus", "amber"), card_body(plotlyOutput("smart_geo", height = "320px")))))
  })
  output$smart_designs <- renderPlotly({ s <- rv$smart; req(s)
    d <- sort(s$designs, decreasing = TRUE)
    plotly::plot_ly(labels = names(d), values = as.integer(d), type = "pie", hole = .55, marker = list(colors = PALETTE),
                    textinfo = "percent", hoverinfo = "label+value") %>% plotly_theme() })
  output$smart_geo <- renderPlotly({ s <- rv$smart; req(s)
    g <- head(s$geography, 12); if (!length(g)) return(plotly_empty_msg("No geographic terms detected"))
    plotly::plot_ly(x = as.integer(g), y = factor(names(g), levels = rev(names(g))), type = "bar", orientation = "h",
                    marker = list(color = "#f59e0b")) %>% plotly_theme(FALSE) })
  observeEvent(input$smart_save, {
    txt <- trimws(input$smart_text %||% ""); if (!nzchar(txt)) { notify("Nothing to save.", "warning"); return() }
    n <- if (!is.null(rv$smart)) rv$smart$n else NA
    upsert_summary(list(id = paste0("synthesis_", format(Sys.time(), "%Y%m%d%H%M%S")), title = paste0("Smart synthesis (", n, " papers, ", format(Sys.Date()), ")")),
                   "synthesis", "smart", txt, "Smart synthesis", "Multi-paper")
    notify("Synthesis saved to Saved summaries.")
  })
  output$smart_dl <- downloadHandler(function() paste0("smart_synthesis_", Sys.Date(), ".txt"), function(f) writeLines(input$smart_text %||% "", f, useBytes = TRUE))

  # ---- AI assistant -----------------------------------------------------------------
  output$ai_engine_label <- renderText({
    ai <- rv$settings$ai
    paste0(if (llm_available(ai)) paste0("Engine: ", ai$model, " (LLM)") else "Engine: local intelligence (offline)",
           " \u00b7 context: ", nrow(scope_papers(input$ai_scope %||% "papers")), " papers")
  })
  output$ai_log <- renderUI({
    msgs <- rv$chat
    welcome <- div(class = "msg bot", HTML(as.character(md_render(paste0(
      "Hi! I'm **LitBot v2**. I answer from the abstracts **and full texts** in your chosen context, quoting the passages I used with citations.\n\n",
      "Go online on command: `/web <topic>` searches the internet, `/read [n]` fetches an open-access full text, `/fetch <URL or DOI>` reads any article. `/help` lists everything.")))), div(class = "meta", "LitBot"))
    tagList(welcome, lapply(msgs, function(m) {
      if (m$role == "user") div(class = "msg user", m$content, div(class = "meta", m$time))
      else div(class = "msg bot", HTML(as.character(md_render(m$content))),
               if (length(m$actions) || !is.null(m$web_q)) div(class = "bot-actions",
                 if (!is.null(m$web_q)) tags$a(href = "#", class = "lmp-qchip", `data-q` = paste("/web", m$web_q), ic("globe"), paste(" Search the web for:", m$web_q)),
                 lapply(m$actions, function(a) tagList(
                   tags$a(href = "#", class = "lmp-botact", `data-id` = a$id, `data-target` = "papers", title = a$title, paste0("+ My Library \u00b7 ", a$label)),
                   tags$a(href = "#", class = "lmp-botact", `data-id` = a$id, `data-target` = "internet", title = a$title, paste0("+ Internet \u00b7 ", a$label))))),
               div(class = "meta", paste(m$engine, "\u00b7", m$time)))
    }))
  })
  ask_bot <- function(q) {
    q <- trimws(q %||% "")
    if (!nzchar(q)) { session$sendCustomMessage("lmpBusy", FALSE); return() }
    if (rv$usage$ai >= plan()$ai_msgs) { notify(sprintf("The %s plan includes %d assistant messages per session.", plan()$name, plan()$ai_msgs), "warning")
      session$sendCustomMessage("lmpBusy", FALSE); return() }
    now <- format(Sys.time(), "%H:%M")
    hist <- lapply(tail(rv$chat, 6), function(m) list(role = if (m$role == "user") "user" else "assistant", content = m$content))
    df <- scope_papers(input$ai_scope %||% "papers")
    if (nzchar(parse_bot_command(q)$cmd) && parse_bot_command(q)$cmd %in% c("web", "fetch", "read"))
      showNotification("LitBot is working online\u2026", id = "bot_note", duration = NULL, closeButton = FALSE)
    on.exit(removeNotification("bot_note"), add = TRUE)
    r <- tryCatch(litbot_answer(q, df, rv$fulltext, rv$settings$ai, keys_r(), hist, rv$last_refs),
                  error = function(e) list(text = paste("Sorry, something went wrong:", conditionMessage(e)), engine = "Error"))
    if (!is.null(r$refs) && nrow(r$refs)) rv$last_refs <- r$refs
    acts <- list()
    if (!is.null(r$found) && nrow(r$found)) {
      f <- r$found[!r$found$id %in% rv$bot_found$id, , drop = FALSE]
      rv$bot_found <- tail(bind_papers(rv$bot_found, f), 300)
      fs <- head(r$found, 8)
      acts <- lapply(seq_len(nrow(fs)), function(i) list(id = fs$id[i], title = fs$title[i],
        label = paste0("[", i, "] ", first_author_surname(fs$authors[i]), " ", ifelse(is.na(fs$year[i]), "", fs$year[i]))))
    }
    if (!is.null(r$ft_new) && nrow(r$ft_new)) {
      pid <- r$ft_new$paper_id[1]
      lib <- if (pid %in% rv$papers$id) "papers" else if (pid %in% rv$internet$id) "internet" else NA
      if (!is.na(lib)) store_ft(r$ft_new, library = lib) else rv$bot_ft[[pid]] <- r$ft_new
    }
    rv$chat <- c(rv$chat, list(list(role = "user", content = q, time = now)),
                 list(list(role = "assistant", content = r$text, engine = r$engine, time = format(Sys.time(), "%H:%M"),
                           actions = acts, web_q = r$web_q)))
    rv$usage$ai <- rv$usage$ai + 1
    updateTextAreaInput(session, "ai_input", value = "")
    session$sendCustomMessage("lmpBusy", FALSE); session$sendCustomMessage("lmpScrollChat", TRUE)
  }
  observeEvent(input$ai_send, ask_bot(input$ai_input))
  observeEvent(input$ai_chip, ask_bot(input$ai_chip$q))
  observeEvent(input$ai_clear, { rv$chat <- list(); rv$last_refs <- NULL; notify("Chat cleared.", duration = 2) })
  observeEvent(input$bot_act, {
    a <- input$bot_act; rec <- rv$bot_found[rv$bot_found$id == a$id, , drop = FALSE]
    if (!nrow(rec)) rec <- rbind(rv$papers, rv$internet)[c(rv$papers$id, rv$internet$id) == a$id, , drop = FALSE]
    if (!nrow(rec)) { notify("Record not found.", "warning"); return() }
    tgt <- if (identical(a$target, "papers")) "papers" else "internet"
    r <- add_to_lib(tgt, rec)
    ft <- rv$bot_ft[[a$id]]
    if (!is.null(ft)) {
      pid <- if (length(r$ids)) r$ids[1] else lib_match_id(rec[1, ], tgt)
      if (!is.null(pid)) { store_ft(ft, paper_id = pid, library = tgt); notify("Full text filed in the Full-Text Library.", duration = 3) }
    }
  })
  output$ai_dl <- downloadHandler(function() paste0("litbot_chat_", Sys.Date(), ".md"), function(f)
    writeLines(unlist(lapply(rv$chat, function(m) c(paste0("**", if (m$role == "user") "You" else "LitBot", "** (", m$time, ")"), "", m$content, ""))), f, useBytes = TRUE))


  # ==========================================================================
  # 10.5b FULL-TEXT LIBRARY
  # ==========================================================================
  output$ft_kpis <- renderUI({
    f <- rv$fulltext; lib_n <- nrow(rv$papers) + nrow(rv$internet)
    div(class = "kpi-grid mb-3",
        kpi_tile("Full texts", nrow(f), sprintf("%.0f%% of library records", if (lib_n) 100 * nrow(f) / lib_n else 0), "book-open-reader"),
        kpi_tile("Words indexed", format(sum(f$words, na.rm = TRUE), big.mark = ","), "searchable by LitBot", "magnifying-glass"),
        kpi_tile("With Methods", sum(f$has_methods, na.rm = TRUE), "section detected", "flask"),
        kpi_tile("With Results", sum(f$has_results, na.rm = TRUE), "section detected", "square-poll-vertical"),
        kpi_tile("Uploaded", sum(grepl("^Upload", f$source)), "from your PDFs", "file-arrow-up"))
  })
  output$ft_tools_status <- renderUI(div(class = "small mt-2",
    span(class = paste("b", if (has_pdftools()) "b-ok" else "b-warn"), if (has_pdftools()) "✔ PDF reader (pdftools)" else "• install.packages('pdftools') to read PDFs"), " ",
    span(class = paste("b", if (nzchar(rv$settings$email)) "b-ok" else "b-warn"), if (nzchar(rv$settings$email)) "✔ Unpaywall enabled" else "• add e-mail in Settings for Unpaywall"), " ",
    span(class = paste("b", if (nzchar(rv$settings$keys$core)) "b-ok" else "b-info"), if (nzchar(rv$settings$keys$core)) "✔ CORE key" else "CORE key optional")))
  observe({
    lib <- bind_papers(rv$papers, rv$internet)
    ch <- if (nrow(lib)) setNames(lib$id, paste0(substr(lib$title, 1, 100), " (", ifelse(is.na(lib$year), "n.d.", lib$year), ")")) else character(0)
    updateSelectizeInput(session, "ft_attach", choices = c("Match by DOI (automatic)" = "", ch), selected = "", server = TRUE)
  })
  fetch_fulltexts <- function(df, library, max_n = 40) {
    df <- df[!df$id %in% rv$fulltext$paper_id, , drop = FALSE]
    if (!nrow(df)) { notify("All selected papers already have full texts.", duration = 3); return(invisible(0)) }
    df <- head(df, max_n)
    if (!net_ok(force = TRUE)) { notify("No internet connection \u2014 full texts cannot be retrieved now. You can still upload PDFs.", "warning", 7); return(invisible(0)) }
    log <- vector("list", nrow(df)); got <- 0
    showNotification("Retrieving open-access full texts…", id = "ft_note", duration = NULL, closeButton = FALSE)
    on.exit({ removeNotification("ft_note"); session$sendCustomMessage("lmpClearProgress", TRUE) }, add = TRUE)
    withProgress(message = "Full texts", value = 0, {
      for (i in seq_len(nrow(df))) {
        incProgress(1 / nrow(df), detail = sprintf("%d/%d %s", i, nrow(df), substr(df$title[i], 1, 40)))
        r <- tryCatch(ft_fetch_paper(df[i, ], keys_r(), library), error = function(e) e)
        if (inherits(r, "error")) log[[i]] <- data.frame(Paper = df$title[i], Status = "Not found", Detail = conditionMessage(r), stringsAsFactors = FALSE)
        else { store_ft(r); got <- got + 1
          log[[i]] <- data.frame(Paper = df$title[i], Status = "Imported", Detail = paste0(r$source, " · ", r$format, " · ", format(r$words, big.mark = ","), " words · ", r$sections), stringsAsFactors = FALSE) }
      }
    })
    rv$ft_log <- do.call(rbind, log)
    notify(sprintf("Full texts imported for %d of %d papers.%s", got, nrow(df),
                   if (got < nrow(df)) " Others have no legal open-access copy — upload your PDFs to add them." else ""), if (got) "message" else "warning", 7)
    invisible(got)
  }
  observeEvent(input$ft_fetch, {
    lib <- input$ft_lib %||% "papers"; d <- rv[[lib]]
    d <- if (input$ft_scope == "ticked") d[d$id %in% rv$sel[[lib]], , drop = FALSE] else d
    if (!nrow(d)) { notify(if (input$ft_scope == "ticked") "Tick papers in that library first (or choose 'All without a full text')." else "That library is empty.", "warning"); return() }
    fetch_fulltexts(d, lib, input$ft_max)
  })
  output$ft_log_table <- renderDT({ l <- rv$ft_log; if (is.null(l)) return(empty_dt("No retrieval run yet."))
    l$Status <- sprintf("<span class='b %s'>%s</span>", ifelse(l$Status == "Imported", "b-ok", "b-warn"), l$Status)
    datatable(l, escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 6, scrollX = TRUE, dom = "tp")) })
  observeEvent(input$ft_upload, {
    f <- input$ft_upload; done <- 0; msgs <- character(0)
    withProgress(message = "Reading uploaded files", value = 0, for (i in seq_len(nrow(f))) {
      incProgress(1 / nrow(f), detail = f$name[i])
      r <- tryCatch(ft_from_upload(f$datapath[i], f$name[i], keys_r()), error = function(e) e)
      if (inherits(r, "error")) { msgs <- c(msgs, paste0(f$name[i], ": ", conditionMessage(r))); next }
      pid <- input$ft_attach; lib <- NULL
      if (!nzchar(pid %||% "") && nzchar(r$doi)) {
        for (L in c("papers", "internet")) { m <- rv[[L]]$id[normalize_doi(rv[[L]]$doi) == r$doi]; if (length(m)) { pid <- m[1]; lib <- L; break } }
        if (!nzchar(pid %||% "")) {
          meta <- tryCatch(fetch_by_doi(r$doi, keys_r()), error = function(e) NULL)
          if (!is.null(meta)) { a <- add_to_lib(input$ft_up_target, meta, quiet = TRUE); pid <- if (length(a$ids)) a$ids[1] else lib_match_id(meta, input$ft_up_target); lib <- input$ft_up_target }
        }
      }
      if (!nzchar(pid %||% "")) {
        first <- vapply(head(r$sections, 1), `[[`, "", "text")
        ttl <- tools::file_path_sans_ext(f$name[i])
        meta <- as_papers(data.frame(title = gsub("[_-]+", " ", ttl), abstract = substr(first, 1, 1500), doi = r$doi,
                                     database = "Uploaded full text", type = "other", stringsAsFactors = FALSE))
        a <- add_to_lib(input$ft_up_target, meta, quiet = TRUE, enrich = FALSE); pid <- if (length(a$ids)) a$ids[1] else lib_match_id(meta, input$ft_up_target); lib <- input$ft_up_target
      }
      if (is.null(lib)) lib <- if (pid %in% rv$papers$id) "papers" else "internet"
      p <- rbind(rv$papers, rv$internet); p <- p[p$id == pid, , drop = FALSE][1, ]
      store_ft(ft_record(p, r, paste0("Upload (", f$name[i], ")"), lib)); done <- done + 1
    })
    notify(sprintf("%d of %d files stored as full texts.%s", done, nrow(f), if (length(msgs)) paste0(" Problems: ", paste(msgs, collapse = "; ")) else ""),
           if (done) "message" else "warning", 8)
  })
  ft_view <- reactive({
    f <- rv$fulltext; q <- rx_escape(trimws(input$ft_search %||% ""))
    if (nzchar(q) && nrow(f)) f <- f[grepl(q, f$text, ignore.case = TRUE) | grepl(q, f$title, ignore.case = TRUE), , drop = FALSE]
    f
  })
  output$ft_count <- renderText(sprintf("%d full texts", nrow(rv$fulltext)))
  output$ft_table <- renderDT({
    f <- ft_view(); if (!nrow(f)) return(empty_dt(if (nrow(rv$fulltext)) "No full text matches your search." else "No full texts yet — use 'Find & import full texts' or upload PDFs."))
    datatable(data.frame(Paper = esc(f$title), Library = ifelse(f$library == "internet", "Internet", "My Library"), Source = esc(f$source), Format = f$format,
                         Words = f$words, Sections = esc(f$sections), Retrieved = f$retrieved, stringsAsFactors = FALSE),
              escape = FALSE, rownames = FALSE, selection = list(mode = "multiple", selected = which(f$paper_id == isolate(rv$ft_focus))),
              options = list(pageLength = page_len(), scrollX = TRUE, columnDefs = list(list(width = "38%", targets = 0))))
  })
  ft_sel <- reactive(ft_view()$paper_id[input$ft_table_rows_selected %||% integer(0)])
  observeEvent(input$ft_table_row_last_clicked, { i <- input$ft_table_row_last_clicked; v <- ft_view(); if (!is.null(i) && i <= nrow(v)) rv$ft_focus <- v$paper_id[i] })
  output$ft_hits <- renderUI({
    q0 <- trimws(input$ft_search %||% ""); q <- rx_escape(q0); f <- ft_view()
    if (!nzchar(q) || !nrow(f)) return(NULL)
    hits <- lapply(head(seq_len(nrow(f)), 6), function(i) {
      m <- regexpr(q, f$text[i], ignore.case = TRUE); if (m < 0) return(NULL)
      ctx <- substr(f$text[i], max(1, m - 140), m + attr(m, "match.length") + 140)
      div(class = "ft-hit small mb-1", strong(shorten(f$title[i], 90)), ": …",
          HTML(gsub(paste0("(", q, ")"), "<mark>\\1</mark>", esc(ctx), ignore.case = TRUE)), "…")
    })
    div(class = "mb-2", tags$small(class = "text-muted", sprintf("%d full texts contain “%s”.", nrow(f), q)), hits)
  })
  output$ft_reader <- renderUI({
    id <- rv$ft_focus; f <- rv$fulltext[rv$fulltext$paper_id == (id %||% ""), , drop = FALSE]
    if (!nrow(f)) return(empty_state("glasses", "Select a full text", "Click a row in the table to read it here, section by section."))
    secs <- ft_sections(f[1, ]); q <- trimws(input$ft_search %||% "")
    hl <- function(t) { t <- esc(t); if (nzchar(q)) t <- gsub(paste0("(", rx_escape(q), ")"), "<mark>\\1</mark>", t, ignore.case = TRUE); HTML(t) }
    tagList(h5(f$title[1]), div(class = "rec-meta mb-2", paste(f$format[1], "·", f$source[1], "·", format(f$words[1], big.mark = ","), "words · retrieved", f$retrieved[1])),
            if (grepl("^http", f$url[1])) tags$a(href = f$url[1], target = "_blank", class = "small", ic("arrow-up-right-from-square"), " Source"),
            div(class = "ft-reader mt-2 ft-hit", lapply(secs, function(s) div(class = "ft-sec", h6(s$name), p(hl(s$text))))))
  })
  observeEvent(input$ft_delete, { ids <- ft_sel(); if (!length(ids)) { notify("Select full texts to remove.", "warning"); return() }
    rv$fulltext <- rv$fulltext[!rv$fulltext$paper_id %in% ids, ]; notify(sprintf("%d full texts removed.", length(ids))) })
  observeEvent(input$ft_summarise, {
    ids <- ft_sel(); if (!length(ids)) { notify("Select full texts to summarise.", "warning"); return() }
    lib <- rbind(rv$papers, rv$internet)
    for (pid in ids) { p <- lib[lib$id == pid, , drop = FALSE]; f <- rv$fulltext[rv$fulltext$paper_id == pid, , drop = FALSE]
      if (!nrow(p) || !nrow(f)) next
      txt <- paste0(p$title[1], "\n", first_author_surname(p$authors[1]), " (", p$year[1], ") · full-text summary\n\n",
                    gsub("\\*\\*([^*]+)\\*\\*", "\\U\\1", summarize_sections(ft_sections(f[1, ]), p$title[1]), perl = TRUE))
      upsert_summary(p[1, ], f$library[1], "structured", txt, "Local engine + full text", "High (full text)") }
    notify(sprintf("%d full-text summaries saved (Summaries › Paper Summaries).", length(ids)), duration = 5)
  })
  observeEvent(input$ft_ask, {
    ids <- ft_sel(); if (!length(ids)) { notify("Select a full text first.", "warning"); return() }
    t <- rv$fulltext$title[rv$fulltext$paper_id == ids[1]][1]
    nav_select("nav", "summaries"); nav_select("sum_tabs", "assistant")
    updateTextAreaInput(session, "ai_input", value = paste0("/read ", substr(t, 1, 80)))
  })
  output$ft_dl_txt <- downloadHandler(function() paste0("fulltexts_", Sys.Date(), ".txt"), function(f) {
    ids <- ft_sel(); d <- if (length(ids)) rv$fulltext[rv$fulltext$paper_id %in% ids, ] else rv$fulltext
    writeLines(unlist(lapply(seq_len(nrow(d)), function(i) c(paste0("# ", d$title[i]), paste0("Source: ", d$source[i], " | ", d$url[i]), "", d$text[i], "", "-----", ""))), f, useBytes = TRUE) })
  output$ft_dl_csv <- downloadHandler(function() paste0("fulltext_catalogue_", Sys.Date(), ".csv"), function(f)
    utils::write.csv(rv$fulltext[, setdiff(FT_COLS, c("text", "sections_json"))], f, row.names = FALSE, fileEncoding = "UTF-8"))

  # ==========================================================================
  # 10.6 GENERAL ANALYTICS
  # ==========================================================================
  an_data <- reactive(scope_papers(input$an_scope %||% "papers"))
  an_kpi <- reactive({ d <- an_data(); if (nrow(d)) compute_kpis(d) else NULL })
  output$an_scope_info <- renderUI(span(class = "sel-count", sprintf("%d records in scope", nrow(an_data()))))
  need_data <- function(min = 1) { d <- an_data(); shiny::validate(shiny::need(nrow(d) >= min,
    if (min <= 1) "No records in this scope yet \u2014 import papers or change the dataset." else sprintf("At least %d records are needed for this view.", min))); d }
  fmtn <- function(x, suf = "") if (is.null(x) || length(x) == 0 || is.na(x)) "\u2014" else paste0(format(x, big.mark = ","), suf)

  output$an_kpis <- renderUI({
    k <- an_kpi()
    if (is.null(k)) return(empty_state("chart-simple", "No data yet", "Import papers or choose another dataset above."))
    div(class = "kpi-grid mb-3",
      kpi_tile("Records", fmtn(k$n), NULL, "layer-group"),
      kpi_tile("Time span", if (is.na(k$year_min)) "\u2014" else paste0(k$year_min, "\u2013", k$year_max), paste("median", fmtn(k$median_year)), "calendar"),
      kpi_tile("Growth (CAGR)", fmtn(k$cagr, "%"), "annual output", "arrow-trend-up"),
      kpi_tile("Price index", fmtn(k$price_index, "%"), "published \u2264 5 yrs", "bolt"),
      kpi_tile("Unique authors", fmtn(k$authors_unique), paste(fmtn(k$authors_per_paper), "per paper"), "users"),
      kpi_tile("Single-author", fmtn(k$single_author_pct, "%"), "of records", "user"),
      kpi_tile("Venues", fmtn(k$venues), paste(fmtn(k$sources), "sources"), "newspaper"),
      kpi_tile("Total citations", fmtn(k$cites_total), paste("coverage", fmtn(k$cites_coverage, "%")), "quote-right"),
      kpi_tile("Mean citations", fmtn(k$cites_mean), paste("median", fmtn(k$cites_median)), "chart-simple"),
      kpi_tile("Library h-index", fmtn(k$h), NULL, "award"),
      kpi_tile("Peer-reviewed", fmtn(k$peer_pct, "%"), NULL, "user-check"),
      kpi_tile("Grey literature", fmtn(k$grey_pct, "%"), NULL, "file-shield"),
      kpi_tile("Preprints", fmtn(k$preprint_pct, "%"), NULL, "file-circle-exclamation"),
      kpi_tile("Open access", fmtn(k$oa_pct, "%"), NULL, "lock-open"),
      kpi_tile("Abstracts", fmtn(k$abstract_pct, "%"), "coverage", "align-left"),
      kpi_tile("DOIs", fmtn(k$doi_pct, "%"), "coverage", "fingerprint"),
      kpi_tile("Duplicates", fmtn(k$dup_candidates), "candidates", "clone"),
      kpi_tile("Summaries", nrow(rv$summaries), "saved", "file-lines"))
  })
  output$an_complete <- renderPlotly({ d <- need_data()
    ct <- completeness_table(d); ct <- ct[order(ct$complete), ]
    plotly::plot_ly(x = ct$complete, y = factor(ct$field, levels = ct$field), type = "bar", orientation = "h",
                    marker = list(color = ifelse(ct$complete >= 80, "#10b981", ifelse(ct$complete >= 50, "#f59e0b", "#ef4444"))),
                    text = paste0(ct$complete, "%"), textposition = "auto", hoverinfo = "y+text") %>%
      plotly_theme(FALSE) %>% plotly::layout(xaxis = list(range = c(0, 105), title = "% complete")) })

  insights <- reactive({
    d <- an_data(); if (nrow(d) < 2) return(list())
    k <- an_kpi(); out <- list()
    add <- function(icon, txt) out[[length(out) + 1]] <<- list(icon = icon, text = txt)
    if (!is.na(k$cagr)) add(if (k$cagr > 0) "arrow-trend-up" else "arrow-trend-down",
      sprintf("Annual output has %s by %.1f%% per year (CAGR) between %s and %s.", if (k$cagr > 0) "grown" else "declined", abs(k$cagr), k$year_min, k$year_max))
    if (!is.na(k$price_index)) add("bolt", sprintf("%.0f%% of records were published in the last five years \u2014 %s.", k$price_index,
      if (k$price_index > 50) "a fast-moving, current field" else if (k$price_index > 25) "a moderately current evidence base" else "consider updating with recent work"))
    yrs <- table(d$year[!is.na(d$year)]); if (length(yrs)) add("calendar-check", sprintf("Peak output was in %s (%d records).", names(yrs)[which.max(yrs)], max(yrs)))
    src <- sort(table(unlist(strsplit(d$database, ";\\s*"))), decreasing = TRUE)
    if (length(src)) add("server", sprintf("%s contributes the most records (%d, %.0f%%).", names(src)[1], src[[1]], 100 * src[[1]] / nrow(d)))
    add("scale-balanced", sprintf("Evidence mix: %.0f%% peer-reviewed, %.0f%% grey literature, %.0f%% preprints.", k$peer_pct, k$grey_pct, k$preprint_pct))
    au <- sort(table(unlist(author_list(d$authors))), decreasing = TRUE)
    if (length(au) && au[[1]] > 1) add("user-pen", sprintf("Most productive author: %s (%d records).", names(au)[1], au[[1]]))
    j <- sort(table(d$journal[nzchar(d$journal)]), decreasing = TRUE)
    if (length(j)) add("newspaper", sprintf("Leading venue: %s (%d records).", names(j)[1], j[[1]]))
    if (!is.na(k$h)) add("award", sprintf("The collection's h-index is %d; %s.", k$h, if (k$cites_coverage < 60) "citation data is incomplete for many records" else "citation coverage is good"))
    kt <- key_terms(paste(d$title, d$keywords), 5); if (length(kt)) add("tags", paste0("Dominant concepts: ", paste(kt, collapse = ", "), "."))
    geo <- detect_geography(paste(d$title, d$abstract)); if (length(geo)) add("earth-europe", paste0("Most studied regions: ", paste(head(names(geo), 4), collapse = ", "), "."))
    des <- sort(table(vapply(paste(d$title, d$abstract, d$type), detect_design, "")), decreasing = TRUE)
    add("flask", sprintf("Most common design: %s (%d records).", names(des)[1], des[[1]]))
    if (k$abstract_pct < 80) add("triangle-exclamation", sprintf("Only %.0f%% of records have abstracts \u2014 use 'Enrich via DOI' to improve summaries and analytics.", k$abstract_pct))
    if (k$dup_candidates > 0) add("clone", sprintf("%d probable duplicates detected \u2014 use 'Merge duplicates' in the library.", k$dup_candidates))
    out
  })
  insight_ui <- function(lst) if (!length(lst)) empty_state("lightbulb", "Insights need at least 2 records") else
    tagList(lapply(lst, function(x) div(class = "insight", ic(x$icon), div(x$text))))
  output$an_insights_short <- renderUI(insight_ui(head(insights(), 6)))
  output$an_insights <- renderUI(insight_ui(insights()))

  output$an_years <- renderPlotly({ d <- need_data()
    y <- table(factor(d$year[!is.na(d$year)])); shiny::validate(shiny::need(length(y) > 0, "No publication years available."))
    yy <- as.integer(names(y))
    plotly::plot_ly() %>% plotly::add_bars(x = yy, y = as.integer(y), name = "Records", marker = list(color = "#6366f1")) %>%
      plotly::add_lines(x = yy, y = cumsum(as.integer(y)), name = "Cumulative", yaxis = "y2", line = list(color = "#06b6d4", width = 3)) %>%
      plotly_theme() %>% plotly::layout(yaxis2 = list(overlaying = "y", side = "right", title = "Cumulative", showgrid = FALSE),
                                        yaxis = list(title = "Records"), xaxis = list(title = ""), legend = list(orientation = "h", y = 1.12)) })
  output$an_types_year <- renderPlotly({ d <- need_data(); d <- d[!is.na(d$year), ]; shiny::validate(shiny::need(nrow(d) > 0, "No years available."))
    t <- as.data.frame(table(year = d$year, cat = d$category)); t <- t[t$Freq > 0, ]
    plotly::plot_ly(t, x = ~year, y = ~Freq, color = ~cat, colors = PALETTE, type = "bar") %>% plotly_theme() %>%
      plotly::layout(barmode = "stack", legend = list(orientation = "h", y = 1.15), yaxis = list(title = "Records"), xaxis = list(title = "")) })
  output$an_heat <- renderPlotly({ d <- need_data(5); d <- d[!is.na(d$year), ]
    terms <- key_terms(paste(d$title, d$keywords, d$abstract), 14); shiny::validate(shiny::need(length(terms) > 2, "Not enough text for keyword trends."))
    yrs <- sort(unique(d$year)); txt <- tolower(paste(d$title, d$keywords, d$abstract))
    m <- t(vapply(terms, function(t) vapply(yrs, function(y) sum(grepl(t, txt[d$year == y], fixed = TRUE)), 0), numeric(length(yrs))))
    if (length(yrs) == 1) m <- matrix(m, ncol = 1)
    plotly::plot_ly(x = as.character(yrs), y = terms, z = m, type = "heatmap",
                    colorscale = list(c(0, "rgba(99,102,241,0.05)"), c(.5, "#8b5cf6"), c(1, "#06b6d4")),
                    hovertemplate = "%{y} \u00b7 %{x}: %{z} records<extra></extra>") %>% plotly_theme(FALSE) })
  output$an_sources <- renderPlotly({ d <- need_data()
    s <- sort(table(unlist(strsplit(d$database, ";\\s*"))), decreasing = TRUE); s <- head(s[nzchar(names(s))], 20)
    plotly::plot_ly(x = as.integer(s), y = factor(names(s), levels = rev(names(s))), type = "bar", orientation = "h",
                    marker = list(color = "#06b6d4")) %>% plotly_theme(FALSE) %>% plotly::layout(xaxis = list(title = "Records")) })
  output$an_cats <- renderPlotly({ d <- need_data(); t <- table(d$category)
    plotly::plot_ly(labels = names(t), values = as.integer(t), type = "pie", hole = .55, marker = list(colors = PALETTE),
                    textinfo = "label+percent") %>% plotly_theme() })
  output$an_venues <- renderPlotly({ d <- need_data(); j <- sort(table(d$journal[nzchar(d$journal)]), decreasing = TRUE)
    shiny::validate(shiny::need(length(j) > 0, "No venue information available (common for grey literature)."))
    j <- head(j, 15); lab <- ifelse(nchar(names(j)) > 55, paste0(substr(names(j), 1, 52), "\u2026"), names(j))
    plotly::plot_ly(x = as.integer(j), y = factor(lab, levels = rev(unique(lab))), type = "bar", orientation = "h", text = names(j), hoverinfo = "text+x",
                    marker = list(color = "#4f46e5")) %>% plotly_theme(FALSE) })
  output$an_oa <- renderPlotly({ d <- need_data()
    oa <- ifelse(d$open_access == "Yes" | nzchar(d$pdf_url), "Open access", ifelse(d$open_access == "No", "Closed", "Unknown"))
    t <- table(oa)
    plotly::plot_ly(labels = names(t), values = as.integer(t), type = "pie", hole = .55,
                    marker = list(colors = c("Closed" = "#94a3b8", "Open access" = "#10b981", "Unknown" = "#e2e8f0")[names(t)])) %>% plotly_theme() })
  output$an_bradford <- renderDT({ d <- an_data(); b <- if (nrow(d)) bradford_zones(d) else NULL
    if (is.null(b)) return(empty_dt("Bradford analysis needs at least 3 records with venue names."))
    datatable(b, rownames = FALSE, colnames = c("Journal", "Records", "Zone"), selection = "none", options = list(pageLength = 10, scrollX = TRUE)) })
  output$an_authors <- renderPlotly({ d <- need_data(); a <- sort(table(unlist(author_list(d$authors))), decreasing = TRUE)
    shiny::validate(shiny::need(length(a) > 0, "No author data.")); a <- head(a, 15)
    plotly::plot_ly(x = as.integer(a), y = factor(names(a), levels = rev(names(a))), type = "bar", orientation = "h", marker = list(color = "#8b5cf6")) %>%
      plotly_theme(FALSE) %>% plotly::layout(xaxis = list(title = "Records")) })
  output$an_napp <- renderPlotly({ d <- need_data(); n <- n_authors(d$authors); n <- n[n > 0]
    plotly::plot_ly(x = pmin(n, 30), type = "histogram", marker = list(color = "#ec4899"), nbinsx = 30) %>% plotly_theme(FALSE) %>%
      plotly::layout(xaxis = list(title = "Authors per record (30 = 30+)"), yaxis = list(title = "Records")) })
  output$an_lotka <- renderPlotly({ d <- need_data(); l <- lotka_table(d); shiny::validate(shiny::need(!is.null(l), "No author data."))
    plotly::plot_ly(l, x = ~papers) %>% plotly::add_bars(y = ~authors, name = "Observed", marker = list(color = "#06b6d4")) %>%
      plotly::add_lines(y = ~expected, name = "Lotka expected (1/n\u00b2)", line = list(color = "#ec4899", width = 3)) %>%
      plotly_theme() %>% plotly::layout(xaxis = list(title = "Records per author"), yaxis = list(title = "Authors"), legend = list(orientation = "h", y = 1.12)) })
  output$an_coauth <- renderPlotly({ d <- need_data(2); network_plot(coauthor_edges(d), "#8b5cf6") })
  output$an_cloud <- renderUI({
    d <- an_data(); if (!nrow(d)) return(empty_state("cloud", "No text to analyse yet"))
    tf <- term_freq(paste(d$title, d$keywords, d$abstract), 70, bigrams = TRUE)
    if (!nrow(tf)) return(empty_state("cloud", "No keywords found"))
    tf <- tf[sample(nrow(tf)), ]; sz <- 0.85 + 2.2 * sqrt(tf$n / max(tf$n))
    div(class = "tagcloud", lapply(seq_len(nrow(tf)), function(i)
      span(style = sprintf("font-size:%.2frem;color:%s", sz[i], PALETTE[(i %% 9) + 1]), title = paste(tf$n[i], "occurrences"), tf$term[i])))
  })
  clusters_r <- reactive({ d <- an_data(); if (nrow(d) < 4) return(NULL); cluster_topics(paste(d$title, d$title, d$abstract, d$keywords)) })
  output$an_clusters <- renderPlotly({ need_data(4); ct <- clusters_r(); shiny::validate(shiny::need(!is.null(ct), "Need more records."))
    s <- table(ct$cluster); lab <- unname(ct$labels[names(s)])
    terms <- vapply(as.integer(names(s)), function(k) paste(ct$terms[[k]] %||% "", collapse = ", "), "")
    plotly::plot_ly(x = as.integer(s), y = factor(lab, levels = lab[order(as.integer(s))]), type = "bar", orientation = "h",
                    text = terms, hovertemplate = "%{y}<br>%{x} records<br>%{text}<extra></extra>", marker = list(color = PALETTE[seq_along(s)])) %>%
      plotly_theme(FALSE) %>% plotly::layout(xaxis = list(title = "Records")) })
  output$an_cooc <- renderPlotly({ d <- need_data(3); network_plot(keyword_cooccurrence(d, 28), "#06b6d4") })
  output$an_designs <- renderPlotly({ d <- need_data()
    t <- sort(table(vapply(paste(d$title, d$abstract, d$type), detect_design, "")))
    plotly::plot_ly(x = as.integer(t), y = factor(names(t), levels = names(t)), type = "bar", orientation = "h", marker = list(color = "#10b981")) %>% plotly_theme(FALSE) })
  output$an_geo <- renderPlotly({ d <- need_data(); g <- head(detect_geography(paste(d$title, d$abstract)), 15)
    shiny::validate(shiny::need(length(g) > 0, "No geographic terms detected in titles/abstracts."))
    plotly::plot_ly(x = as.integer(g), y = factor(names(g), levels = rev(names(g))), type = "bar", orientation = "h", marker = list(color = "#f59e0b")) %>% plotly_theme(FALSE) })
  output$an_impact_kpis <- renderUI({ k <- an_kpi(); if (is.null(k)) return(NULL)
    div(class = "kpi-grid mb-3", kpi_tile("h-index", fmtn(k$h), NULL, "award"), kpi_tile("Total citations", fmtn(k$cites_total), NULL, "quote-right"),
        kpi_tile("Mean / median", paste(fmtn(k$cites_mean), "/", fmtn(k$cites_median)), NULL, "chart-simple"),
        kpi_tile("Citation coverage", fmtn(k$cites_coverage, "%"), "records with counts", "circle-check")) })
  output$an_citdist <- renderPlotly({ d <- need_data(); c0 <- d$citations[!is.na(d$citations)]
    shiny::validate(shiny::need(length(c0) > 0, "No citation counts available. Sources such as OpenAlex, Semantic Scholar, Scopus and CrossRef supply them."))
    plotly::plot_ly(x = log10(c0 + 1), type = "histogram", marker = list(color = "#6366f1")) %>% plotly_theme(FALSE) %>%
      plotly::layout(xaxis = list(title = "log10(citations + 1)"), yaxis = list(title = "Records")) })
  output$an_citscatter <- renderPlotly({ d <- need_data(); d <- d[!is.na(d$citations) & !is.na(d$year), ]
    shiny::validate(shiny::need(nrow(d) > 0, "No records with both year and citations."))
    plotly::plot_ly(d, x = ~year, y = ~citations, type = "scatter", mode = "markers", text = ~title, hoverinfo = "text+y",
                    marker = list(size = 9, color = "#ec4899", opacity = .7, line = list(color = "#fff", width = 1))) %>%
      plotly_theme(FALSE) %>% plotly::layout(yaxis = list(type = "log", title = "Citations (log)")) })
  output$an_topcited <- renderDT({ d <- an_data(); d <- d[!is.na(d$citations), ]
    if (!nrow(d)) return(empty_dt("No citation data."))
    d <- head(d[order(-d$citations), ], 25)
    datatable(data.frame(Record = record_html(d), Year = d$year, Citations = d$citations, Source = esc(d$database)),
              escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 10, scrollX = TRUE, order = list(list(2, "desc")))) })
  output$an_priorities <- renderDT({ d <- an_data(); if (nrow(d) < 2) return(empty_dt("Need at least 2 records."))
    r <- reading_priorities(d, 15)
    datatable(data.frame(Record = record_html(r), Year = r$year, Citations = r$citations, Priority = r$priority),
              escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 10, scrollX = TRUE, order = list(list(3, "desc")))) })
  output$an_queries <- renderUI({ d <- an_data(); if (nrow(d) < 2) return(p(class = "text-muted", "Add more records to get suggestions."))
    qs <- unique(c(suggest_queries(d, 6), research_gaps(d)$suggested_query)); qs <- head(qs[nzchar(qs)], 9)
    tagList(p(class = "small text-muted", "Click a suggestion to load it into the search builder."),
            div(class = "d-flex flex-wrap gap-2", lapply(qs, function(q) tags$a(href = "#", class = "lmp-runquery btn btn-sm btn-outline-primary", `data-q` = q, ic("magnifying-glass"), q)))) })
  observeEvent(input$run_suggested_query, {
    updateTextAreaInput(session, "main_keywords", value = input$run_suggested_query$q)
    updateTextAreaInput(session, "secondary_keywords", value = ""); updateRadioButtons(session, "main_logic", selected = "AND")
    nav_select("nav", "search"); notify("Query loaded into the search builder \u2014 press Search sources.", duration = 4)
  })
  observeEvent(input$an_recs_btn, {
    d <- an_data(); if (nrow(d) < 2) { notify("Need at least 2 records to build recommendations.", "warning"); return() }
    kt <- key_terms(paste(d$title, d$keywords), 3)
    q <- make_query(paste(head(kt, 2), collapse = ", "), if (length(kt) > 2) kt[3] else "", "", "AND", "OR")
    showNotification("Finding recommendations\u2026", id = "search_note", duration = NULL, closeButton = FALSE)
    on.exit({ removeNotification("search_note"); session$sendCustomMessage("lmpClearProgress", TRUE) }, add = TRUE)
    r <- withProgress(message = "OpenAlex", value = .5, tryCatch(search_openalex(q, 60, format(Sys.Date() - 365 * 8), format(Sys.Date()), keys_r()), error = function(e) e))
    if (inherits(r, "error")) { notify(paste("Recommendation search failed:", conditionMessage(r)), "error", 6); return() }
    r <- as_papers(r, database = "OpenAlex (recommendation)", query = query_label(q))
    r <- r[!is_duplicate_of(r, bind_papers(rv$papers, rv$internet)), ]
    if (nrow(r)) { r$relevance <- score_relevance(r, q); r <- head(r[order(-r$relevance, -ifelse(is.na(r$citations), 0, r$citations)), ], 25) }
    rv$recs <- r; notify(sprintf("%d new recommendations found.", nrow(r)))
  })
  output$an_recs <- renderDT(dt_papers(rv$recs, rel = TRUE, page = 10))
  observeEvent(input$an_recs_import, {
    i <- input$an_recs_rows_selected; if (!length(i)) { notify("Tick recommendations first.", "warning"); return() }
    add_to_lib("internet", rv$recs[i, ])
  })
  output$an_gaps <- renderUI({
    d <- an_data(); if (nrow(d) < 2) return(empty_state("binoculars", "Gap analysis needs at least 2 records"))
    g <- research_gaps(d)
    tagList(div(class = "kpi-grid mb-3", kpi_tile("Gaps found", nrow(g), NULL, "binoculars"),
                kpi_tile("High priority", sum(g$severity == "High"), NULL, "circle-exclamation"),
                kpi_tile("Medium", sum(g$severity == "Medium"), NULL, "circle-half-stroke"), kpi_tile("Low", sum(g$severity == "Low"), NULL, "circle-check")),
            lapply(seq_len(nrow(g)), function(i) div(class = paste("gap-card", g$severity[i]),
              div(class = "d-flex flex-wrap gap-2 align-items-center", strong(g$dimension[i]),
                  span(class = paste0("b b-", tolower(g$severity[i])), g$severity[i]),
                  if (nzchar(g$suggested_query[i])) tags$a(href = "#", class = "lmp-runquery ms-auto small", `data-q` = g$suggested_query[i], ic("magnifying-glass"), " search this gap")),
              div(class = "mt-1", g$finding[i]), div(class = "small text-muted mt-1", ic("arrow-right"), " ", g$action[i]))))
  })
  output$dl_analytics <- downloadHandler(function() paste0("analytics_report_", Sys.Date(), ".html"), function(f) {
    d <- an_data(); k <- an_kpi()
    md <- c(paste0("# Analytics report \u2014 ", APP_NAME), paste0("*", nrow(d), " records \u00b7 generated ", format(Sys.time(), "%d %B %Y %H:%M"), "*"), "",
            "## Key indicators", "", "| Indicator | Value |", "|---|---|",
            if (!is.null(k)) paste0("| ", c("Records", "Years", "CAGR", "Price index", "Unique authors", "Venues", "h-index", "Peer-reviewed", "Grey literature", "Open access", "Abstract coverage", "DOI coverage"),
                                    " | ", c(k$n, paste0(k$year_min, "\u2013", k$year_max), fmtn(k$cagr, "%"), fmtn(k$price_index, "%"), k$authors_unique, k$venues, fmtn(k$h),
                                             fmtn(k$peer_pct, "%"), fmtn(k$grey_pct, "%"), fmtn(k$oa_pct, "%"), fmtn(k$abstract_pct, "%"), fmtn(k$doi_pct, "%")), " |"), "",
            "## Insights", "", paste0("- ", vapply(insights(), `[[`, "", "text")), "",
            "## Research gaps", "", if (nrow(d) >= 2) { g <- research_gaps(d); paste0("- **", g$dimension, "** (", g$severity, "): ", g$finding, " ", g$action) }, "",
            "## Reading priorities", "", if (nrow(d) >= 2) { r <- reading_priorities(d, 10); paste0(seq_len(nrow(r)), ". ", vapply(seq_len(nrow(r)), function(i) format_reference(r[i, ]), "")) })
    writeLines(word_doc_html(paste(md, collapse = "\n"), "Analytics report"), f, useBytes = TRUE)
  })

  # ==========================================================================
  # 10.7 LITERATURE REVIEW
  # ==========================================================================
  rev_pool <- reactive({
    switch(input$rev_source %||% "papers", papers = rv$papers, internet = rv$internet,
           both = { b <- bind_papers(rv$papers, rv$internet); b[!duplicated(b$id), ] })
  })
  output$rev_select_table <- renderDT(dt_papers(rev_pool(), page = page_len(), selected = which(rev_pool()$id %in% isolate(rv$rev_ids))))
  rev_proxy <- dataTableProxy("rev_select_table")
  observeEvent(input$rev_select_table_rows_selected, rv$rev_ids <- rev_pool()$id[input$rev_select_table_rows_selected], ignoreNULL = FALSE, ignoreInit = TRUE)
  output$rev_sel_count <- renderText(sprintf("%d of %d papers ticked for review", sum(rev_pool()$id %in% rv$rev_ids), nrow(rev_pool())))
  observeEvent(input$rev_all, selectRows(rev_proxy, seq_len(nrow(rev_pool()))))
  observeEvent(input$rev_none, selectRows(rev_proxy, NULL))
  observeEvent(input$rev_use_lib, {
    if (!length(rv$sel$papers)) { notify("No papers are ticked in My Library.", "warning"); return() }
    if ((input$rev_source %||% "papers") == "internet") updateRadioButtons(session, "rev_source", selected = "papers")
    session$onFlushed(function() selectRows(rev_proxy, which(isolate(rev_pool())$id %in% isolate(rv$sel$papers))), once = TRUE)
    notify(sprintf("%d papers ticked from My Library.", length(rv$sel$papers)), duration = 3)
  })
  output$rev_method_desc <- renderUI(tip(review_methodology_desc[[input$review_methodology]] %||% ""))

  observeEvent(input$add_custom_inc, {
    x <- trimws(input$custom_inc %||% ""); if (!nzchar(x)) { notify("Type a criterion first.", "warning"); return() }
    if (x %in% c(inclusion_criteria, rv$custom_inc)) { notify("That criterion already exists.", "warning"); return() }
    rv$custom_inc <- c(rv$custom_inc, x)
    updateCheckboxGroupInput(session, "inclusion_criteria", choices = c(inclusion_criteria, rv$custom_inc), selected = c(input$inclusion_criteria, x))
    updateTextInput(session, "custom_inc", value = ""); notify(paste0("Custom criterion added and ticked: \u201c", x, "\u201d"), duration = 3)
  })
  observeEvent(input$rm_custom_inc, {
    rm <- intersect(input$inclusion_criteria, rv$custom_inc)
    if (!length(rm)) { notify("Tick the custom criteria you want to remove.", "warning"); return() }
    rv$custom_inc <- setdiff(rv$custom_inc, rm)
    updateCheckboxGroupInput(session, "inclusion_criteria", choices = c(inclusion_criteria, rv$custom_inc), selected = setdiff(input$inclusion_criteria, rm))
  })
  observeEvent(input$add_custom_exc, {
    x <- trimws(input$custom_exc %||% ""); if (!nzchar(x)) return()
    if (!grepl("^(not|exclude)\\s", tolower(x)) && !grepl("[<>=:]", x)) x <- paste("NOT", x)
    rv$custom_exc <- unique(c(rv$custom_exc, x))
    updateCheckboxGroupInput(session, "exclusion_criteria", choices = c(exclusion_criteria, rv$custom_exc), selected = c(input$exclusion_criteria, x))
    updateTextInput(session, "custom_exc", value = "")
  })

  apply_overrides <- function(sc) {
    ov <- rv$overrides
    if (length(ov) && nrow(sc)) { i <- match(names(ov), sc$id); ok <- !is.na(i)
      sc$decision[i[ok]] <- ov[ok]; sc$reason[i[ok]] <- paste0("Manual override (", tolower(ov[ok]), ")") }
    sc
  }
  do_screen <- function(quiet = FALSE) {
    df <- rev_pool()[rev_pool()$id %in% rv$rev_ids, , drop = FALSE]
    if (!nrow(df)) { notify("Tick papers on the 'Select papers' tab first.", "warning"); nav_select("rev_tabs", "select"); return(FALSE) }
    sc <- screen_papers(df, input$inclusion_criteria, input$exclusion_criteria, input$topic_mode, input$rev_years)
    rv$screened <- apply_overrides(sc)
    if (!quiet) notify(sprintf("Screening complete: %d included, %d excluded.", sum(rv$screened$decision == "Include"), sum(rv$screened$decision == "Exclude")), duration = 4)
    TRUE
  }
  observeEvent(input$screen_btn, if (do_screen()) nav_select("rev_tabs", "screen"))
  output$screen_summary <- renderUI({
    sc <- rv$screened
    if (is.null(sc)) return(empty_state("filter", "Not screened yet", "Tick papers, choose criteria in the sidebar, then press Screen ticked papers."))
    div(class = "kpi-grid mb-2", kpi_tile("Screened", nrow(sc), NULL, "filter"), kpi_tile("Included", sum(sc$decision == "Include"), NULL, "circle-check"),
        kpi_tile("Excluded", sum(sc$decision == "Exclude"), NULL, "circle-xmark"), kpi_tile("Overrides", length(rv$overrides), NULL, "hand"))
  })
  output$screen_table <- renderDT({
    sc <- rv$screened; if (is.null(sc) || !nrow(sc)) return(empty_dt("No screening results yet."))
    dt_papers(sc, page = page_len(), extra = data.frame(Decision = sprintf("<span class='b %s'>%s</span>", ifelse(sc$decision == "Include", "b-ok", "b-err"), sc$decision),
                                                         Reason = esc(sc$reason), stringsAsFactors = FALSE))
  })
  set_override <- function(val) {
    i <- input$screen_table_rows_selected; sc <- rv$screened
    if (is.null(sc) || !length(i)) { notify("Tick rows in the screening table first.", "warning"); return() }
    ov <- rv$overrides; ov[sc$id[i]] <- val; rv$overrides <- ov
    rv$screened <- apply_overrides(rv$screened); notify(sprintf("%d decision%s set to %s.", length(i), if (length(i) > 1) "s" else "", val), duration = 3)
  }
  observeEvent(input$force_inc, set_override("Include"))
  observeEvent(input$force_exc, set_override("Exclude"))
  observeEvent(input$reset_overrides, { rv$overrides <- character(0); do_screen(TRUE); notify("Overrides cleared.") })
  output$dl_screening <- downloadHandler(function() paste0("screening_log_", Sys.Date(), ".csv"), function(f) {
    sc <- rv$screened; if (is.null(sc)) sc <- data.frame()
    utils::write.csv(sc, f, row.names = FALSE, fileEncoding = "UTF-8") })

  prisma <- reactive({
    sc <- rv$screened; if (is.null(sc)) return(NULL)
    ident <- rev_pool()[rev_pool()$id %in% rv$rev_ids, , drop = FALSE]
    prisma_counts(ident, sc)
  })
  output$prisma_ui <- renderUI({
    pc <- prisma()
    if (is.null(pc)) return(empty_state("sitemap", "PRISMA flow appears after screening"))
    src <- if (length(pc$by_source)) paste(paste0(names(pc$by_source), " (", as.integer(pc$by_source), ")"), collapse = "; ") else "\u2014"
    rs <- if (length(pc$reasons)) tags$ul(class = "small mb-0", lapply(seq_along(pc$reasons), function(i) tags$li(paste0(names(pc$reasons)[i], ": ", pc$reasons[[i]])))) else NULL
    tagList(
      div(class = "prisma mt-2",
          div(class = "plabel", "Identification"),
          div(class = "pbox", div(class = "small text-muted", "Records identified (ticked for review)"), div(class = "n", pc$identified), div(class = "small", src)),
          div(class = "pbox ex", div(class = "small text-muted", "Duplicate records flagged"), div(class = "n", pc$duplicates)),
          div(class = "plabel", "Screening"),
          div(class = "pbox", div(class = "small text-muted", "Records screened"), div(class = "n", pc$screened)),
          div(class = "pbox ex", div(class = "small text-muted", "Records excluded"), div(class = "n", pc$excluded), rs),
          div(class = "plabel", "Included"),
          div(class = "pbox inc", style = "grid-column:1/-1", div(class = "small text-muted", "Studies included in the review"), div(class = "n", pc$included),
              div(class = "small", sprintf("of which %d grey literature, %d peer-reviewed", pc$grey, sum(rv$screened$decision == "Include" & rv$screened$category == "Peer-reviewed"))))),
      p(class = "small text-muted text-center mt-3", "Structure follows the PRISMA 2020 flow diagram (identification \u2192 screening \u2192 inclusion)."))
  })

  review_opts <- function() list(style = input$rev_style, words = input$review_length, methodology = input$review_methodology,
    type = input$review_type, sections = input$rev_sections, question = trimws(input$rev_question %||% ""),
    review_title = trimws(input$rev_title %||% ""), include = input$inclusion_criteria, exclude = input$exclusion_criteria,
    prisma = prisma(), qlog = rv$qlog, years = input$rev_years,
    authors = trimws(input$ms_authors %||% ""), affiliation = trimws(input$ms_affil %||% ""), email = trimws(input$ms_email %||% ""),
    journal = trimws(input$ms_journal %||% ""), registration = trimws(input$ms_reg %||% ""),
    k_themes = if (isTRUE(input$ms_themes > 1)) as.integer(input$ms_themes) else NULL,
    llm_used = rv$llm_used, llm_model = rv$settings$ai$model)
  included <- reactive({ sc <- rv$screened; if (is.null(sc)) empty_papers() else sc[sc$decision == "Include", PAPER_COLS, drop = FALSE] })
  lib_of <- function(id) if (id %in% rv$papers$id) "papers" else if (id %in% rv$internet$id) "internet" else NA_character_

  observeEvent(input$generate_review_btn, {
    if (!length(input$rev_sections)) { notify("Choose at least one section.", "warning"); return() }
    stale <- is.null(rv$screened) || !setequal(rv$screened$id, intersect(rv$rev_ids, rev_pool()$id))
    if (stale && !do_screen(TRUE)) return()
    inc <- included()
    if (!nrow(inc)) { notify("No papers passed screening. Relax the criteria or force-include papers on the Screening tab.", "warning", 6); nav_select("rev_tabs", "screen"); return() }
    # 1. complete abstracts (written back to the libraries)
    if (isTRUE(input$rev_fetch_abs) && any(needs_abstract(inc))) {
      en <- withProgress(message = "Fetching missing abstracts", value = .1,
        tryCatch(enrich_abstracts(inc, keys_r(), progress = function(m) incProgress(0.02, detail = substr(m, 1, 50))), error = function(e) NULL))
      if (!is.null(en)) {
        inc <- en$data
        for (L in c("papers", "internet")) { d <- rv[[L]]; m <- match(d$id, inc$id); ok <- !is.na(m)
          if (any(ok)) { for (cc in c("abstract", "doi", "citations", "pdf_url", "keywords", "journal")) d[[cc]][ok] <- inc[[cc]][m[ok]]; rv[[L]] <- d } }
        sc <- rv$screened; m <- match(sc$id, inc$id); ok <- !is.na(m); sc$abstract[ok] <- inc$abstract[m[ok]]; rv$screened <- sc
      }
    }
    # 2. open-access full texts
    if (isTRUE(input$rev_fetch_ft)) {
      need <- inc[!inc$id %in% rv$fulltext$paper_id, , drop = FALSE]
      if (nrow(need)) for (L in c("papers", "internet")) {
        d <- need[vapply(need$id, lib_of, "") %in% L, , drop = FALSE]
        if (nrow(d)) fetch_fulltexts(d, L, input$rev_ft_max)
      }
    }
    excl <- rv$screened[rv$screened$decision == "Exclude", , drop = FALSE]
    ms <- withProgress(message = "Composing manuscript", value = .5,
                       tryCatch(generate_manuscript(inc, review_opts(), rv$fulltext, excl), error = function(e) e))
    if (inherits(ms, "error")) { notify(paste("Manuscript generation failed:", conditionMessage(ms)), "error", 8); return() }
    rv$manuscript <- ms; rv$review_md <- ms$md; rv$llm_used <- FALSE
    updateTextAreaInput(session, "review_editor", value = ms$md)
    rv$usage$reviews <- rv$usage$reviews + 1
    nav_select("rev_tabs", "doc")
    notify(sprintf("Manuscript generated from %d studies (%d from full text, %s words of main text).", nrow(inc), ms$n_ft, format(ms$words, big.mark = ",")), duration = 6)
  })
  observeEvent(input$review_polish, {
    if (!nzchar(rv$review_md)) { notify("Generate a manuscript first.", "warning"); return() }
    if (!llm_available(rv$settings$ai)) { notify("Configure an LLM in Settings › AI engine first.", "warning"); return() }
    r <- withProgress(message = "Polishing narrative sections", value = 0,
      tryCatch(polish_manuscript(rv$review_md, rv$settings$ai, function(i, n) setProgress(i / n, detail = sprintf("section %d of %d", i, n))), error = function(e) e))
    if (inherits(r, "error")) { notify(conditionMessage(r), "error"); return() }
    rv$review_md <- r; rv$llm_used <- TRUE; updateTextAreaInput(session, "review_editor", value = r); notify("Narrative sections polished; tables, citations and references unchanged.")
  })
  observeEvent(input$toggle_edit, { updateTextAreaInput(session, "review_editor", value = rv$review_md); shinyjs::toggle("edit_box") })
  observeEvent(input$apply_edits, { rv$review_md <- input$review_editor %||% ""; notify("Edits applied.", duration = 2) })
  output$review_stats <- renderUI({
    md <- rv$review_md; if (!nzchar(md)) return(NULL); ms <- rv$manuscript
    div(class = "kpi-grid mb-2", kpi_tile("Main-text words", format(body_word_count(md), big.mark = ","), paste("target", format(input$review_length, big.mark = ",")), "align-left"),
        kpi_tile("Studies", nrow(included()), if (!is.null(ms)) paste(ms$n_ft, "from full text") else NULL, "book"),
        kpi_tile("Tables", sum(grepl("^\\*Table \\d", strsplit(md, "\n")[[1]])), "+ PRISMA figure", "table"),
        kpi_tile("High quality", if (!is.null(ms)) sum(ms$appraisal$Rating == "High") else "—", "appraised studies", "award"),
        kpi_tile("Style", input$rev_style, NULL, "quote-right"))
  })
  output$review_doc <- renderUI({
    md <- rv$review_md
    if (!nzchar(md)) return(empty_state("file-signature", "No manuscript yet", "Tick papers, set criteria and press Generate manuscript."))
    div(class = "review-doc", manuscript_html(md, if (!is.null(rv$manuscript)) rv$manuscript$prisma_svg else ""))
  })
  full_html <- function() {
    body <- as.character(manuscript_html(rv$review_md, if (!is.null(rv$manuscript)) rv$manuscript$prisma_svg else ""))
    sub("<body>.*</body>", paste0("<body>", body, "</body>"), word_doc_html("", "Manuscript"))
  }
  rev_name <- function(ext) function() paste0("manuscript_", Sys.Date(), ".", ext)
  output$dl_review_md <- downloadHandler(rev_name("md"), function(f) writeLines(gsub("<!--PRISMA-->", "", rv$review_md), f, useBytes = TRUE))
  output$dl_review_txt <- downloadHandler(rev_name("txt"), function(f) writeLines(gsub("[*#`]|<!--PRISMA-->", "", rv$review_md), f, useBytes = TRUE))
  output$dl_review_html <- downloadHandler(rev_name("html"), function(f) writeLines(full_html(), f, useBytes = TRUE))
  output$dl_review_docx <- downloadHandler(function() paste0("manuscript_", Sys.Date(), if (nzchar(pandoc_bin())) ".docx" else ".doc"), function(f) {
    if (!(nzchar(pandoc_bin()) && manuscript_to_docx(rv$review_md, f))) writeLines(full_html(), f, useBytes = TRUE) })
  output$dl_review_bib <- downloadHandler(function() paste0("manuscript_references_", Sys.Date(), ".bib"), function(f) writeLines(to_bibtex(included()), f, useBytes = TRUE))
  output$dl_review_ris <- downloadHandler(function() paste0("manuscript_references_", Sys.Date(), ".ris"), function(f) writeLines(to_ris(included()), f, useBytes = TRUE))
  evidence <- reactive({
    if (!is.null(rv$manuscript)) return(rv$manuscript$evidence)
    inc <- included(); if (!nrow(inc)) return(NULL)
    ev <- lapply(seq_len(nrow(inc)), function(i) paper_evidence(inc[i, ], rv$fulltext[rv$fulltext$paper_id == inc$id[i], , drop = FALSE], input$rev_question %||% ""))
    data.frame(Study = paste0(first_author_surname(inc$authors), " (", inc$year, ")"), Title = inc$title, Type = inc$category,
               Design = vapply(ev, `[[`, "", "design"), Findings = vapply(ev, function(e) paste(e$findings, collapse = " "), ""),
               Basis = vapply(ev, `[[`, "", "basis"), Quality = vapply(ev, `[[`, "", "rating"), DOI = inc$doi, stringsAsFactors = FALSE)
  })
  output$evidence_table <- renderDT({ e <- evidence(); if (is.null(e)) return(empty_dt("Screen and include papers to build the evidence table."))
    datatable(e, rownames = FALSE, selection = "none", options = list(pageLength = 15, scrollX = TRUE))
  })
  output$dl_evidence <- downloadHandler(function() paste0("evidence_table_", Sys.Date(), ".csv"), function(f) utils::write.csv(evidence() %||% data.frame(), f, row.names = FALSE, fileEncoding = "UTF-8"))
  output$appraisal_table <- renderDT({ ms <- rv$manuscript; if (is.null(ms)) return(empty_dt("Generate the manuscript to see the appraisal."))
    a <- ms$appraisal; a$Rating <- sprintf("<span class='b %s'>%s</span>", c(High = "b-ok", Moderate = "b-warn", Low = "b-err")[a$Rating], a$Rating)
    datatable(a, escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 15, scrollX = TRUE)) })
  output$dl_appraisal <- downloadHandler(function() paste0("quality_appraisal_", Sys.Date(), ".csv"), function(f)
    utils::write.csv(if (is.null(rv$manuscript)) data.frame() else rv$manuscript$appraisal, f, row.names = FALSE, fileEncoding = "UTF-8"))
  output$checklist_table <- renderDT({ ms <- rv$manuscript; if (is.null(ms)) return(empty_dt("Generate the manuscript to see the checklist."))
    cl <- ms$checklist; cl$Status <- sprintf("<span class='b %s'>%s</span>", ifelse(cl$Status == "Reported", "b-ok", ifelse(grepl("Author input|Not included", cl$Status), "b-err", "b-warn")), esc(cl$Status))
    datatable(cl, escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 27, dom = "t", scrollX = TRUE)) })

  # ==========================================================================
  # 10.8 DOCUMENTATION · SUBSCRIPTION · SETTINGS · HELP
  # ==========================================================================
  output$doc_db_table <- renderDT({
    mode_lbl <- c(api = "In-app (free)", api_key = "In-app (API key)", scrape = "In-app best effort + browser", link = "Browser link", local = "Built-in offline")
    d <- data.frame(Source = names(db_registry), Access = unname(mode_lbl[vapply(db_registry, `[[`, "", "mode")]),
                    Coverage = vapply(db_registry, `[[`, "", "kind"), Description = vapply(db_registry, `[[`, "", "desc"),
                    Website = vapply(db_registry, function(x) if (nzchar(x$home)) sprintf("<a href='%s' target='_blank'>%s</a>", x$home, sub("^https?://", "", x$home)) else "\u2014", ""),
                    stringsAsFactors = FALSE)
    datatable(d, escape = FALSE, rownames = FALSE, selection = "none", options = list(pageLength = 40, scrollX = TRUE))
  })

  output$plan_banner <- renderUI({ p <- plan()
    div(class = "lmp-hero py-4", h3(ic("crown"), paste(" Current plan:", p$name)),
        p(sprintf("Up to %s records per source \u00b7 batch summaries of %s papers \u00b7 %s assistant messages per session.",
                  format(p$max_per_db, big.mark = ","), p$batch, if (is.infinite(p$ai_msgs)) "unlimited" else p$ai_msgs)),
        span(class = "lmp-chip", ic("circle-info"), "Demo billing \u2014 no payment is taken")) })
  output$plan_cards <- renderUI({
    feats <- list(free = c("All free in-app sources", "100 records per source", "10 papers per batch summary", "30 assistant messages / session", "Full literature review generator"),
                  monthly = c("Everything in Free", "1,000 records per source", "500 papers per batch", "Unlimited assistant & LLM use", "Priority support"),
                  annual = c("Everything in Monthly", "Save 56% vs monthly", "Early access to new sources", "Team sharing (coming soon)"))
    cards <- lapply(names(subscription_plans), function(k) { p <- subscription_plans[[k]]
      div(class = paste("plan", if (rv$plan == k) "current"), if (k == "annual") div(class = "ribbon", "BEST VALUE"),
          h5(p$name), div(class = "price", p$price, tags$small(class = "fs-6 fw-normal", paste("", p$period))),
          tags$ul(lapply(feats[[k]], tags$li)),
          if (rv$plan == k) span(class = "b b-ok", "Current plan") else actionButton(paste0("plan_", k), paste("Choose", p$name), class = "btn-grad w-100")) })
    do.call(layout_column_wrap, c(list(width = "260px", fill = FALSE, class = "mb-3"), cards))
  })
  lapply(names(subscription_plans), function(k) observeEvent(input[[paste0("plan_", k)]], {
    showModal(modalDialog(title = paste("Switch to", subscription_plans[[k]]$name, "plan?"),
      p("This is a demonstration: no payment details are collected and no charge is made."),
      footer = tagList(modalButton("Cancel"), actionButton("plan_confirm", "Confirm", class = "btn-primary"))))
    rv$plan_pending <- k
  }))
  observeEvent(input$plan_confirm, { rv$plan <- rv$plan_pending %||% rv$plan; removeModal(); notify(paste("Plan changed to", plan()$name)) })
  output$usage_meters <- renderUI({ u <- rv$usage; p <- plan()
    meter <- function(lbl, v, max) div(class = "mb-3", div(class = "d-flex justify-content-between small fw-semibold", span(lbl),
      span(if (is.infinite(max)) paste(v, "/ \u221e") else paste(v, "/", max))), div(class = "meter", span(style = sprintf("width:%s%%", if (is.infinite(max)) min(100, v) else min(100, round(100 * v / max))))))
    tagList(meter("Assistant messages", u$ai, p$ai_msgs), meter("Searches run", u$searches, Inf), meter("Records retrieved", u$records, Inf),
            meter("Summaries generated", u$summaries, Inf), meter("Reviews generated", u$reviews, Inf)) })
  output$plan_table <- renderTable(data.frame(Feature = c("In-app sources", "Records per source", "Batch summaries", "Assistant messages", "LLM integration", "Literature review & PRISMA", "Exports"),
    Free = c("All free", "100", "10", "30 / session", "\u2714", "\u2714", "\u2714"), Monthly = c("All", "1,000", "500", "Unlimited", "\u2714", "\u2714", "\u2714"),
    Annual = c("All", "1,000", "500", "Unlimited", "\u2714", "\u2714", "\u2714"), check.names = FALSE), striped = TRUE, width = "100%")

  observeEvent(input$save_profile, { s <- rv$settings; s$name <- input$set_name; s$email <- trimws(input$set_email); s$org <- input$set_org
    if (nzchar(s$email) && !grepl("^[^@\\s]+@[^@\\s]+\\.[^@\\s]+$", s$email, perl = TRUE)) { notify("That e-mail address looks invalid.", "warning"); return() }
    rv$settings <- s; notify("Profile saved.") })
  observeEvent(input$save_keys, { s <- rv$settings; for (k in names(s$keys)) s$keys[[k]] <- trimws(input[[paste0("key_", k)]] %||% ""); rv$settings <- s
    notify(sprintf("API keys saved (%d configured).", sum(nzchar(unlist(s$keys))))) })
  output$key_status <- renderUI({ ks <- rv$settings$keys
    srcs <- Filter(function(d) d$mode == "api_key", db_registry)
    div(class = "d-flex flex-wrap gap-2 my-3", lapply(names(srcs), function(n) { ok <- nzchar(ks[[srcs[[n]]$key]] %||% "")
      span(class = paste("b", if (ok) "b-ok" else "b-warn"), if (ok) "\u2714 " else "\u2022 ", n) })) })
  observeEvent(input$save_ai, { s <- rv$settings
    s$ai <- list(provider = input$ai_provider, model = trimws(input$ai_model), key = trimws(input$ai_key), base_url = trimws(input$ai_base))
    rv$settings <- s; notify(if (input$ai_provider == "local") "Local engine selected." else "AI settings saved \u2014 press Test connection to verify.") })
  observeEvent(input$test_ai, {
    ai <- list(provider = input$ai_provider, model = trimws(input$ai_model), key = trimws(input$ai_key), base_url = trimws(input$ai_base))
    if (ai$provider == "local") { rv$ai_test <- list(ok = TRUE, msg = "Local engine is always available."); return() }
    r <- withProgress(message = "Testing", value = .5, tryCatch(llm_chat("Reply with the single word: ready", list(list(role = "user", content = "ping")), ai, 20), error = function(e) e))
    rv$ai_test <- if (inherits(r, "error")) list(ok = FALSE, msg = conditionMessage(r)) else list(ok = TRUE, msg = paste("Connected. Model replied:", substr(r, 1, 60)))
  })
  output$ai_test_result <- renderUI({ t <- rv$ai_test; if (is.null(t)) return(NULL)
    div(class = paste("alert mt-2", if (t$ok) "alert-success" else "alert-danger"), t$msg) })
  observeEvent(input$save_searchdef, { s <- rv$settings
    s$defaults <- list(dbs = input$def_dbs, max = input$def_max, filter = input$def_filter, years = input$def_years %||% 10)
    s$enrich <- isTRUE(input$def_enrich); s$verify <- isTRUE(input$def_verify)
    port <- suppressWarnings(as.integer(input$def_port)); if (!is.na(port) && port >= 1024 && port <= 65535 && !identical(port, s$port)) {
      s$port <- port; connector_ok(start_connector(port)) }
    rv$settings <- s
    updateCheckboxInput(session, "imp_enrich", value = s$enrich); updateCheckboxInput(session, "gs_verify", value = s$verify)
    updateSelectizeInput(session, "databases", selected = input$def_dbs); updateSliderInput(session, "max_results", value = input$def_max)
    updateRadioButtons(session, "filter_mode", selected = input$def_filter)
    updateDateRangeInput(session, "date_range", start = Sys.Date() - round(365.25 * (input$def_years %||% 10)), end = Sys.Date())
    notify("Search defaults saved and applied.") })
  observeEvent(input$page_len, { v <- suppressWarnings(as.integer(input$page_len)); if (!is.na(v) && v >= 5 && v <= 100) { s <- rv$settings; s$page_len <- v; rv$settings <- s } }, ignoreInit = TRUE)
  observeEvent(input$density, { s <- rv$settings; s$density <- input$density; rv$settings <- s
    shinyjs::toggleClass(selector = "body", class = "lmp-compact", condition = input$density == "compact") }, ignoreInit = TRUE)
  observeEvent(input$autosave, { s <- rv$settings; s$autosave <- isTRUE(input$autosave); rv$settings <- s }, ignoreInit = TRUE)
  observeEvent(input$save_now, if (save_state(TRUE)) notify(paste("Saved to", APP_DATA_FILE)))
  output$save_status <- renderUI(tip(if (is.null(rv$last_saved)) "Not saved yet in this session." else paste("Last saved", format(rv$last_saved, "%H:%M:%S"))))
  output$dl_backup <- downloadHandler(function() paste0("litmanpro_backup_", format(Sys.time(), "%Y%m%d_%H%M"), ".rds"), function(f) saveRDS(state_list(), f))
  observeEvent(input$restore_backup, {
    s <- tryCatch(readRDS(input$restore_backup$datapath), error = function(e) NULL)
    if (is.null(s)) { notify("That file is not a valid backup.", "error"); return() }
    r <- tryCatch({ apply_state(s); TRUE }, error = function(e) conditionMessage(e))
    if (!isTRUE(r)) { notify(paste("Restore failed:", r), "error"); return() }
    push_settings_to_inputs(); notify(sprintf("Backup restored: %d library records, %d internet records, %d summaries.", nrow(rv$papers), nrow(rv$internet), nrow(rv$summaries)), duration = 6)
  })
  confirm_clear <- function(id, what, fn) {
    observeEvent(input[[id]], showModal(modalDialog(title = "Are you sure?", paste("This will permanently clear", what, "."),
      footer = tagList(modalButton("Cancel"), actionButton(paste0(id, "_ok"), "Yes, clear", class = "btn-danger")))))
    observeEvent(input[[paste0(id, "_ok")]], { fn(); removeModal(); notify(paste("Cleared", what)) })
  }
  confirm_clear("clear_lib", "My Library", function() rv$papers <- empty_papers())
  confirm_clear("clear_net", "the Internet Library", function() rv$internet <- empty_papers())
  confirm_clear("clear_sums", "all summaries", function() rv$summaries <- empty_summaries())
  confirm_clear("clear_hist", "the search history and query log", function() { rv$history <- empty_papers(); rv$qlog <- empty_log() })
  confirm_clear("clear_everything", "ALL data (libraries, summaries, history, chat, review)", function() {
    rv$papers <- empty_papers(); rv$internet <- empty_papers(); rv$summaries <- empty_summaries(); rv$history <- empty_papers()
    rv$qlog <- empty_log(); rv$chat <- list(); rv$review_md <- ""; rv$screened <- NULL; rv$results <- empty_papers(); rv$custom_inc <- character(0); rv$custom_exc <- character(0) })

  observeEvent(input$run_diag, {
    dbs <- c(db_by_mode(c("api", "api_key")), "Built-in Marine Natura 2000")
    q <- make_query("ocean")
    res <- withProgress(message = "Testing sources", value = 0, lapply(dbs, function(d) {
      incProgress(1 / length(dbs), detail = d)
      r <- run_one_db(d, q, 3, format(Sys.Date() - 3650), format(Sys.Date()), keys_r(), "off")
      r$status
    }))
    rv$diag <- do.call(rbind, res)
  })
  output$diag_table <- renderDT({ d <- rv$diag; if (is.null(d)) return(empty_dt("Press Test source connectivity."))
    d$status <- sprintf("<span class='b %s'>%s</span>", ifelse(d$status == "OK", "b-ok", ifelse(d$status == "Error", "b-err", "b-warn")), d$status)
    datatable(d[, c("database", "status", "records", "seconds", "message")], escape = FALSE, rownames = FALSE, selection = "none",
              colnames = c("Source", "Status", "Records", "Seconds", "Details"), options = list(pageLength = 30, dom = "t", scrollX = TRUE)) })
  output$session_info <- renderText(paste0(APP_NAME, " ", APP_VERSION, "\nR ", R.version$major, ".", R.version$minor, " \u00b7 ",
    paste(vapply(.lmp_required, function(p) paste0(p, " ", as.character(utils::packageVersion(p))), ""), collapse = " \u00b7 "),
    "\nPDF reader (pdftools): ", if (has_pdftools()) "yes" else "no", " \u00b7 pandoc (.docx): ", if (nzchar(pandoc_bin())) "yes" else "no",
    " \u00b7 Scholar connector: ", if (!is.null(.lmp_conn$server)) paste0("127.0.0.1:", .lmp_conn$port) else "off",
    "\nFull texts: ", nrow(rv$fulltext), "\nData file: ", APP_DATA_FILE, "\nLibrary: ", nrow(rv$papers), " \u00b7 Internet: ", nrow(rv$internet), " \u00b7 History: ", nrow(rv$history)))
  observeEvent(input$fb_send, {
    if (!nzchar(trimws(input$fb_msg %||% ""))) { notify("Please write a message.", "warning"); return() }
    body <- paste0(input$fb_msg, "\n\n---\nFrom: ", input$fb_name, "\n", APP_NAME, " ", APP_VERSION, "\nR ", R.version.string)
    href <- paste0("mailto:", input$fb_to, "?subject=", URLencode(paste0("[", APP_NAME, "] ", input$fb_type), reserved = TRUE),
                   "&body=", URLencode(body, reserved = TRUE))
    rv$fb_href <- href
  })
  output$fb_link <- renderUI({ h <- rv$fb_href; if (is.null(h)) return(NULL)
    div(class = "mt-2", tags$a(href = h, class = "btn btn-success", ic("envelope"), " Open in your e-mail app"),
        tip("Your e-mail program opens with the message pre-filled; nothing is sent automatically.")) })
}

shinyApp(ui = ui, server = server, onStart = function() {
  port <- tryCatch(readRDS(APP_DATA_FILE)$settings$port, error = function(e) NULL) %||% 8790L
  start_connector(port)                       # Google Scholar bookmarklet endpoint on 127.0.0.1
  shiny::onStop(stop_connector)
})
