# =============================================================================
# UHMC WQL – Maui water: sources, treatment, distribution, wastewater and
# injection wells. Interactive (browser) map + aggregated source list.
# =============================================================================
# What it does
#   1. Downloads public GIS layers (State of Hawaii GIS Program, County of Maui
#      GIS, UH HIGP well database) for Maui island and caches them as GeoJSON in
#      Datasets/maui_water/gis/. Set refresh_gis <- TRUE to re-download.
#   2. Holds a hand-curated FACT table: every number/treatment detail shown on
#      the map is one row with its source id, PDF page and a locator (table,
#      section, heading). Sources live in the SOURCE table below. Both are
#      written to Datasets/maui_water/ (facts.csv, sources.csv, SOURCES.md).
#   3. Downloads the cited public documents it can reach into
#      Datasets/maui_water/source_documents/ (mauicounty.gov sits behind a
#      Cloudflare check, so DWS Water Quality Reports and the DWS memo are
#      linked online only).
#   4. Builds Plots/maui_water/maui_water_map.html (Leaflet). Hover any
#      feature for treatment / flow details; CLICK it to pin a popup whose
#      links open each source at the cited page (#page=N). A search box
#      (top left) takes an address or GPS coordinates; click & hold (or
#      right-click) anywhere drops a pin. Both report the tax parcel (TMK),
#      aquifer, sewer service area, wellhead protection zone and nearest DWS
#      well, treatment plant and injection-well wastewater plant for that spot.
#
# How to run: open the repository folder as an RStudio project and Source this file
# (RStudio supplies pandoc, so the map is saved as one self-contained HTML).
#
# Caveats (also shown in the map's info panel)
#   * Pipe-level drinking-water distribution networks are not published (DWS
#     critical infrastructure). The DWS fire-hydrant layer is used as the
#     footprint of the distribution network; transmission mains are described
#     from the Water Use & Development Plan (WUDP).
#   * Sewer force mains and recycled-water lines ARE published by the County.
#   * Some drinking-water plant locations are approximate (see each tooltip).
#   * The State wastewater-plant layer gives plant locations; a UIC permit
#     number means the plant disposes of effluent through DOH-permitted
#     injection wells (individual well locations are not public).
#   * Facts were checked on 2026-11-03; re-check flows/permits when updating.
# =============================================================================

# ── 0. Packages ──────────────────────────────────────────────────────────────

required_pkgs <- c("data.table", "jsonlite", "leaflet", "htmlwidgets", "htmltools")
to_install <- required_pkgs[!sapply(required_pkgs, requireNamespace, quietly = TRUE)]
if (length(to_install) > 0)
  install.packages(to_install, repos = "https://cloud.r-project.org")

suppressPackageStartupMessages({
  library(data.table)
  library(jsonlite)
  library(leaflet)
  library(htmlwidgets)
  library(htmltools)
})

# ── 1. Paths & settings ─────────────────────────────────────────────────────

# Project root: run from the repository root (the folder holding Scripts/, Datasets/ and Plots/).
proj_dir <- getwd()

data_dir <- file.path(proj_dir, "Datasets", "maui_water")
gis_dir  <- file.path(data_dir, "gis")
doc_dir  <- file.path(data_dir, "source_documents")
plot_dir <- file.path(proj_dir, "Plots", "maui_water")
for (d in c(data_dir, gis_dir, doc_dir, plot_dir)) dir.create(d, recursive = TRUE, showWarnings = FALSE)

out_html <- file.path(plot_dir, "maui_water_map.html")

refresh_gis        <- FALSE   # TRUE = re-download every GIS layer
download_documents <- TRUE    # fetch cited public PDFs into source_documents/
checked_on         <- "2026-11-03"

maui_bbox <- c(-156.71, 20.55, -155.95, 21.05)   # xmin, ymin, xmax, ymax
# Maui island only: the bbox also clips the north tip of Kahoʻolawe
on_maui <- function(lon, lat)
  !is.na(lon) & lon >= maui_bbox[1] & lon <= maui_bbox[3] &
  lat >= maui_bbox[2] & lat <= maui_bbox[4] & !(lat < 20.62 & lon < -156.50)

ua <- "Mozilla/5.0 (UHMC Water Quality Lab; maui_water_map.R)"

SG  <- "https://geodata.hawaii.gov/arcgis/rest/services"                        # State GIS
MC  <- "https://services3.arcgis.com/fsrDo0QMPlK9CkZD/arcgis/rest/services"     # County of Maui GIS
UHW <- "https://services1.arcgis.com/x4h61KaW16vFs7PM/arcgis/rest/services/Hawaii_Wells_2024_October/FeatureServer/0"


# ── 2. SOURCES ───────────────────────────────────────────────────────────────
# One row per document / dataset. `file` = local copy name in source_documents
# (blank = online only). kind: document | dataset | map | regulation | news

src <- function(id, short, title, publisher, date, url, kind = "document", file = "")
  data.table(id, short, title, publisher, date, url, kind, file)

wqr_url <- function(n, nm) sprintf("https://www.mauicounty.gov/DocumentCenter/View/%s/2025-Water-Quality-Report---%s", n, nm)
wudp    <- function(n) sprintf("https://waterresources.mauicounty.gov/DocumentCenter/View/%s", n)

sources <- rbindlist(list(
  # County of Maui Department of Water Supply (DWS)
  src("dws_memo", "DWS Source Report, Sep 2026",
      "Monthly Source Development Report, August 2026 (memo to Council Chair, 2026-09-10)",
      "County of Maui, Dept. of Water Supply", "2026-09-10",
      "https://www.mauicounty.gov/DocumentCenter/View/164356/2026-09-10-Memo-to-Chair-Water-Source-Report"),
  src("wqr_wailuku",   "DWS WQR Wailuku 2025",    "Water Quality Report, 2025 data – Wailuku (Central/South Maui) System", "County of Maui DWS", "2026-06", wqr_url(162602, "Wailuku")),
  src("wqr_makawao",   "DWS WQR Makawao 2025",    "Water Quality Report, 2025 data – Makawao System",   "County of Maui DWS", "2026-06", wqr_url(162603, "Makawao")),
  src("wqr_lahaina",   "DWS WQR Lahaina 2025",    "Water Quality Report, 2025 data – Lahaina System",   "County of Maui DWS", "2026-06", wqr_url(162604, "Lahaina")),
  src("wqr_upperkula", "DWS WQR Upper Kula 2025", "Water Quality Report, 2025 data – Upper Kula System", "County of Maui DWS", "2026-06", wqr_url(162605, "Upper-Kula")),
  src("wqr_lowerkula", "DWS WQR Lower Kula 2025", "Water Quality Report, 2025 data – Lower Kula System", "County of Maui DWS", "2026-06", wqr_url(162613, "Lower-Kula")),
  src("wqr_hana",      "DWS WQR Hāna 2025",       "Water Quality Report, 2025 data – Hāna System",      "County of Maui DWS", "2026-06", wqr_url(162606, "Hana")),
  src("wqr_keanae",    "DWS WQR Keʻanae 2025",    "Water Quality Report, 2025 data – Keʻanae System",   "County of Maui DWS", "2026-06", wqr_url(162608, "Keanae")),
  src("wqr_nahiku",    "DWS WQR Nāhiku 2025",     "Water Quality Report, 2025 data – Nāhiku System",    "County of Maui DWS", "2026-06", wqr_url(162609, "Nahiku")),
  src("wqr_honokohau", "DWS WQR Honokōhau 2025",  "Water Quality Report, 2025 data – Honokōhau System", "County of Maui DWS", "2026-06", wqr_url(162607, "Honokohau")),
  src("epa_cws", "EPA water system service areas", "Community Water System Service Area Boundaries (US EPA; DWS boundaries 'System Sourced', private ones 'Modeled')",
      "US EPA", checked_on, "https://services.arcgis.com/cJ9YHowT8TU7DUyn/arcgis/rest/services/Water_System_Boundaries/FeatureServer/0", kind = "dataset"),
  src("wqr_index", "DWS Water Quality Report page", "Water Quality Report – 2026 Publication (index of system reports, with system map)",
      "County of Maui DWS", "2026-06", "https://www.mauicounty.gov/247/Water-Quality-Report", kind = "map"),
  # Maui Island Water Use & Development Plan (adopted by Council Feb 2022, CWRM June 2023)
  src("wudp_summary",  "WUDP Summary 2025", "Maui Island Water Use and Development Plan – Summary Document (Feb 2025)", "County of Maui DWS", "2025-02", wudp(722), file = "WUDP_2025_summary.pdf"),
  src("wudp_island",   "WUDP Islandwide",   "Maui Island WUDP – Water Resource Adequacy, Islandwide Strategies & Recommendations", "County of Maui DWS", "2019/2022", wudp(866), file = "WUDP_islandwide.pdf"),
  src("wudp_wailuku",  "WUDP Wailuku ASEA", "Maui Island WUDP – Wailuku Aquifer Sector Area",   "County of Maui DWS", "2019/2022", wudp(846), file = "WUDP_Wailuku_sector.pdf"),
  src("wudp_central",  "WUDP Central ASEA", "Maui Island WUDP – Central Aquifer Sector Area",   "County of Maui DWS", "2019/2022", wudp(868), file = "WUDP_Central_sector.pdf"),
  src("wudp_lahaina",  "WUDP Lahaina ASEA", "Maui Island WUDP – Lahaina Aquifer Sector Area",   "County of Maui DWS", "2019/2022", wudp(860), file = "WUDP_Lahaina_sector.pdf"),
  src("wudp_koolau",   "WUDP Koʻolau ASEA", "Maui Island WUDP – Koʻolau Aquifer Sector Area",   "County of Maui DWS", "2019/2022", wudp(848), file = "WUDP_Koolau_sector.pdf"),
  src("wudp_hana",     "WUDP Hāna ASEA",    "Maui Island WUDP – Hāna Aquifer Sector Area",      "County of Maui DWS", "2019/2022", wudp(859), file = "WUDP_Hana_sector.pdf"),
  # Wastewater
  src("ord_5586", "Ordinance 5586 (wellhead protection)", "County of Maui Ordinance 5586 – Wellhead Protection Overlay Districts",
      "County of Maui", "2023", "https://www.mauicounty.gov/DocumentCenter/View/144638/Ord-5586", kind = "regulation"),
  src("dws_source_protection", "DWS Source Protection page", "Delineated wellhead protection areas for DWS wells (Source Protection)",
      "County of Maui DWS", checked_on, "https://waterresources.mauicounty.gov/35/Source-Protection", kind = "map"),
  src("wwrd_faq", "County WWRD FAQ", "Environmental Management – Wastewater Reclamation Division FAQs (section 'Wastewater Injection Wells')",
      "County of Maui", checked_on, "https://www.mauicounty.gov/FAQ.aspx?TID=83"),
  src("mauinow_2024", "Maui Now 2024-09-25", "Council resolution urges prioritized recycled wastewater use for new housing (WWRD flow & reuse figures)",
      "Maui Now (B. Perry)", "2024-09-25", "https://mauinow.com/2024/09/25/council-resolution-urges-prioritized-recycled-wastewater-use-for-new-housing/", kind = "news"),
  src("epa_lahaina_sob", "EPA Lahaina UIC Statement of Basis", "Statement of Basis, draft UIC permit HI50596001, Lahaina WWRF injection wells",
      "US EPA Region 9", "c. 2010", "https://archive.epa.gov/region09/water/archive/web/pdf/lahaina-stmt-of-basis.pdf", file = "EPA_Lahaina_statement_of_basis.pdf"),
  src("epa_lahaina_app", "EPA Lahaina UIC permit application", "Lahaina WWRF UIC permit application package (incl. DOH UIC permit UM-1357, well data, 2004 status report)",
      "County of Maui / US EPA Region 9", "2004-2005", "https://archive.epa.gov/region09/water/archive/web/pdf/lahainapermitapp.pdf", file = "EPA_Lahaina_permit_application.pdf"),
  src("scotus_2020", "County of Maui v. HWF (2020)", "County of Maui v. Hawaii Wildlife Fund, 590 U.S. ___ (2020), No. 18-260",
      "US Supreme Court", "2020-04-23", "https://www.supremecourt.gov/opinions/19pdf/18-260_jifl.pdf", file = "SCOTUS_18-260_County_of_Maui_v_HWF.pdf"),
  src("doh_npdes_notice", "DOH notice, Lahaina NPDES HI0021848", "Notice of public comment period and public hearing on proposed revised NPDES permit HI 0021848, Lahaina WWRF (hearing 2025-05-21; page since removed)",
      "Hawaii DOH Clean Water Branch", "2025", "https://health.hawaii.gov/cwb/active-public-notices-and-upcoming-public-hearings/notice-of-public-comment-period-and-public-hearing-on-proposed-revised-water-pollution-control-permit-for-lahaina-wastewater-reclamation-facility-npdes-permit-no-hi-0021848"),
  src("doh_final_permits", "DOH final NPDES permits list", "Post-2018 Final Individual NPDES Permits (checked for Lahaina / HI0021848)",
      "Hawaii DOH Clean Water Branch", checked_on, "https://health.hawaii.gov/cwb/final-individual-permits/"),
  src("mauinews_2016", "Maui News 2016-11 (UH SGD study)", "Study: injection wells fouling Maui bays, reefs (reporting UH studies of Kahului Bay and other bays)",
      "The Maui News", "2016-11", "https://www.mauinews.com/news/local-news/2016/11/study-injection-wells-fouling-maui-bays-reefs/", kind = "news"),
  src("amato_2016", "Amato et al. 2016, PLOS ONE", "Amato DW et al. (2016) Impact of submarine groundwater discharge on marine water quality and reef biota of Maui. PLOS ONE 11(11): e0165825",
      "PLOS ONE", "2016", "https://doi.org/10.1371/journal.pone.0165825"),
  # Surface water / diversions
  src("staradv_2026", "Star-Advertiser 2026-07-21", "Judge orders hearing on E. Maui water permit (35.22 mgd permit cut to 31.5 mgd)",
      "Honolulu Star-Advertiser", "2026-07-21", "https://www.staradvertiser.com/2026/07/21/hawaii-news/judge-orders-hearing-on-e-maui-water-permit/", kind = "news"),
  src("dlnr_2026", "DLNR news release NR26-100", "BLNR actions on East Maui water (items D-6 contested case, D-7 water license) 2026-08-14",
      "Hawaii DLNR", "2026-08-14", "https://dlnr.hawaii.gov/blog/2026/08/14/nr26-100/", kind = "news"),
  src("hisc_2024", "HI Supreme Court 2024 (Nā Wai ʻEhā)", "In re Surface Water Use Permit Applications (Nā Wai ʻEhā), SCOT-21-0000581 (2024)",
      "Hawaii Supreme Court", "2024", "https://law.justia.com/cases/hawaii/supreme-court/2024/scot-21-0000581.html"),
  # Regulations
  src("ecfr_141_65", "40 CFR 141.65 (MRDLs)", "Maximum residual disinfectant levels: chlorine 4.0 mg/L as Cl2, chloramines 4.0 mg/L as Cl2",
      "US EPA / eCFR", "current", "https://www.ecfr.gov/current/title-40/chapter-I/subchapter-D/part-141/subpart-G/section-141.65", kind = "regulation"),
  src("ecfr_141_72", "40 CFR 141.72 (SWTR disinfection)", "Disinfection criteria for filtered surface-water systems: residual entering distribution ≥ 0.2 mg/L; detectable in distribution",
      "US EPA / eCFR", "current", "https://www.ecfr.gov/current/title-40/chapter-I/subchapter-D/part-141/subpart-H/section-141.72", kind = "regulation"),
  # GIS datasets
  src("gis_parcels", "State GIS: Maui County Parcels", "Maui County Parcels (ParcelsZoning/MapServer/30) – TMK, tax acres, link to County qPublic record; shown as WMS, queried live",
      "Hawaii Statewide GIS Program / County of Maui RPAD", checked_on, "https://geodata.hawaii.gov/arcgis/rest/services/ParcelsZoning/MapServer/30", kind = "dataset"),
  src("gis_parcels_owner", "County GIS: PARCELINFO (RPAD, weekly)", "Parcel data from the RPAD CAMA database joined to production parcels, updated weekly (owner, site address, acres, assessed/exempt/taxable value, buildings, condo units); queried live for hover, clicks and pins. Same data as the County Tax Parcel Viewer",
      "County of Maui GIS / Real Property Assessment Division", checked_on, "https://services3.arcgis.com/fsrDo0QMPlK9CkZD/arcgis/rest/services/PARCELINFO/FeatureServer/0", kind = "dataset"),
  src("gis_addresses", "County GIS: Site Address Points", "County of Maui Site Address Points (official street addresses, city, ZIP; keyed to parcel by PARCELID = County TMK + unit)",
      "County of Maui GIS", checked_on, "https://services3.arcgis.com/fsrDo0QMPlK9CkZD/arcgis/rest/services/Site_Address_Point/FeatureServer/0", kind = "dataset"),
  src("gis_wwtp", "State GIS: Wastewater Treatment Plants", "Wastewater Treatment Plants (Infrastructure/MapServer/29) – DOH permit, UIC permit no., type, owner",
      "Hawaii Statewide GIS Program / DOH", checked_on, paste0(SG, "/Infrastructure/MapServer/29"), kind = "dataset"),
  src("gis_ditches", "State GIS: Ditches", "Ditches (Infrastructure/MapServer/21) – from Agricultural Water Use & Development Plan 2008, updated 2019",
      "Hawaii Statewide GIS Program / DOA", checked_on, paste0(SG, "/Infrastructure/MapServer/21"), kind = "dataset"),
  src("gis_dams", "State GIS: Regulated Dams", "Regulated Dams (Infrastructure/MapServer/10) – DLNR Dam Safety inventory, Aug 2026 (owner, purpose, storage)",
      "Hawaii Statewide GIS Program / DLNR", checked_on, paste0(SG, "/Infrastructure/MapServer/10"), kind = "dataset"),
  src("gis_cesspools", "State GIS: HCPT Cesspools", "Hawaii Cesspool Prioritization Tool – cesspools (Infrastructure/MapServer/32)",
      "Hawaii Statewide GIS Program / UH WRRC", checked_on, paste0(SG, "/Infrastructure/MapServer/32"), kind = "dataset"),
  src("gis_aquifers", "State GIS: Aquifers (DLNR)", "Aquifer system areas with 2019 sustainable yield and Ground Water Management Area flag (FreshWater/MapServer/3)",
      "Hawaii Statewide GIS Program / CWRM", checked_on, paste0(SG, "/FreshWater/MapServer/3"), kind = "dataset"),
  src("gis_iifs", "State GIS: Interim Instream Flow Standards", "Interim Instream Flow Standards (Mandated) (FreshWater/MapServer/2)",
      "Hawaii Statewide GIS Program / CWRM", checked_on, paste0(SG, "/FreshWater/MapServer/2"), kind = "dataset"),
  src("gis_uic", "State GIS: UIC Line", "Underground Injection Control line (FreshWater/MapServer/20)",
      "Hawaii Statewide GIS Program / DOH", checked_on, paste0(SG, "/FreshWater/MapServer/20"), kind = "dataset"),
  src("gis_streams", "State GIS: Streams (DAR)", "Streams (DAR) (FreshWater/MapServer/1)",
      "Hawaii Statewide GIS Program / DLNR-DAR", checked_on, paste0(SG, "/FreshWater/MapServer/1"), kind = "dataset"),
  src("gis_trails", "State GIS: Nā Ala Hele Trails", "Nā Ala Hele trail and access system, public trails as of Oct 2022 (Terrestrial/MapServer/34)",
      "Hawaii Statewide GIS Program / DLNR-DOFAW", checked_on, paste0(SG, "/Terrestrial/MapServer/34"), kind = "dataset"),
  src("nps_trails", "NPS Public Trails (Haleakalā NP)", "National Park Service public trails, unit HALE",
      "National Park Service", checked_on, "https://mapservices.nps.gov/arcgis/rest/services/NationalDatasets/NPS_Public_Trails/FeatureServer/0", kind = "dataset"),
  src("gis_wwrf", "County GIS: Sewer Treatment Facilities", "Wastewater reclamation facilities (capacity, population served)",
      "County of Maui GIS", checked_on, paste0(MC, "/SewerTreatmentFacilities/FeatureServer/0"), kind = "dataset"),
  src("gis_sewer_areas", "County GIS: Sewer Service Areas", "County of Maui Sewer Service Area", "County of Maui GIS", checked_on,
      paste0(MC, "/WW_Cnty_of_Maui_Sewer_Service_Area/FeatureServer/0"), kind = "dataset"),
  src("gis_forcemains", "County GIS: Sewer Pressurized Mains", "Sewer force mains", "County of Maui GIS", checked_on,
      paste0(MC, "/WW_Sewer_Pressurized_Mains/FeatureServer/0"), kind = "dataset"),
  src("gis_rw_lines", "County GIS: Recycled Water Lines", "Recycled (reclaimed) water distribution lines", "County of Maui GIS", checked_on,
      paste0(MC, "/RW_Lines/FeatureServer/0"), kind = "dataset"),
  src("gis_hydrants", "County GIS: Fire Hydrants (DWS)", "DWS fire hydrants with water-system name and main size – used as the distribution-network footprint",
      "County of Maui GIS", checked_on, paste0(MC, "/Fire_Hydrants/FeatureServer/0"), kind = "dataset"),
  src("gis_whpod", "County GIS: DWS Wellhead Protection Zones", "2023 Maui County Wellhead Protection zones (source well IDs used to flag DWS drinking-water wells)",
      "County of Maui GIS / DWS", checked_on, paste0(MC, "/MDWS_WHPOD/FeatureServer/0"), kind = "dataset"),
  src("gis_service_areas", "County GIS: Water Service Areas (West Maui)", "Water Service Areas West Maui (DWS, Kapalua Water Co., Hawaiʻi Water Service, Launiupoko Water Co.)",
      "County of Maui GIS", checked_on, paste0(MC, "/WaterServiceAreas/FeatureServer/0"), kind = "dataset"),
  src("gis_irrigation", "County GIS: Irrigation Infrastructure", "Irrigation Infrastructure of Maui County (Kamole Weir point)", "County of Maui GIS", checked_on,
      paste0(MC, "/Irrigation_Infrastructure_of_Maui_County/FeatureServer/2"), kind = "dataset"),
  src("gis_wells", "UH HIGP well database (Oct 2024)", "Hawaii wells from UH Hawaiʻi Groundwater & Geothermal Resources Center well database (CWRM well IDs, records)",
      "UH SOEST / HIGP (feature service by UH)", "2024-10", UHW, kind = "dataset"),
  # Existing maps found (catalog; shown in SOURCES.md)
  src("map_ww_viewer", "County Wastewater Infrastructure viewer", "County of Maui Wastewater Infrastructure (Public Viewer Version) – ArcGIS web map",
      "County of Maui GIS", checked_on, "https://www.arcgis.com/home/item.html?id=12aad50a26194592b000896487419acd", kind = "map"),
  src("map_wudp_districts", "WUDP Fig. 10 DWS districts", "WUDP Summary Fig. 10 – MDWS water system districts (p.18) and Fig. 11 – ground & surface water transfers (p.19)",
      "County of Maui DWS", "2025-02", paste0(wudp(722), "#page=18"), kind = "map"),
  src("map_wudp_central", "WUDP Fig. 14-18 Central System", "WUDP Wailuku ASEA Fig. 14-18 – MDWS Central System map (p.52)",
      "County of Maui DWS", "2019/2022", paste0(wudp(846), "#page=52"), kind = "map"),
  src("map_epa_lahaina_wells", "Lahaina injection well location plan", "Injection well location plan and ¼-mile area of review (EPA permit application pp.8–9)",
      "US EPA Region 9", "2004", "https://archive.epa.gov/region09/water/archive/web/pdf/lahainapermitapp.pdf#page=9", kind = "map")
))


# ── 3. FACTS ─────────────────────────────────────────────────────────────────
# fact(feature id, topic, text, source id, PDF page, locator within source)

fact <- function(fid, topic, text, s, page = NA_integer_, where = "")
  data.table(fid, topic, text, src_id = s, page = as.integer(page), where)

resid_chlorine <- function(fid, surface = TRUE) rbind(
  if (surface) fact(fid, "Residual rule", "Filtered surface water: ≥ 0.2 mg/L disinfectant entering distribution; detectable residual throughout the system.",
                    "ecfr_141_72", NA, "§141.72(b)(2)–(3)"),
  fact(fid, "Residual cap", "Maximum residual disinfectant level 4.0 mg/L as Cl₂ (annual average).", "ecfr_141_65", NA, "§141.65(a)"))

facts <- rbindlist(list(
  # ---- DWS drinking-water treatment plants ----------------------------------
  fact("iao_wtf", "Source", "Wailuku River surface water via the ʻĪao–Waikapū Ditch intake.", "wqr_wailuku", 10, "'How Your Water Is Treated – Iao Treatment Plant'"),
  fact("iao_wtf", "Treatment", "Membrane filtration (removes particles > 0.04 µm) → chlorine → clearwell contact tank.", "wqr_wailuku", 10, "'How Your Water Is Treated'"),
  fact("iao_wtf", "Disinfectant", "Free chlorine (hypochlorite); disinfection repeated at key points in distribution to hold a residual.", "wqr_wailuku", 10, "'How Your Water Is Treated'"),
  resid_chlorine("iao_wtf"),
  fact("iao_wtf", "Share of supply", "8% of Wailuku-system water came from streams (this plant) in 2025; 92% from groundwater.", "wqr_wailuku", 5, "'Wailuku System Water Sources'"),
  fact("iao_wtf", "Capacity", "Second plant (+1.5 mgd) online Nov 2018 mauka of the original open-air plant.", "wudp_wailuku", 53, "MDWS Central System description"),

  fact("kamole_wtf", "Source", "Wailoa Ditch (East Maui Irrigation System) – East Maui streams.", "wqr_makawao", 18, "source table 'Source Name / Origin / Treatment'"),
  fact("kamole_wtf", "Treatment", "Aluminum chlorohydrate coagulation → flocculation/settling → microfiltration (> 0.04 µm) → hypochlorite → soda ash (corrosion control).", "wqr_makawao", 10, "'How Your Water Is Treated – Kamole Weir'"),
  fact("kamole_wtf", "Disinfectant", "Free chlorine (hypochlorite).", "wqr_makawao", 10, "'How Your Water Is Treated'"),
  resid_chlorine("kamole_wtf"),
  fact("kamole_wtf", "Role", "Largest surface-water treatment plant on Maui; no raw-water storage at the plant.", "wudp_central", 48, "MDWS Upcountry System"),
  fact("kamole_wtf", "Production", "2014 average 1.85 mgd; > 6 mgd would need plant expansion and storage.", "wudp_central", 49, "Table 15-7; expansion limit p.125"),

  fact("piiholo_wtf", "Source", "Seven stream intakes in the Waikamoi Forest → Piʻiholo Reservoir.", "wqr_lowerkula", 10, "'How Your Water Is Treated – Piiholo'"),
  fact("piiholo_wtf", "Treatment", "Aluminum chlorohydrate + C-309 polymer → direct filtration (mixed-media rapid sand) → granular activated carbon → hypochlorite → soda ash.", "wqr_lowerkula", 10, "'How Your Water Is Treated'"),
  fact("piiholo_wtf", "Disinfectant", "Free chlorine (hypochlorite).", "wqr_lowerkula", 10, "'How Your Water Is Treated'"),
  resid_chlorine("piiholo_wtf"),
  fact("piiholo_wtf", "DBP control", "GAC and air stripping added in 2015 to cut disinfection by-products.", "wudp_central", 49, "MDWS Makawao/Upcountry System"),
  fact("piiholo_wtf", "Production", "2014 average 2.86 mgd.", "wudp_central", 49, "Table 15-7"),

  fact("olinda_wtf", "Source", "Haipuaʻena intake (Waikamoi); raw water stored in 30 MG Waikamoi and 100 MG Kahakapao reservoirs.", "wudp_central", 49, "MDWS Upper Kula System"),
  fact("olinda_wtf", "Treatment", "Aluminum chlorohydrate → sedimentation → membrane filtration (> 0.04 µm) → chloramines → lime (corrosion control) → clearwell.", "wqr_upperkula", 10, "'How Your Water Is Treated'"),
  fact("olinda_wtf", "Disinfectant", "Chloramines – anhydrous ammonia blended with chlorine.", "wudp_central", 49, "MDWS Upper Kula System"),
  resid_chlorine("olinda_wtf"),
  fact("olinda_wtf", "Policy", "Council-adopted WUDP strategy: explore replacing chloramines in Upper Kula (fish toxicity, nitrate concerns).", "wudp_island", 92, "Strategy c."),
  fact("olinda_wtf", "Production", "2014 average 0.92 mgd.", "wudp_central", 49, "Table 15-7"),

  fact("mahinahina_wtf", "Source", "Honolua/Honokōhau Ditch (Honokōhau, Honolua, Kahana streams); DWS has historically received ~1.42 MGD from the ditch (owned by MLP, run by HWS).", "dws_memo", 6, "West Maui – 'Honokohau Ditch'"),
  fact("mahinahina_wtf", "Treatment", "Coagulant (8809) → sedimentation → direct filtration (mixed-media rapid sand) → UV → chlorine → clearwell.", "wqr_lahaina", 11, "'How Your Water Is Treated – Mahinahina'"),
  fact("mahinahina_wtf", "Disinfectant", "UV, then free chlorine (UV lowers DBP formation).", "wqr_lahaina", 11, "'How Your Water Is Treated'"),
  resid_chlorine("mahinahina_wtf"),
  fact("mahinahina_wtf", "Capacity", "Reliable capacity of the two West Maui plants together: 2.22 MGD.", "dws_memo", 6, "West Maui section"),

  fact("lahaina_wtf", "Source", "Kanahā Stream surface water; 4 basal wells kept as blended backup (high chloride).", "wudp_lahaina", 45, "Lahaina Subsystem"),
  fact("lahaina_wtf", "Treatment", "Aluminum chlorohydrate → sedimentation → membrane filtration (> 0.04 µm) → chlorine → clearwell.", "wqr_lahaina", 10, "'How Your Water Is Treated – Lahaina'"),
  fact("lahaina_wtf", "Disinfectant", "Free chlorine.", "wqr_lahaina", 10, "'How Your Water Is Treated'"),
  resid_chlorine("lahaina_wtf"),
  fact("lahaina_wtf", "History", "Built 1997 (microfiltration); 2014 average 1.76 mgd.", "wudp_lahaina", 45, "Lahaina Subsystem / Table 19-17"),

  # ---- DWS system summaries ----------------------------------------------------
  fact("sys_central", "Supply vs demand", "Reliable supply 27.30 MGD; average demand 23.4 MGD; peak 26.27 MGD (Aug 2026).", "dws_memo", 10, "'Central and South Maui'"),
  fact("sys_central", "Sources", "12 wells + 1 tunnel (ʻĪao aquifer), 5 wells (Waiheʻe), 3 wells (Kahului) + ʻĪao plant; 92% groundwater in 2025.", "wqr_wailuku", 5, "'Wailuku System Water Sources'"),
  fact("sys_central", "Treatment", "All wells chlorinated before their control tanks; re-chlorination in distribution. No chloramines in this system.", "wqr_wailuku", 18, "source table; chloramine note p.9"),
  fact("sys_central", "DBPs", "TTHM highest LRAA 46 ppb (MCL 80); HAA5 12 ppb (MCL 60).", "wqr_wailuku", 18, "'System Monitoring (Disinfection By-Products)'"),
  fact("sys_central", "Transmission", "18-in and 36-in gravity lines carry ~12 mgd from Wailuku-sector wells to Kīhei–Mākena.", "wudp_wailuku", 53, "MDWS Central System"),
  fact("sys_central", "Aquifer use", "ʻĪao pumpage 17.3 mgd vs sustainable yield 20 mgd (2014).", "wudp_wailuku", 56, "Table 14-17"),
  resid_chlorine("sys_central"),

  fact("sys_upcountry", "Supply vs demand", "Reliable supply 9.71 MGD; average demand 7.61 MGD; peak 9.75 MGD (Aug 2026). 4 wells; Hāmākuapoko 1 & 2 pumped in shortages.", "dws_memo", 7, "Upcountry section"),
  fact("sys_upcountry", "Source mix 2025", "Makawao 78% streams / 22% wells.", "wqr_makawao", 5, "'Water Sources'"),
  fact("sys_upcountry", "Source mix 2025", "Upper Kula 64% streams / 36% wells.", "wqr_upperkula", 5, "'Water Sources'"),
  fact("sys_upcountry", "Source mix 2025", "Lower Kula 68% streams / 32% wells.", "wqr_lowerkula", 5, "'Water Sources'"),
  fact("sys_upcountry", "Disinfectants", "Upper Kula: chloramines (Olinda plant). Makawao & Lower Kula: free chlorine. Wells (Pookela, Haʻikū, Kaupakalua, Hāmākuapoko): chlorination.", "wqr_makawao", 18, "source tables (also Upper Kula p.18)"),
  resid_chlorine("sys_upcountry"),

  fact("sys_west", "Supply vs demand", "Reliable supply 4.26 MGD; average demand 3.95 MGD and peak 4.90 MGD post-fire (5.63 MGD pre-fire).", "dws_memo", 4, "West Maui section"),
  fact("sys_west", "Wells", "8 County wells, reliable capacity 2.67 MGD; Kahana well under construction.", "dws_memo", 4, "West Maui section"),
  fact("sys_west", "Source mix 2025", "49% streams / 51% groundwater; 9 wells and 2 treatment plants.", "wqr_lahaina", 5, "'Lahaina System Water Sources'"),
  fact("sys_west", "Well treatment", "Honokahua and Nāpili wells chlorinated; Nāpili wells also GAC-filtered.", "wqr_lahaina", 11, "'How Your Water Is Treated'"),
  fact("sys_west", "Private purveyors", "Kapalua Water Co., Hawaiʻi Water Service (Kāʻanapali), Launiupoko Water Co. deliver ~38% of West Maui potable flow.", "wudp_summary", 17, "Section 4.0"),
  resid_chlorine("sys_west"),

  fact("sys_east", "Hāna", "100% groundwater from Wākiu and Hāmoa wells (2025); chlorinated.", "wqr_hana", 5, "'Hana System Water Sources'; source table p.18"),
  fact("sys_east", "Hāna treatment", "Chlorinated at the storage tanks of the Hāmoa and Wākiu well fields.", "wudp_hana", 47, "PWS 217 Hāna Subsystem"),
  fact("sys_east", "Nāhiku", "'Nāhiku Tunnel' groundwater, chlorinated; MOU allows DWS up to 20,000 gpd.", "wqr_nahiku", 18, "source table; MOU in WUDP Hāna p.47"),
  fact("sys_east", "Keʻanae", "Keʻanae wells, chlorinated.", "wqr_keanae", 18, "source table"),
  resid_chlorine("sys_east", surface = FALSE),

  # ---- County wastewater reclamation facilities ----------------------------------
  fact("wwrf_kahului", "Capacity", "Design 7.9 MGD; population served 58,967.", "gis_wwrf", NA, "attributes CAPACITY, POPULATIONSERVED"),
  fact("wwrf_kahului", "Flow", "Average plant flow 5.54 mgd – the County's largest plant.", "mauinow_2024", NA, "Central Maui figures"),
  fact("wwrf_kahului", "Process", "County plants use an aerobic biological process, nutrient removal and filtration.", "wwrd_faq", NA, "'Wastewater Injection Wells'"),
  fact("wwrf_kahului", "Effluent grade", "R-2 – no ultraviolet treatment, so lower grade than R-1.", "mauinow_2024", NA, "Central Maui"),
  fact("wwrf_kahului", "Disposal", "8 County injection wells at Kahului.", "wwrd_faq", NA, "'Wastewater Injection Wells' – 18 wells: 8 Kahului, 4 Lahaina, 3 Kīhei, 3 Kaunakakai"),
  fact("wwrf_kahului", "Reuse", "2014: 4.7 mgd R-2 produced, 0.25 mgd used (5.3%).", "wudp_wailuku", 63, "Table 14-20"),
  fact("wwrf_kahului", "Plans", "R-1 upgrade: $1.8M design FY2028, $18M construction FY2030.", "mauinow_2024", NA, "Central Maui"),
  fact("wwrf_kahului", "Ocean signal", "UH studies: beach groundwater near the plant up to 75% treated wastewater; high nutrients in Kahului Bay.", "mauinews_2016", NA, "news summary; see Amato et al. 2016"),

  fact("wwrf_kihei", "Capacity", "Design 8.0 MGD; population served 48,805.", "gis_wwrf", NA, "attributes CAPACITY, POPULATIONSERVED"),
  fact("wwrf_kihei", "Flow & reuse", "South Maui plant flow 3.93 mgd; R-1 reused 2.46 mgd (62.6%); 1.47 mgd available.", "mauinow_2024", NA, "WWRD table"),
  fact("wwrf_kihei", "Process", "County plants use an aerobic biological process, nutrient removal and filtration.", "wwrd_faq", NA, "'Wastewater Injection Wells'"),
  fact("wwrf_kihei", "Effluent grade", "R-1 recycled water; UV upgrade budgeted ($0.4M design FY2025, $4M construction FY2027).", "mauinow_2024", NA, "Kīhei"),
  fact("wwrf_kihei", "Disposal", "3 County injection wells at Kīhei for effluent not reused.", "wwrd_faq", NA, "'Wastewater Injection Wells'"),
  fact("wwrf_kihei", "R-1 users", "R-1 to 24 commercial properties: irrigation, cooling, fire control, dust control, cattle water.", "wudp_wailuku", 63, "Kīhei WWRF"),

  fact("wwrf_lahaina", "Capacity", "Design 9.0 MGD (both 1975 and 1985 trains); population served 52,204 (pre-fire GIS attribute).", "gis_wwrf", NA, "attributes CAPACITY, POPULATIONSERVED"),
  fact("wwrf_lahaina", "Treatment", "Secondary activated sludge (no primary sedimentation) → sand filtration → UV disinfection to R-1.", "epa_lahaina_app", 91, "2004 UIC status report; also EPA Statement of Basis p.3"),
  fact("wwrf_lahaina", "Chlorine", "Chlorine is added to keep injection wells from biofouling, not to disinfect; EPA asked for the lowest possible residual.", "epa_lahaina_sob", 7, "Disinfection section"),
  fact("wwrf_lahaina", "Injection wells", "4 gravity-fed Class V wells, 180–255 ft deep, ~1,500–1,900 ft from the shoreline (DOH UIC permit UM-1357).", "epa_lahaina_sob", 3, "pp.3–4 facility description"),
  fact("wwrf_lahaina", "Flow & reuse", "West Maui plant flow 3.41 mgd; R-1 reused 1.72 mgd (50.4%); avg 3.16 mgd to injection wells.", "mauinow_2024", NA, "WWRD table; Council draft resolution"),
  fact("wwrf_lahaina", "Law", "Supreme Court: a permit is needed when injection is the 'functional equivalent of a direct discharge' to the ocean.", "scotus_2020", 1, "Syllabus"),
  fact("wwrf_lahaina", "NPDES permit", "DOH proposed revised NPDES permit HI 0021848; hearing 2025-05-21.", "doh_npdes_notice", NA, "public notice"),
  fact("wwrf_lahaina", "Permit status", paste0("Not listed among DOH final individual NPDES permits when checked ", checked_on, "."), "doh_final_permits", NA, "permit list"),

  # ---- Ditch systems ---------------------------------------------------------------
  fact("ditch_EMI", "Permit 2026", "BLNR revocable permit allowed 35.22 mgd for 2026; court cut it to 31.5 mgd pending a contested-case hearing.", "staradv_2026", NA, "article"),
  fact("ditch_EMI", "Lease", "2026-08-14: BLNR rejected item D-7 (water-license auction / direct County license); contested case to proceed.", "dlnr_2026", NA, "items D-6, D-7"),
  fact("ditch_EMI", "Drinking water", "Wailoa Ditch feeds the Kamole Weir plant (Upcountry).", "wudp_central", 48, "MDWS Upcountry System"),
  fact("ditch_NWE", "Nā Wai ʻEhā", "2024: Hawaiʻi Supreme Court vacated CWRM's 2021 instream-flow standards for Nā Wai ʻEhā and remanded.", "hisc_2024", NA, "Disposition"),
  fact("ditch_NWE", "Drinking water", "ʻĪao–Waikapū Ditch feeds the ʻĪao plant.", "wqr_wailuku", 10, "'How Your Water Is Treated'"),
  fact("ditch_HON", "Drinking water", "DWS has historically received ~1.42 MGD from Honokōhau Ditch for the Māhinahina plant.", "dws_memo", 6, "'Honokohau Ditch'"),

  # ---- West Maui private purveyors (service areas) ---------------------------------
  fact("pws_HI0000204", "Supply", "PWS 204: ground water; ~450,000 gpd; 4,200 people (2013 DOH survey).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000205", "Supply", "PWS 205 Kāʻanapali: ground water; ~2,800,000 gpd; ~8,000 resident-equivalents (2013).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000251", "Supply", "PWS 251 Mahanalua Nui: ground water; ~100,000 gpd; 587 people (2013).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000214", "2013 survey", "PWS 214 Lahaina: 54% surface / 46% ground; ~5.5 mgd; 18,122 people (2013).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000209", "Supply", "PWS 209 Olowalu (Olowalu ʻElua Associates): ground water; ~52,000 gpd; 100 people (2013).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000218", "Supply", "DWS buys this water from the Kapalua Water System (a 'consecutive system'); Kapalua tests the source wells, DWS tests distribution.", "wqr_honokohau", 18, "source table note"),
  fact("pws_HI0000218", "Size", "42 people, ~13,000 gpd (2013).", "wudp_lahaina", 40, "Table 19-12"),
  fact("pws_HI0000252", "Treatment", "Hypochlorite dosed to hold ~0.75 ppm residual chlorine; one Haʻikū-aquifer well.", "wudp_koolau", 62, "PWS 252"),

  # ---- Context facts for layers ---------------------------------------------------
  fact("whpa_B", "Zone B", "Water here reaches the DWS well(s) in 2 years or less (modelled travel time).", "wqr_wailuku", 14, "wellhead protection section and map"),
  fact("whpa_C", "Zone C", "Water here reaches the DWS well(s) within 10 years (modelled travel time).", "wqr_wailuku", 14, "wellhead protection section and map"),
  fact("whpa_B", "Zone A", "Zone A is the immediate vicinity of the well, mostly DWS-owned or under DWS easement (not mapped).", "wqr_wailuku", 14, "wellhead protection section"),
  fact("whpa_C", "Zone A", "Zone A is the immediate vicinity of the well, mostly DWS-owned or under DWS easement (not mapped).", "wqr_wailuku", 14, "wellhead protection section"),
  fact("whpa_B", "Rules", "Wellhead Protection Overlay District: some land uses are restricted or need best management practices.", "ord_5586", NA, "Ordinance 5586"),
  fact("whpa_C", "Rules", "Wellhead Protection Overlay District: some land uses are restricted or need best management practices.", "ord_5586", NA, "Ordinance 5586"),
  fact("uic_line", "Meaning", "DOH UIC line: wastewater injection wells are permitted only seaward of the line, over aquifers not used for drinking water.", "epa_lahaina_app", 18, "'located below the UIC line designated by DOH'"),
  fact("countywide", "DWS countywide", "Reliable supply 43.21 MGD; average demand 36.31 MGD; peak 42.43 MGD (Aug 2026; includes Molokaʻi).", "dws_memo", 2, "'Countywide efforts'"),
  fact("countywide", "DWS network", "750 miles of water lines, 145 tanks (295 MG), 6 surface-water plants, 35 groundwater sources (FY2014).", "wudp_summary", 16, "Section 4.0"),
  fact("countywide", "Private example", "West Kuiaha Meadows (private, Haʻikū) maintains ~0.75 ppm chlorine residual.", "wudp_koolau", 62, "PWS 252"),
  fact("countywide", "Groundwater", "Sector sustainable yields and 2014 pumpage: Wailuku 36 / 20.8, Lahaina 34 / 6.2, Central 26 / 62.7 (sugar era), Koʻolau 175 / 0.9, Hāna 122 / 0.6 mgd.", "wudp_island", 49, "Table 11-1"),
  fact("countywide", "Reuse", "Recycled water capacity 26.3 mgd; 8.2 mgd produced as R-1/R-2 (WUDP baseline).", "wudp_island", 57, "Table 11-4")
))

# Facts that apply to every DWS well in a given system (keyed "wellsys_<system>")
well_sys_facts <- rbindlist(list(
  fact("wellsys_Wailuku (Central/South)", "Treatment", "Chlorinated per EPA & DOH standards before the control tank; re-chlorinated in distribution.", "wqr_wailuku", 10, "'How Your Water Is Treated'"),
  fact("wellsys_Upcountry", "Treatment", "Chlorinated per EPA & DOH standards before the control tank.", "wqr_makawao", 10, "Pookela wells; Haʻikū/Kaupakalua/Hāmākuapoko in source table p.18"),
  fact("wellsys_Lahaina (West Maui)", "Treatment", "Chlorinated; Nāpili wells also GAC-filtered.", "wqr_lahaina", 11, "'How Your Water Is Treated'"),
  fact("wellsys_Hāna", "Treatment", "Chlorinated at the well-field storage tanks.", "wudp_hana", 47, "PWS 217"),
  fact("wellsys_Keʻanae / Nāhiku", "Treatment", "Chlorinated.", "wqr_keanae", 18, "source table")
))
facts <- rbind(facts, well_sys_facts)

# Aquifer system → DWS system (for DWS wells found inside each aquifer polygon)
aquifer_to_system <- c(IAO = "Wailuku (Central/South)", WAIHEE = "Wailuku (Central/South)",
                       WAIKAPU = "Wailuku (Central/South)", KAHULUI = "Wailuku (Central/South)",
                       MAKAWAO = "Upcountry", PAIA = "Upcountry", HAIKU = "Upcountry",
                       HONOLUA = "Lahaina (West Maui)", HONOKOWAI = "Lahaina (West Maui)",
                       LAUNIUPOKO = "Lahaina (West Maui)", HONOKOHAU = "Lahaina (West Maui)",
                       KAWAIPAPA = "Hāna", KEANAE = "Keʻanae / Nāhiku", KUHIWA = "Keʻanae / Nāhiku")


# ── 4. Download cited public documents ───────────────────────────────────────

if (download_documents) {
  for (i in which(nzchar(sources$file))) {
    dest <- file.path(doc_dir, sources$file[i])
    if (file.exists(dest)) next
    ok <- tryCatch({
      download.file(sub("#.*$", "", sources$url[i]), dest, mode = "wb", quiet = TRUE,
                    headers = c("User-Agent" = ua))
      identical(readBin(dest, "raw", 4), charToRaw("%PDF"))
    }, error = function(e) FALSE)
    if (!ok) { unlink(dest); message("Could not download ", sources$id[i], " (", sources$url[i], ")") }
  }
}
sources[, local := nzchar(file) & file.exists(file.path(doc_dir, file))]


# ── 5. GIS download helpers ──────────────────────────────────────────────────

build_url <- function(base, q)
  paste0(base, "?", paste(names(q), vapply(q, function(v) URLencode(as.character(v), reserved = TRUE), ""),
                          sep = "=", collapse = "&"))

# Query an ArcGIS REST layer (paged by object id), cache as GeoJSON, return list
arcgis_layer <- function(name, url, where = "1=1", fields = "*", bbox = maui_bbox, simplify = NULL) {
  f <- file.path(gis_dir, paste0(name, ".geojson"))
  if (file.exists(f) && !refresh_gis) return(fromJSON(f, simplifyVector = FALSE))
  message("Downloading ", name, " ...")
  q <- list(where = where, returnIdsOnly = "true", f = "json")
  if (!is.null(bbox)) q <- c(q, list(geometry = paste(bbox, collapse = ","), geometryType = "esriGeometryEnvelope",
                                     inSR = "4326", spatialRel = "esriSpatialRelIntersects"))
  ids <- fromJSON(build_url(paste0(url, "/query"), q))$objectIds
  feats <- list()
  for (chunk in split(ids, ceiling(seq_along(ids) / 200))) {
    q2 <- list(objectIds = paste(chunk, collapse = ","), outFields = fields, outSR = "4326", f = "geojson")
    if (!is.null(simplify)) q2$maxAllowableOffset <- simplify
    feats <- c(feats, fromJSON(build_url(paste0(url, "/query"), q2), simplifyVector = FALSE)$features)
  }
  out <- list(type = "FeatureCollection", source_url = url, retrieved = as.character(Sys.Date()), features = feats)
  writeLines(toJSON(out, auto_unbox = TRUE, null = "null", na = "null", digits = NA), f)
  out
}

# Attribute table of a GeoJSON list
props <- function(g) rbindlist(lapply(g$features, function(ft)
  lapply(ft$properties, function(v) if (is.null(v)) NA else v)), fill = TRUE)

# Geometry → lng/lat vectors, NA between parts/rings (leaflet multi-geometry)
geom_xy <- function(geom) {
  if (is.null(geom)) return(list(lng = NA_real_, lat = NA_real_))
  cc <- geom$coordinates
  rings <- switch(geom$type,
                  Point = list(list(cc)), MultiPoint = list(cc), LineString = list(cc),
                  MultiLineString = cc, Polygon = cc, MultiPolygon = unlist(cc, recursive = FALSE))
  lng <- unlist(lapply(rings, function(r) c(vapply(r, function(p) as.numeric(p[[1]]), 0), NA)))
  lat <- unlist(lapply(rings, function(r) c(vapply(r, function(p) as.numeric(p[[2]]), 0), NA)))
  list(lng = head(lng, -1), lat = head(lat, -1))
}
join_xy <- function(xys) list(lng = head(unlist(lapply(xys, function(p) c(p$lng, NA))), -1),
                              lat = head(unlist(lapply(xys, function(p) c(p$lat, NA))), -1))
centroid <- function(xy) c(lng = mean(xy$lng, na.rm = TRUE), lat = mean(xy$lat, na.rm = TRUE))

# Even-odd point-in-polygon over all rings (handles holes and multipart)
pip <- function(x, y, plng, plat) {
  brk <- c(0, which(is.na(plng)), length(plng) + 1)
  inside <- logical(length(x))
  for (k in seq_len(length(brk) - 1)) {
    idx <- (brk[k] + 1):(brk[k + 1] - 1)
    px <- plng[idx]; py <- plat[idx]; n <- length(px)
    if (n < 3) next
    j <- c(n, seq_len(n - 1))
    for (i in seq_len(n)) {
      cross <- ((py[i] > y) != (py[j[i]] > y)) &
        (x < (px[j[i]] - px[i]) * (y - py[i]) / (py[j[i]] - py[i]) + px[i])
      inside <- xor(inside, cross)
    }
  }
  inside
}


# ── 6. Download / load GIS layers ───────────────────────────────────────────

g_wwtp      <- arcgis_layer("state_wwtp", paste0(SG, "/Infrastructure/MapServer/29"))
g_ditches   <- arcgis_layer("state_ditches", paste0(SG, "/Infrastructure/MapServer/21"), where = "island='Maui'", simplify = 0.0001)
g_dams      <- arcgis_layer("state_regulated_dams", paste0(SG, "/Infrastructure/MapServer/10"),
                            fields = "dam_name,owner_name,owner_type,purposes,normal_storage,year_completed,dam_type,dam_height")
g_cesspools <- arcgis_layer("state_cesspools", paste0(SG, "/Infrastructure/MapServer/32"),
                            fields = "dist2_coast_m,dist2_munwells_m,dep_to_water_m,rainfall_in")
g_aquifers  <- arcgis_layer("state_aquifers", paste0(SG, "/FreshWater/MapServer/3"), where = "island='Maui'", simplify = 0.0003)
g_iifs      <- arcgis_layer("state_iifs", paste0(SG, "/FreshWater/MapServer/2"), where = "island='Maui'")
g_uic       <- arcgis_layer("state_uic_line", paste0(SG, "/FreshWater/MapServer/20"), simplify = 0.0002)
g_streams   <- arcgis_layer("state_streams_dar", paste0(SG, "/FreshWater/MapServer/1"), simplify = 0.0002)
g_trails    <- arcgis_layer("state_na_ala_hele_trails", paste0(SG, "/Terrestrial/MapServer/34"), where = "island='Maui'",
                            fields = "trailname,length_mi,elev_range,standard,climate,features,amenities,use_rest,hazards,st_access,district",
                            simplify = 0.00005)
g_nps_trails <- arcgis_layer("nps_haleakala_trails", sources[id == "nps_trails", url], where = "UNITCODE='HALE'",
                             fields = "TRLNAME,TRLUSE,TRLSURFACE,TRLCLASS,TRLSTATUS,OPENTOPUBLIC,PUBLICDISPLAY,SEASONAL,SEASDESC",
                             simplify = 0.00005)
g_wwrf      <- arcgis_layer("county_wwrf", paste0(MC, "/SewerTreatmentFacilities/FeatureServer/0"))
g_sewer_sa  <- arcgis_layer("county_sewer_service_areas", paste0(MC, "/WW_Cnty_of_Maui_Sewer_Service_Area/FeatureServer/0"), simplify = 0.0002)
g_forcemain <- arcgis_layer("county_sewer_force_mains", paste0(MC, "/WW_Sewer_Pressurized_Mains/FeatureServer/0"),
                            fields = "FACILITYID,WWPS,DIAMETER,MATERIAL,INSTALLDATE,ACTIVEFLAG")
g_rwlines   <- arcgis_layer("county_recycled_water_lines", paste0(MC, "/RW_Lines/FeatureServer/0"),
                            fields = "FACILITYID,WATERTYPE,DIAMETER,MATERIAL,INSTALLDATE,PlanName")
g_hydrants  <- arcgis_layer("county_dws_hydrants", paste0(MC, "/Fire_Hydrants/FeatureServer/0"), fields = "System,MainPipeSi")
g_whpod     <- arcgis_layer("county_dws_wellhead_zones", paste0(MC, "/MDWS_WHPOD/FeatureServer/0"), simplify = 0.0002)
g_pws       <- arcgis_layer("epa_water_system_service_areas",
                            "https://services.arcgis.com/cJ9YHowT8TU7DUyn/arcgis/rest/services/Water_System_Boundaries/FeatureServer/0",
                            fields = "PWSID,PWS_Name,Population_Served_Count,Service_Connections_Count,Symbology_Field,Service_Area_Type",
                            simplify = 0.0002)
g_kamole    <- arcgis_layer("county_kamole_weir", paste0(MC, "/Irrigation_Infrastructure_of_Maui_County/FeatureServer/2"))
g_wells     <- arcgis_layer("uh_higp_wells", UHW, where = "Island='Maui'")


# ── 7. Prepare layers ────────────────────────────────────────────────────────

if_else_chr <- function(test, yes, no) ifelse(test, yes, no)

# Aquifers (+ sector-level 2014 pumpage from WUDP Table 11-1)
aq <- props(g_aquifers)
aq_xy <- lapply(g_aquifers$features, function(f) geom_xy(f$geometry))
sector_pump <- c(WAILUKU = 20.761, LAHAINA = 6.207, CENTRAL = 62.724, KOOLAU = 0.916, HANA = 0.606, KAHIKINUI = 0)

# Wells: flag DWS drinking-water sources (IDs listed in DWS wellhead-protection zones)
wells <- props(g_wells)
wells <- wells[on_maui(Longitude, Latitude)]
wh <- props(g_whpod)
dws_ids <- unique(na.omit(unlist(wh[, grep("^SOURCE_", names(wh)), with = FALSE])))
wells[, dws := Well_ID %chin% dws_ids]
wells[, aquifer := NA_character_]
wells[, sector := NA_character_]
for (k in seq_len(nrow(aq))) {
  inside <- pip(wells$Longitude, wells$Latitude, aq_xy[[k]]$lng, aq_xy[[k]]$lat)
  wells[inside, `:=`(aquifer = aq$system[k], sector = aq$sector[k])]
}
wells[, sy := aq$sy2019_mgd[match(aquifer, aq$system)]]
wells[, dws_system := fifelse(dws, aquifer_to_system[aquifer], NA_character_)]

# Wastewater plants (State inventory) on Maui island
wwtp <- props(g_wwtp)[on_maui(long_dd, lat_dd)]
wwtp[, injection := !is.na(uic_num) & nzchar(trimws(uic_num)) & uic_num != "NULL"]

# County WWRFs → points at polygon centroids
wwrf <- props(g_wwrf)
wwrf_xy <- t(sapply(g_wwrf$features, function(f) centroid(geom_xy(f$geometry))))
wwrf[, `:=`(lng = wwrf_xy[, "lng"], lat = wwrf_xy[, "lat"])]
wwrf <- wwrf[on_maui(lng, lat)]

# Plant locations
dams <- props(g_dams)
dam_xy <- t(sapply(g_dams$features, function(f) unlist(geom_xy(f$geometry))[c(1, 2)]))
dams[, `:=`(lng = dam_xy[, 1], lat = dam_xy[, 2])]
dam_at <- function(nm) unname(unlist(dams[dam_name == nm, .(lng, lat)][1]))
kam <- unname(unlist(geom_xy(g_kamole$features[[1]]$geometry))[1:2])

# Plant locations checked on Esri World Imagery 2026-11-03 (treatment buildings,
# clearwells and basins visible) – not the raw-water reservoirs next to them.
plants <- rbindlist(list(
  data.table(id = "iao_wtf", name = "ʻĪao Water Treatment Facility (DWS)", lng = -156.5330, lat = 20.8835,
             loc = "APPROXIMATE – ʻĪao Valley near the ʻĪao–Waikapū Ditch intake; not confirmed on imagery or in public GIS."),
  data.table(id = "kamole_wtf", name = "Kamole Weir Water Treatment Facility (DWS)", lng = kam[1], lat = kam[2],
             loc = "County GIS point (Irrigation Infrastructure layer); matches plant on imagery."),
  data.table(id = "piiholo_wtf", name = "Piʻiholo Water Treatment Facility (DWS)", lng = -156.27292, lat = 20.83086,
             loc = "Plant buildings and clearwell on imagery, just north of the Piʻiholo 50 MG reservoir."),
  data.table(id = "olinda_wtf", name = "Olinda Water Treatment Facility (DWS)", lng = -156.27495, lat = 20.79907,
             loc = "Plant buildings, clearwell and basins on imagery (State dam inventory: 'Olinda Reservoir'), ~0.9 km SW of the Kahakapao reservoirs."),
  data.table(id = "mahinahina_wtf", name = "Māhinahina Water Treatment Facility (DWS)", lng = -156.65787, lat = 20.94909,
             loc = "OpenStreetMap 'water works' (way 1093507713), checked on imagery; beside Māhinahina Reservoir."),
  data.table(id = "lahaina_wtf", name = "Lahaina Water Treatment Facility (DWS)", lng = -156.65559, lat = 20.89052,
             loc = "Plant compound and clearwell on imagery, upslope of Lahainaluna School (WUDP Summary p.17: 'above Lahainaluna School').")
))

# Public water systems (EPA service areas) → DWS system facts and members
pws <- props(g_pws)
pws_xy <- lapply(g_pws$features, function(f) geom_xy(f$geometry))
keep <- vapply(pws_xy, function(xy) any(on_maui(xy$lng, xy$lat)), TRUE)
pws <- pws[keep]; pws_xy <- pws_xy[keep]
dws_pws <- c(HI0000212 = "sys_central", HI0000213 = "sys_upcountry", HI0000215 = "sys_upcountry",
             HI0000247 = "sys_upcountry", HI0000214 = "sys_west", HI0000217 = "sys_east",
             HI0000219 = "sys_east", HI0000220 = "sys_east", HI0000218 = NA)
pws[, dws := PWSID %chin% names(dws_pws)]
pws[, sys := unname(dws_pws[PWSID])]
pws[, label := paste0(tools::toTitleCase(tolower(PWS_Name)), if_else_chr(dws, " (DWS)", ""))]

wwrf_ids <- c("Wailuku/Kahului WWRF" = "wwrf_kahului", "Kihei WWRF" = "wwrf_kihei", "Lahaina WWRF" = "wwrf_lahaina")
county_wwrf <- wwrf[NAME %chin% names(wwrf_ids)]
county_wwrf[, id := wwrf_ids[NAME]]

# Ditches grouped by system (fact keys for the systems with sourced facts)
dt_ditch <- props(g_ditches)
dt_ditch[, sys := fifelse(is.na(sys_name) | !nzchar(trimws(sys_name)), "Unnamed ditch / flume / tunnel", trimws(sys_name))]
# Only names that unambiguously belong to each system get the sourced facts
# ("Spreckels Ditch" exists in both East Maui and Wailuku, so it is left out).
emi <- c("East Maui Irrigation System", "Wailoa Ditch", "New Hamakua Ditch", "Haiku Ditch", "Lowrie Ditch")
nwe <- c("Waihee Ditch", "Iao-Waikapu Ditch", "South Waikapu Ditch", "Iao-Maniania Ditch")
dt_ditch[, fkey := fcase(sys %chin% emi, "ditch_EMI",
                         sys %chin% nwe, "ditch_NWE",
                         sys %chin% c("Honokohau Ditch", "DWS from Honokohou Ditch"), "ditch_HON",
                         default = NA_character_)]
ditch_xy <- lapply(g_ditches$features, function(f) geom_xy(f$geometry))

# Hydrants (distribution footprint)
hyd <- props(g_hydrants)
hyd_xy <- t(sapply(g_hydrants$features, function(f) unlist(geom_xy(f$geometry))[1:2]))
hyd[, `:=`(lng = hyd_xy[, 1], lat = hyd_xy[, 2])]
hyd <- hyd[on_maui(lng, lat)]
hyd[, System := fifelse(is.na(System) | !nzchar(trimws(System)), "unassigned", trimws(System))]
sys_group <- function(s) fcase(
  s %chin% c("Haiku-Pauwela", "Haliimaile", "Kokomo-Peahi", "Kula", "Makawao Town", "Olinda", "Pukalani", "Ulupalakua"), "Upcountry",
  s %chin% c("Honokowai-Napili", "Kaanapali", "Lahaina Town"), "West Maui",
  s %chin% c("Hana", "Keanae", "Nahiku"), "East Maui",
  s == "unassigned", "unassigned", default = "Central & South")
hyd[, grp := sys_group(System)]

# Cesspools
cp <- props(g_cesspools)
cp_xy <- t(sapply(g_cesspools$features, function(f) unlist(geom_xy(f$geometry))[1:2]))
cp[, `:=`(lng = cp_xy[, 1], lat = cp_xy[, 2])]
cp <- cp[on_maui(lng, lat)]

# IIFS points
iifs <- props(g_iifs)
iifs_xy <- t(sapply(g_iifs$features, function(f) unlist(geom_xy(f$geometry))[1:2]))
iifs[, `:=`(lng = iifs_xy[, 1], lat = iifs_xy[, 2])]


# ── 8. HTML helpers: hover card (no links) and click popup (with links) ─────

esc <- function(x) htmlEscape(as.character(x))
src_short <- setNames(sources$short, sources$id)

src_link <- function(s, page) {
  r <- sources[id == s]
  pg <- if (!is.na(page)) paste0("#page=", page) else ""
  online <- sprintf("<a href='%s%s' target='_blank'>%s%s</a>", r$url, if (grepl("#", r$url)) "" else pg,
                    esc(r$short), if (!is.na(page)) paste0(", p.", page) else "")
  local <- if (isTRUE(r$local)) sprintf(" <a href='../../Datasets/maui_water/source_documents/%s%s' target='_blank' title='local copy'>[local]</a>",
                                        utils::URLencode(r$file), pg) else ""
  paste0(online, local)
}

fact_rows <- function(ids, links = FALSE) {
  fx <- facts[fid %chin% ids]
  if (!nrow(fx)) return("")
  paste0("<table class='wq'>", paste0(vapply(seq_len(nrow(fx)), function(i) {
    ref <- if (links) paste0("<div class='ref'>", src_link(fx$src_id[i], fx$page[i]),
                             if (nzchar(fx$where[i])) paste0(" — <i>", esc(fx$where[i]), "</i>") else "", "</div>")
           else sprintf("<span class='ref'>[%s%s]</span>", esc(src_short[fx$src_id[i]]),
                        if (!is.na(fx$page[i])) paste0(" p.", fx$page[i]) else "")
    sprintf("<tr><th>%s</th><td>%s %s</td></tr>", esc(fx$topic[i]), esc(fx$text[i]), ref)
  }, ""), collapse = ""), "</table>")
}

card <- function(title, subtitle = "", ids = character(), extra = "", links = FALSE, footer = TRUE) {
  paste0("<div class='wqcard'><div class='t'>", esc(title), "</div>",
         if (nzchar(subtitle)) paste0("<div class='s'>", subtitle, "</div>") else "",
         extra, fact_rows(ids, links),
         if (!links && footer && length(ids)) "<div class='hint'>Click to pin &amp; open sources</div>" else "",
         "</div>")
}
lbl <- function(x) lapply(x, HTML)

attr_rows <- function(named) {
  named <- named[!is.na(named) & nzchar(named)]
  if (!length(named)) return("")
  paste0("<table class='wq'>", paste0(sprintf("<tr><th>%s</th><td>%s</td></tr>", esc(names(named)), esc(named)), collapse = ""), "</table>")
}
dataset_ref <- function(s) paste0("<div class='ref'>Data: ", src_link(s, NA), "</div>")


# ── 9. Build the map ─────────────────────────────────────────────────────────

col <- list(res = "#5f8fa8", res_dws = "#0b4f6c", wtp = "#1f6fd1", sys = "#2c7fb8", pws = "#8e6bbf", dws_well = "#00a3e0", well = "#9aa5b1", hyd = "#5aa9e6",
            ditch = "#2e9e6b", iifs = "#0f7a4f", wwrf = "#c0392b", inj = "#e67e22", wwtp = "#8e5a2b",
            fm = "#7b3f00", rw = "#8e44ad", cess = "#6d6d6d", aq = "#4b6cb7", uic = "#d35400", sa = "#16a085", trail = "#e6a100")

G <- c(wtp = "Drinking-water treatment plants (DWS)", res = "Reservoirs & regulated dams", sys = "Public water systems (service areas)",
       dws_well = "Wells – DWS drinking-water sources", whpa = "DWS wellhead protection zones (B 2-yr, C 10-yr)",
       well = "Wells – all other registered wells",
       hyd = "Distribution footprint (DWS hydrants)", ditch = "Irrigation ditches, flumes & tunnels",
       iifs = "Instream flow standards (IIFS)", wwrf = "County wastewater plants (WWRF)",
       wwtp = "Other wastewater plants (State inventory)", fm = "Sewer force mains",
       rw = "Recycled-water lines (R-1/R-2)", ssa = "Sewer service areas",
       aq = "Aquifer systems (sustainable yield)", uic = "UIC line", cess = "Cesspools (HCPT)", str = "Perennial streams",
       trail = "Hiking trails (Nā Ala Hele & Haleakalā NP)")

css <- tags$style(HTML("
 .leaflet-tooltip{max-width:none;white-space:normal;padding:0} .leaflet-tooltip .wqcard{width:360px}
 .wqcard{font:12px/1.35 -apple-system,Segoe UI,Helvetica,Arial,sans-serif;padding:7px 9px;max-width:390px}
 .wqcard .t{font-weight:700;font-size:13px;margin-bottom:2px}
 .wqcard .s{color:#555;margin-bottom:4px}
 table.wq{border-collapse:collapse;width:100%} table.wq th{vertical-align:top;text-align:left;padding:2px 6px 2px 0;color:#333;white-space:nowrap}
 table.wq td{padding:2px 0} .wqcard .ref{color:#777;font-size:11px} .wqcard .hint{color:#1f6fd1;font-size:11px;margin-top:4px}
 .leaflet-popup-content{max-height:420px;overflow:auto;margin:6px 8px}
 .infopanel{background:#fff;padding:6px 9px;max-width:330px;max-height:70vh;overflow:auto;font:12px/1.35 -apple-system,Segoe UI,Helvetica,Arial,sans-serif;border-radius:4px;box-shadow:0 1px 4px rgba(0,0,0,.3)}
 .infopanel summary{font-weight:700;cursor:pointer} .infopanel p{margin:4px 0}
 .wqsearch{background:#fff;padding:5px;border-radius:4px;box-shadow:0 1px 4px rgba(0,0,0,.3);font:12px -apple-system,Segoe UI,Helvetica,Arial,sans-serif;width:300px}
 .wqsearch input{width:226px;padding:4px 5px;font-size:12px;border:1px solid #bbb;border-radius:3px}
 .wqsearch button{padding:4px 7px;font-size:12px;margin-left:3px;cursor:pointer}
 .wqsearch .res div{padding:3px 4px;cursor:pointer;border-top:1px solid #eee} .wqsearch .res div:hover{background:#eef4fb}
 .wqsearch .msg{color:#a33;padding-top:3px}
 .leaflet-parcels-pane, .leaflet-parcels-pane *{pointer-events:none !important}
 .wq-imagery .leaflet-parcels-pane img{filter:brightness(0) invert(1)}
 .leaflet-bottom.leaflet-left .legend{max-height:calc(100vh - 230px);overflow:auto}
"))

lo <- labelOptions(direction = "auto", sticky = FALSE, opacity = 0.97)
po <- popupOptions(maxWidth = 420, autoPan = TRUE)

parcel_wms <- "https://geodata.hawaii.gov/arcgis/services/ParcelsZoning/MapServer/WMSServer"
# Parcel details come live from the County's PARCELINFO layer: RPAD's CAMA
# database joined to the production parcels, refreshed weekly (it backs the
# County Tax Parcel Viewer). Condominiums return one record per unit, all on
# the lot polygon, plus a "CONDO MASTER" record whose PARID ends in 0000.
# (Annual alternative: Maui_County_Certified_Parcels_2025/FeatureServer/4.)
parcel_query <- "https://services3.arcgis.com/fsrDo0QMPlK9CkZD/arcgis/rest/services/PARCELINFO/FeatureServer/0/query"
PARCELS <- "Tax parcels (TMK)"
address_query <- "https://services3.arcgis.com/fsrDo0QMPlK9CkZD/arcgis/rest/services/Site_Address_Point/FeatureServer/0/query"
esri_tiles <- function(path) paste0("https://server.arcgisonline.com/ArcGIS/rest/services/", path, "/MapServer/tile/{z}/{y}/{x}")
BO <- c(roads = "Basemap overlay: roads & place names", streets = "Basemap overlay: streets (see-through)",
        hill = "Basemap overlay: hillshade")

# Clickable location: pans the map there and opens that feature's popup
go_link <- function(name, lat, lng)
  ifelse(is.na(lat), esc(name), sprintf("<a href='#' class='wqgo' data-lat='%.6f' data-lng='%.6f'>%s</a>", lat, lng, esc(name)))

m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
  addProviderTiles(providers$Esri.WorldGrayCanvas, group = "Light") |>
  # Esri street tiles: openstreetmap.org tiles are refused when the HTML is
  # opened from disk (file://, no Referer header).
  addProviderTiles(providers$Esri.WorldStreetMap, group = "Streets") |>
  addProviderTiles(providers$Esri.WorldImagery, group = "Imagery") |>
  addProviderTiles(providers$Esri.WorldTopoMap, group = "Topographic") |>
  # Basemap overlays (checkboxes) that stack on any basemap, e.g. roads on imagery
  addTiles(esri_tiles("Elevation/World_Hillshade"), group = BO[["hill"]], attribution = "Esri",
           options = tileOptions(opacity = 0.35, zIndex = 3)) |>
  addTiles(esri_tiles("World_Street_Map"), group = BO[["streets"]], attribution = "Esri",
           options = tileOptions(opacity = 0.45, zIndex = 4)) |>
  addTiles(esri_tiles("Reference/World_Transportation"), group = BO[["roads"]], attribution = "Esri",
           options = tileOptions(zIndex = 5)) |>
  addTiles(esri_tiles("Reference/World_Boundaries_and_Places"), group = BO[["roads"]], attribution = "Esri",
           options = tileOptions(zIndex = 6)) |>
  fitBounds(maui_bbox[1], maui_bbox[2], maui_bbox[3], maui_bbox[4])

# Aquifers
for (k in seq_len(nrow(aq))) {
  a <- aq[k]
  ex <- attr_rows(c(Sector = a$sector, `Sustainable yield` = paste(a$sy2019_mgd, "mgd (2019)"),
                    `Ground Water Mgmt Area` = a$gwma,
                    `Sector pumpage 2014` = paste(sector_pump[a$sector], "mgd (WUDP Table 11-1)")))
  m <- addPolygons(m, lng = aq_xy[[k]]$lng, lat = aq_xy[[k]]$lat, group = G[["aq"]], color = col$aq, weight = 1,
                   fillOpacity = 0.06, label = HTML(card(paste(a$system, "aquifer system"), "", extra = ex)),
                   popup = card(paste(a$system, "aquifer system"), "", extra = paste0(ex, dataset_ref("gis_aquifers"),
                           "<div class='ref'>Pumpage: ", src_link("wudp_island", 49), "</div>"), links = TRUE),
                   labelOptions = lo, popupOptions = po)
}

# Sewer service areas
ssa <- props(g_sewer_sa)
for (k in seq_len(nrow(ssa))) {
  xy <- geom_xy(g_sewer_sa$features[[k]]$geometry)
  ex <- attr_rows(c(Operator = ssa$Operator[k], Type = ssa$Type[k], Acres = round(ssa$Acres[k])))
  m <- addPolygons(m, lng = xy$lng, lat = xy$lat, group = G[["ssa"]], color = col$wwrf, weight = 1, dashArray = "4",
                   fillOpacity = 0.05, label = HTML(card(paste("Sewer service area:", ssa$ServiceArea[k]), extra = ex)),
                   popup = card(paste("Sewer service area:", ssa$ServiceArea[k]), extra = paste0(ex, dataset_ref("gis_sewer_areas")), links = TRUE),
                   labelOptions = lo, popupOptions = po)
}

# Public water system service areas (EPA boundaries). DWS systems carry the
# system facts plus "Go to" links to their plants and wells. Drawn early so
# wells/plants drawn later stay clickable on top. Hover = short label only.
# "Go to" links between each system summary and its plants and wells
sys_members <- list(
  sys_central   = list(plants = "iao_wtf", wells = "Wailuku (Central/South)"),
  sys_upcountry = list(plants = c("kamole_wtf", "piiholo_wtf", "olinda_wtf"), wells = "Upcountry"),
  sys_west      = list(plants = c("mahinahina_wtf", "lahaina_wtf"), wells = "Lahaina (West Maui)"),
  sys_east      = list(plants = character(), wells = c("Hāna", "Keʻanae / Nāhiku")))
goto_rows <- function(sid) {
  p <- plants[id %chin% sys_members[[sid]]$plants]
  w <- wells[dws == TRUE & dws_system %chin% sys_members[[sid]]$wells][order(Well_Name)]
  paste0("<table class='wq'>",
         if (nrow(p)) paste0("<tr><th>Go to plant</th><td>", paste(go_link(p$name, p$lat, p$lng), collapse = " · "), "</td></tr>") else "",
         if (nrow(w)) paste0("<tr><th>Go to well</th><td>", paste(go_link(w$Well_Name, w$Latitude, w$Longitude), collapse = " · "), "</td></tr>") else "",
         "</table>")
}
pws_popup <- character(nrow(pws))
for (k in seq_len(nrow(pws))) {
  r <- pws[k]
  keys <- c(if (!is.na(r$sys)) r$sys, paste0("pws_", r$PWSID))
  sub <- sprintf("%s · PWS %s · %s people · %s connections · boundary %s",
                 if (r$dws) "County DWS" else "Private / other", r$PWSID, format(r$Population_Served_Count, big.mark = ","),
                 format(r$Service_Connections_Count, big.mark = ","), tolower(r$Symbology_Field))
  pws_popup[k] <- card(r$label, sub, keys, extra = paste0(if (!is.na(r$sys)) goto_rows(r$sys) else "", dataset_ref("epa_cws")), links = TRUE)
  m <- addPolygons(m, lng = pws_xy[[k]]$lng, lat = pws_xy[[k]]$lat, group = G[["sys"]],
                   color = if (r$dws) col$sys else col$pws, weight = 1.5, fillOpacity = if (r$dws) 0.10 else 0.14,
                   label = HTML(card(r$label, paste0(sub, "<div class='hint'>Click for treatment, supply &amp; sources</div>"))),
                   popup = pws_popup[k], labelOptions = lo, popupOptions = po)
}

# DWS wellhead protection zones (drawn C first, then B on top, under the wells)
whpa_wells <- function(r) {   # wells protected by one zone: name, lat, lng (NA if not in the well DB)
  ids <- trimws(unlist(r[, grep("^SOURCE_", names(r)), with = FALSE]))
  ids <- ids[!is.na(ids) & nzchar(ids)]
  i <- match(ids, wells$Well_ID)
  data.table(name = ifelse(is.na(i), ids, paste0(wells$Well_Name[i], " (", ids, ")")),
             lat = wells$Latitude[i], lng = wells$Longitude[i])
}
whpa_src <- function(r, links = FALSE) {
  w <- whpa_wells(r)
  paste(if (links) go_link(w$name, w$lat, w$lng) else w$name, collapse = "; ")
}
for (z in c("C", "B")) {
  for (k in which(wh$ZONE == z)) {
    xy <- geom_xy(g_whpod$features[[k]]$geometry)
    if (!any(on_maui(xy$lng, xy$lat))) next
    ttl <- sprintf("Wellhead protection Zone %s (%s)", z, if (z == "B") "≤ 2-yr travel time" else "≤ 10-yr travel time")
    ex <- attr_rows(c(`Protects well(s)` = whpa_src(wh[k]), `Zone id` = wh$CZD_ID[k]))
    ex_pop <- sprintf("<table class='wq'><tr><th>Protects well(s)</th><td>%s</td></tr><tr><th>Zone id</th><td>%s</td></tr></table>",
                      whpa_src(wh[k], links = TRUE), esc(wh$CZD_ID[k]))
    m <- addPolygons(m, lng = xy$lng, lat = xy$lat, group = G[["whpa"]], weight = 1,
                     color = if (z == "B") "#1f78b4" else "#33a02c", fillColor = if (z == "B") "#8fc3ea" else "#9be38a",
                     fillOpacity = if (z == "B") 0.55 else 0.45,
                     label = HTML(card(ttl, "DWS drinking-water source protection", paste0("whpa_", z), extra = ex)),
                     popup = card(ttl, "DWS drinking-water source protection", paste0("whpa_", z),
                                  extra = paste0(ex_pop, dataset_ref("gis_whpod"), "<div class='ref'>Map: ", src_link("dws_source_protection", NA), "</div>"),
                                  links = TRUE),
                     labelOptions = lo, popupOptions = po)
  }
}

# Perennial streams (context)
st <- props(g_streams)
st_keep <- which(toupper(as.character(st$type)) == "PERENNIAL")
if (length(st_keep)) {
  sxy <- join_xy(lapply(g_streams$features[st_keep], function(f) geom_xy(f$geometry)))
  m <- addPolylines(m, lng = sxy$lng, lat = sxy$lat, group = G[["str"]], color = "#7fa7c9", weight = 1, opacity = 0.8,
                    label = "Perennial stream (DAR)")
}

# UIC line
uxy <- join_xy(lapply(g_uic$features, function(f) geom_xy(f$geometry)))
m <- addPolylines(m, lng = uxy$lng, lat = uxy$lat, group = G[["uic"]], color = col$uic, weight = 2, dashArray = "6 4",
                  label = HTML(card("DOH Underground Injection Control (UIC) line", "", "uic_line")),
                  popup = card("DOH Underground Injection Control (UIC) line", "", "uic_line",
                               extra = dataset_ref("gis_uic"), links = TRUE),
                  labelOptions = lo, popupOptions = po)

# Ditches, grouped by system name
for (s in unique(dt_ditch$sys)) {
  idx <- which(dt_ditch$sys == s)
  xy <- join_xy(ditch_xy[idx])
  key <- na.omit(unique(dt_ditch$fkey[idx]))
  types <- paste(sort(unique(na.omit(dt_ditch$type[idx]))), collapse = ", ")
  ops <- paste(sort(unique(trimws(na.omit(dt_ditch$operator[idx])))), collapse = "; ")
  ex <- attr_rows(c(`Feature types` = types, Operator = if (nzchar(gsub("[ ;]", "", ops))) ops else NA,
                    Segments = length(idx)))
  m <- addPolylines(m, lng = xy$lng, lat = xy$lat, group = G[["ditch"]], color = col$ditch,
                    weight = if (length(key)) 2.5 else 1.5, opacity = 0.9,
                    label = HTML(card(s, "Irrigation ditch system", key, extra = ex)),
                    popup = card(s, "Irrigation ditch system", key, extra = paste0(ex, dataset_ref("gis_ditches")), links = TRUE),
                    labelOptions = lo, popupOptions = po)
}

# Hiking trails: State Nā Ala Hele system + Haleakalā National Park (NPS)
trail_line <- function(m, xy, title, sub, ex, srcid)
  addPolylines(m, lng = xy$lng, lat = xy$lat, group = G[["trail"]], color = col$trail, weight = 3, opacity = 0.95,
               dashArray = "6 4", label = HTML(card(title, sub, extra = ex)),
               popup = card(title, sub, extra = paste0(ex, dataset_ref(srcid)), links = TRUE),
               labelOptions = lo, popupOptions = po)
blank_na <- function(v) { v <- trimws(as.character(v)); v[is.na(v) | !nzchar(v) | v %in% c("0", "None")] <- NA; v }
tr <- props(g_trails)
for (k in seq_len(nrow(tr))) {
  t <- tr[k]
  ex <- attr_rows(c(Length = if (isTRUE(t$length_mi > 0)) sprintf("%.1f mi", t$length_mi) else NA,
                    `Elevation range` = if (isTRUE(t$elev_range > 0)) paste(t$elev_range, "ft") else NA,
                    Standard = blank_na(t$standard), Climate = blank_na(t$climate), Features = blank_na(t$features),
                    Amenities = blank_na(t$amenities), Hazards = blank_na(t$hazards), `Use restrictions` = blank_na(t$use_rest),
                    Access = blank_na(t$st_access)))
  m <- trail_line(m, geom_xy(g_trails$features[[k]]$geometry), t$trailname, "Nā Ala Hele public trail (DLNR-DOFAW)", ex, "gis_trails")
}
nt <- props(g_nps_trails)
nt[, name := gsub("\\s+", " ", trimws(gsub("Drawn|Hand|\\*", "", TRLNAME)))]
nt[, name := sub("\\bTail\\b", "Trail", tools::toTitleCase(tolower(name)))]
nt[, name := sub("Campgrnd$", "Campground", sub("^Kuloa Pt", "Kuloa Point", name))]
nt[!nzchar(name), name := "Unnamed park trail"]
for (nm in unique(nt$name)) {
  idx <- which(nt$name == nm)
  ex <- attr_rows(c(Use = paste(unique(nt$TRLUSE[idx]), collapse = "; "),
                    Surface = paste(setdiff(unique(nt$TRLSURFACE[idx]), "Unknown"), collapse = ", "),
                    Class = paste(setdiff(unique(nt$TRLCLASS[idx]), "Unknown"), collapse = "; "),
                    Seasonal = blank_na(paste(na.omit(unique(nt$SEASDESC[idx])), collapse = "; "))))
  m <- trail_line(m, join_xy(lapply(g_nps_trails$features[idx], function(f) geom_xy(f$geometry))), nm,
                  "Haleakalā National Park trail (NPS)", ex, "nps_trails")
}

# IIFS points
iifs_lab <- vapply(seq_len(nrow(iifs)), function(i) card(
  paste0(iifs$streamname[i], " – IIFS"), esc(iifs$iifslocati[i]),
  extra = attr_rows(c(`Standard` = paste0(iifs$iifs_cfs[i], " cfs (", iifs$iifs_mgd[i], " mgd)"),
                      Status = iifs$iifsstatus[i], Basis = iifs$iifsbasis[i],
                      Effective = if (!is.na(iifs$dateeffect[i])) format(as.Date(as.POSIXct(iifs$dateeffect[i] / 1000, origin = "1970-01-01"))) else NA,
                      Citation = iifs$iifscitati[i]))), "")
m <- addCircleMarkers(m, data = iifs, lng = ~lng, lat = ~lat, group = G[["iifs"]], radius = 4, color = col$iifs,
                      fillOpacity = 0.9, weight = 1, label = lbl(iifs_lab),
                      popup = paste0(iifs_lab, "<div class='wqcard'>", dataset_ref("gis_iifs"), "</div>"),
                      labelOptions = lo, popupOptions = po)

# Recycled-water lines and force mains, grouped by facility
add_lines_grouped <- function(m, g, keycol, group, color, title_fun, srcid, weight = 2) {
  p <- props(g); xy_all <- lapply(g$features, function(f) geom_xy(f$geometry))
  p[, key := fifelse(is.na(get(keycol)) | !nzchar(trimws(get(keycol))), "unspecified", trimws(get(keycol)))]
  for (k in unique(p$key)) {
    idx <- which(p$key == k); xy <- join_xy(xy_all[idx])
    ex <- attr_rows(c(Segments = length(idx),
                      `Diameters (in)` = paste(sort(unique(na.omit(p$DIAMETER[idx]))), collapse = ", "),
                      Materials = paste(sort(unique(na.omit(p$MATERIAL[idx]))), collapse = ", ")))
    m <- addPolylines(m, lng = xy$lng, lat = xy$lat, group = group, color = color, weight = weight, opacity = 0.9,
                      label = HTML(card(title_fun(k), extra = ex)),
                      popup = card(title_fun(k), extra = paste0(ex, dataset_ref(srcid)), links = TRUE),
                      labelOptions = lo, popupOptions = po)
  }
  m
}
m <- add_lines_grouped(m, g_rwlines, "FACILITYID", G[["rw"]], col$rw, function(k) paste("Recycled-water lines –", k), "gis_rw_lines", 3)
m <- add_lines_grouped(m, g_forcemain, "FACILITYID", G[["fm"]], col$fm, function(k) paste("Sewer force mains –", k), "gis_forcemains", 2)

# Hydrant footprint (distribution network)
hyd_pal <- colorFactor(c("#5aa9e6", "#3f7fc4", "#7cc4f0", "#2f5f99", "#bbbbbb"),
                       levels = c("Central & South", "Upcountry", "West Maui", "East Maui", "unassigned"))
m <- addCircleMarkers(m, data = hyd, lng = ~lng, lat = ~lat, group = G[["hyd"]], radius = 1.6, stroke = FALSE,
                      fillColor = ~hyd_pal(grp), fillOpacity = 0.7,
                      label = ~paste0("DWS hydrant – ", System, " system", ifelse(is.na(MainPipeSi), "", paste0("; main ", MainPipeSi, " in"))))

# Cesspools
m <- addCircleMarkers(m, data = cp, lng = ~lng, lat = ~lat, group = G[["cess"]], radius = 1.3, stroke = FALSE,
                      fillColor = col$cess, fillOpacity = 0.5,
                      label = ~sprintf("Cesspool (HCPT): %s m to coast; %s m to municipal well; depth to water %s m",
                                       round(dist2_coast_m), round(dist2_munwells_m), round(dep_to_water_m, 1)))

# Wells
well_card <- function(w, links) {
  recs <- unlist(w[, intersect(c("url1", "url2", "url3", "url4"), names(w)), with = FALSE])
  recs <- recs[!is.na(recs) & nzchar(recs)]
  rec_html <- if (length(recs) && links) paste0("<div class='ref'>Well records: ", paste0(sprintf("<a href='%s' target='_blank'>%s</a>", recs,
                                                 basename(recs)), collapse = " · "), "</div>") else ""
  ex <- attr_rows(c(`CWRM well no.` = w$Well_ID, `Year drilled` = w$Spud_Date,
                    Aquifer = if (!is.na(w$aquifer)) paste0(w$aquifer, " (", w$sector, " sector; SY ", w$sy, " mgd)") else NA,
                    `DWS system` = w$dws_system))
  keys <- if (isTRUE(w$dws) && !is.na(w$dws_system)) paste0("wellsys_", w$dws_system) else character()
  card(w$Well_Name, if (isTRUE(w$dws)) "DWS drinking-water source (listed in DWS wellhead-protection zones)" else "Registered well (use not published)",
       keys, extra = paste0(ex, rec_html, if (links) paste0(dataset_ref("gis_wells"), if (isTRUE(w$dws)) dataset_ref("gis_whpod") else "") else ""),
       links = links)
}
for (flag in c(FALSE, TRUE)) {
  w <- wells[dws == flag]
  if (!nrow(w)) next
  hov <- vapply(seq_len(nrow(w)), function(i) well_card(w[i], FALSE), "")
  pop <- vapply(seq_len(nrow(w)), function(i) well_card(w[i], TRUE), "")
  m <- addCircleMarkers(m, data = w, lng = ~Longitude, lat = ~Latitude, group = if (flag) G[["dws_well"]] else G[["well"]],
                        radius = if (flag) 5 else 2.5, color = "#ffffff", weight = if (flag) 1 else 0.5,
                        fillColor = if (flag) col$dws_well else col$well, fillOpacity = 0.95,
                        label = lbl(hov), popup = pop, labelOptions = lo, popupOptions = po)
}

# Other wastewater plants (State inventory; County WWRFs drawn separately)
ww_other <- wwtp[!grepl("^(Kihei|Lahaina|Wailuku)", wwtp_name) | owner_type != "Public"]
ww_lab <- function(i, links) {
  r <- ww_other[i]
  ex <- attr_rows(c(Type = r$type, Owner = r$owner_type, `DOH permit` = r$permit,
                    `UIC permit` = if (r$injection) paste0(r$uic_num, " → effluent to DOH-permitted injection well(s)") else "none listed",
                    `Class` = r$class))
  card(r$wwtp_name, "Wastewater treatment / reuse facility (State inventory)", extra = paste0(ex, if (links) dataset_ref("gis_wwtp") else ""), links = links)
}
# Fill colour says whether the plant injects effluent (holds a DOH UIC permit)
m <- addCircleMarkers(m, data = ww_other, lng = ~long_dd, lat = ~lat_dd, group = G[["wwtp"]], radius = 5,
                      color = "#333333", weight = 1, fillColor = ~ifelse(injection, col$inj, col$wwtp), fillOpacity = 0.9,
                      label = lbl(vapply(seq_len(nrow(ww_other)), ww_lab, "", links = FALSE)),
                      popup = vapply(seq_len(nrow(ww_other)), ww_lab, "", links = TRUE),
                      labelOptions = lo, popupOptions = po)

# County WWRFs
wwrf_sub <- function(r) sprintf("County of Maui WWRD · design %s · %s people served", r$CAPACITY, format(r$POPULATIONSERVED, big.mark = ","))
m <- addAwesomeMarkers(m, data = county_wwrf, lng = ~lng, lat = ~lat, group = G[["wwrf"]],
                       icon = makeAwesomeIcon(icon = "tint", library = "glyphicon", markerColor = "red", iconColor = "white"),
                       label = lbl(vapply(seq_len(nrow(county_wwrf)), function(i) card(county_wwrf$NAME[i], wwrf_sub(county_wwrf[i]), county_wwrf$id[i]), "")),
                       popup = vapply(seq_len(nrow(county_wwrf)), function(i) card(county_wwrf$NAME[i], wwrf_sub(county_wwrf[i]), county_wwrf$id[i], links = TRUE), ""),
                       labelOptions = lo, popupOptions = po)

# Reservoirs (State regulated dam inventory; storage acre-ft → MG)
nid_purpose <- c(S = "water supply", I = "irrigation", C = "flood control", D = "debris control", R = "recreation",
                 H = "hydroelectric", P = "fire protection", F = "fish & wildlife", O = "other")
res <- dams[on_maui(lng, lat)]
res[, `:=`(normal_storage = suppressWarnings(as.numeric(normal_storage)), dam_height = suppressWarnings(as.numeric(dam_height)))]
res[, purpose := vapply(strsplit(ifelse(is.na(purposes), "", purposes), ""), function(x)
  paste(na.omit(nid_purpose[x]), collapse = ", "), "")]
res[, dws := grepl("Water Supply", owner_name)]
res_card <- function(i, links) {
  r <- res[i]
  ex <- attr_rows(c(Owner = r$owner_name, Purpose = r$purpose,
                    `Normal storage` = if (!is.na(r$normal_storage)) sprintf("%s acre-ft (%.1f MG)", r$normal_storage, r$normal_storage * 0.325851) else NA,
                    `Dam height` = if (!is.na(r$dam_height)) paste(r$dam_height, "ft") else NA, Completed = r$year_completed))
  card(tools::toTitleCase(tolower(r$dam_name)), if (r$dws) "DWS drinking-water reservoir (raw or treated storage)" else "Reservoir / regulated dam",
       extra = paste0(ex, if (links) dataset_ref("gis_dams") else ""), links = links)
}
m <- addCircleMarkers(m, data = res, lng = ~lng, lat = ~lat, group = G[["res"]], radius = ~ifelse(dws, 7, 5),
                      color = "#ffffff", weight = 1.5, fillColor = ~ifelse(dws, col$res_dws, col$res), fillOpacity = 0.95,
                      label = lbl(vapply(seq_len(nrow(res)), res_card, "", links = FALSE)),
                      popup = vapply(seq_len(nrow(res)), res_card, "", links = TRUE),
                      labelOptions = lo, popupOptions = po)

# DWS drinking-water plants
plant_pws <- c(iao_wtf = "HI0000212", kamole_wtf = "HI0000213", piiholo_wtf = "HI0000247",
               olinda_wtf = "HI0000215", mahinahina_wtf = "HI0000214", lahaina_wtf = "HI0000214")
area_link <- function(name, kind, i) sprintf("<a href='#' class='wqgo' data-area='%s:%d'>%s</a>", kind, i - 1L, esc(name))
plant_sys <- function(pid) {
  k <- match(plant_pws[pid], pws$PWSID)
  if (is.na(k)) return("")
  paste0("<table class='wq'><tr><th>Serves</th><td>", area_link(pws$label[k], "pws", k), "</td></tr></table>")
}

m <- addAwesomeMarkers(m, data = plants, lng = ~lng, lat = ~lat, group = G[["wtp"]],
                       icon = makeAwesomeIcon(icon = "filter", library = "glyphicon", markerColor = "blue", iconColor = "white"),
                       label = lbl(vapply(seq_len(nrow(plants)), function(i) card(plants$name[i], esc(plants$loc[i]), plants$id[i]), "")),
                       popup = vapply(seq_len(nrow(plants)), function(i) card(plants$name[i], esc(plants$loc[i]), plants$id[i],
                                                                               extra = plant_sys(plants$id[i]), links = TRUE), ""),
                       labelOptions = lo, popupOptions = po)
# Tax parcels: drawn as WMS images (51,000+ parcels is too many to embed);
# parcel details for a point come from a live query in the pin/search popup.
# Own pane at z 620: above every other layer (vectors 400, markers 600) but
# below tooltips (650) and popups (700); it ignores the mouse, so features
# underneath stay clickable.
m <- addMapPane(m, "parcels", zIndex = 620)
m <- addWMSTiles(m, parcel_wms, layers = "30", group = PARCELS, attribution = "Hawaii Statewide GIS Program",
                 options = WMSTileOptions(format = "image/png", transparent = TRUE, opacity = 0.8, pane = "parcels"))

m <- m |>
  addLayersControl(baseGroups = c("Imagery", "Light", "Streets", "Topographic"),   # first = default
                   overlayGroups = c(PARCELS, unname(BO), unname(G)),
                   options = layersControlOptions(collapsed = TRUE)) |>
  hideGroup(c(unname(BO), PARCELS, unname(G[c("well", "iifs", "fm", "ssa", "aq", "uic", "cess", "str")]))) |>
  addLegend("bottomleft", colors = c(col$wtp, col$res_dws, col$res, col$sys, col$pws, col$dws_well, "#8fc3ea", "#9be38a", col$hyd, col$ditch,
                                   col$wwrf, col$inj, col$wwtp, col$rw, col$fm, col$cess, col$trail),
            labels = c("DWS treatment plant", "DWS reservoir", "Other reservoir / dam", "DWS water system area", "Private water system area", "DWS well", "Wellhead Zone B (≤ 2 yr)",
                       "Wellhead Zone C (≤ 10 yr)", "DWS hydrant (network)", "Ditch system",
                       "County wastewater plant (injects + reuses)", "Other wastewater plant – injects effluent",
                       "Other wastewater plant – no injection", "Recycled-water line", "Sewer force main", "Cesspool", "Hiking trail"),
            opacity = 0.9, title = "Maui water") |>
  addScaleBar("bottomright")
m <- prependContent(m, css)

# ── 9b. Search box: address or GPS coordinates ───────────────────────────────
# Coordinates (decimal or degrees-minutes-seconds, any order/hemisphere) are
# parsed in the browser. Anything else is geocoded with Esri's World
# Geocoder (restricted to Maui), falling back to OpenStreetMap Nominatim.
# The result popup reports what is at that spot: aquifer system, County sewer
# service area, and straight-line distance to the nearest DWS well, DWS
# treatment plant and wastewater plant that injects effluent.

to_rings <- function(xy) {   # NA-separated vectors → list of [lng[], lat[]] rings
  brk <- c(0, which(is.na(xy$lng)), length(xy$lng) + 1)
  lapply(seq_len(length(brk) - 1), function(k) {
    i <- (brk[k] + 1):(brk[k + 1] - 1)
    list(round(xy$lng[i], 5), round(xy$lat[i], 5))
  })
}
inj <- rbind(county_wwrf[, .(name = paste0(NAME, " (County; ", wwrf_sub(.SD), ")"), lat, lng)],
             ww_other[injection == TRUE, .(name = paste0(wwtp_name, " (UIC ", uic_num, ")"), lat = lat_dd, lng = long_dd)])
search_data <- list(
  aquifers = lapply(seq_len(nrow(aq)), function(k) list(name = aq$system[k], sector = aq$sector[k],
                                                        sy = aq$sy2019_mgd[k], rings = to_rings(aq_xy[[k]]))),
  sewer = lapply(seq_len(nrow(ssa)), function(k) list(name = ssa$ServiceArea[k],
                                                     rings = to_rings(geom_xy(g_sewer_sa$features[[k]]$geometry)))),
  pws = lapply(seq_len(nrow(pws)), function(k) list(name = pws$label[k], popup = pws_popup[k], rings = to_rings(pws_xy[[k]]))),
  dws_wells = wells[dws == TRUE, .(name = paste0(Well_Name, " (", Well_ID, ")"), lat = Latitude, lng = Longitude)],
  plants = plants[, .(name, lat, lng)],
  injection = inj,
  whpa = lapply(which(sapply(g_whpod$features, function(f) any(on_maui(geom_xy(f$geometry)$lng, geom_xy(f$geometry)$lat)))),
                function(k) list(zone = wh$ZONE[k], wells = whpa_wells(wh[k]), rings = to_rings(geom_xy(g_whpod$features[[k]]$geometry)))),
  parcel_query = parcel_query, parcel_group = PARCELS, address_query = address_query,
  bbox = maui_bbox)

search_js <- "
function(el, x, D) {
  var map = this, marker = null;
  function arr(v){ return Array.isArray(v) ? v : [v]; }
  function rows(o){ var la=arr(o.lat), ln=arr(o.lng); return arr(o.name).map(function(n,i){ return {name:n, lat:la[i], lng:ln[i]}; }); }
  var wells = rows(D.dws_wells), plants = rows(D.plants), inj = rows(D.injection);
  function km(a,b,c,d){ var r=Math.PI/180, x=Math.sin((c-a)*r/2), y=Math.sin((d-b)*r/2);
    return 12742*Math.asin(Math.sqrt(x*x+Math.cos(a*r)*Math.cos(c*r)*y*y)); }
  function nearest(lat,lng,pts){ var b=null; pts.forEach(function(p){ var d=km(lat,lng,p.lat,p.lng); if(!b||d<b.d) b={name:p.name,lat:p.lat,lng:p.lng,d:d}; }); return b; }
  function inside(lat,lng,rings){ var c=false; rings.forEach(function(r){ var X=r[0], Y=r[1];
    for (var i=0,j=X.length-1;i<X.length;j=i++) if(((Y[i]>lat)!=(Y[j]>lat)) && (lng<(X[j]-X[i])*(lat-Y[i])/(Y[j]-Y[i])+X[i])) c=!c; }); return c; }
  function esc(s){ return String(s).replace(/[&<>\"']/g,function(c){return '&#'+c.charCodeAt(0)+';';}); }

  // ---- coordinate parser: '20.889, -156.474' | '20.889 156.474W' | 20°53'21\"N 156°28'27\"W | 20 53.3 N 156 28.4 W
  function parseCoords(s){
    var t = s.trim().toUpperCase();
    if (!/^[\\s\\d.,;°º'\"′″+\\-NSEW]+$/.test(t)) return null;
    var halves = t.match(/^(.*?[NS])\\s*[,;]?\\s*(.*[EW])\\s*$/);           // hemisphere letters split lat|lon
    var parts = halves ? [halves[1], halves[2]] : null;
    if (!parts) {
      var n = t.match(/[+\\-]?\\d+(\\.\\d+)?/g); if (!n) return null;
      if (n.length===2) parts=[n[0],n[1]]; else if (n.length===4) parts=[n[0]+' '+n[1], n[2]+' '+n[3]];
      else if (n.length===6) parts=[n.slice(0,3).join(' '), n.slice(3).join(' ')]; else return null;
    }
    function dec(p){ var n=p.match(/[+\\-]?\\d+(\\.\\d+)?/g); if(!n) return NaN;
      var v=Math.abs(+n[0])+(n[1]?+n[1]/60:0)+(n[2]?+n[2]/3600:0);
      return (/^\\s*-/.test(p)||/[SW]/.test(p)) ? -v : v; }
    var lat=dec(parts[0]), lng=dec(parts[1]);
    if (isNaN(lat)||isNaN(lng)) return null;
    if (Math.abs(lat)>90 && Math.abs(lng)<=90){ var t2=lat; lat=lng; lng=t2; }    // lon,lat order
    if (lng>0 && lng>=154 && lng<=161 && !/E/.test(t)) lng=-lng;                    // Hawaii: assume W
    if (Math.abs(lat)>90||Math.abs(lng)>180) return null;
    return {lat:lat, lng:lng, label:'Coordinates'};
  }

  // ---- clickable locations: <a class='wqgo' data-lat/lng> (points) or data-area='kind:index' (polygons)
  function lnk(name,lat,lng){ return (lat==null||lng==null) ? esc(name) :
    \"<a href='#' class='wqgo' data-lat='\"+lat+\"' data-lng='\"+lng+\"'>\"+esc(name)+'</a>'; }
  function areaLnk(name,kind,i){ return \"<a href='#' class='wqgo' data-area='\"+kind+':'+i+\"'>\"+esc(name)+'</a>'; }

  function report(p){
    var aq=-1, sw=-1, wz=-1;
    D.aquifers.forEach(function(a,i){ if(aq<0 && inside(p.lat,p.lng,a.rings)) aq=i; });
    D.sewer.forEach(function(s,i){ if(sw<0 && inside(p.lat,p.lng,s.rings)) sw=i; });
    D.whpa.forEach(function(z,i){ if(inside(p.lat,p.lng,z.rings) && (wz<0 || z.zone<D.whpa[wz].zone)) wz=i; });
    var ws=[]; D.pws.forEach(function(s,i){ if(inside(p.lat,p.lng,s.rings)) ws.push(areaLnk(s.name,'pws',i)); });
    var w=nearest(p.lat,p.lng,wells), pl=nearest(p.lat,p.lng,plants), ij=nearest(p.lat,p.lng,inj);
    function row(k,v){ return '<tr><th>'+k+'</th><td>'+v+'</td></tr>'; }
    var A=D.aquifers[aq], S=D.sewer[sw], Z=D.whpa[wz];
    return \"<div class='wqcard'><div class='t'>\"+esc(p.label)+\"</div><div class='s'>\"+p.lat.toFixed(5)+', '+p.lng.toFixed(5)+
      \"</div><table class='wq'>\"+
      row('Tax parcel (TMK)', \"<span id='\"+p.pid+\"'>looking up…</span>\")+
      row('Water system', ws.length ? ws.join('; ') : 'outside mapped public water systems (private well, catchment or unmapped)')+
      row('Aquifer system', A ? areaLnk(A.name,'aquifers',aq)+' ('+esc(A.sector)+' sector; sustainable yield '+A.sy+' mgd)' : 'outside mapped aquifer systems')+
      row('Sewer', S ? 'inside County sewer service area: <b>'+areaLnk(S.name,'sewer',sw)+'</b>' : 'outside County sewer service areas (cesspool, septic or private plant likely)')+
      row('Wellhead protection', Z ? '<b>'+areaLnk('Zone '+Z.zone,'whpa',wz)+'</b> ('+(Z.zone==='B'?'≤ 2-yr':'≤ 10-yr')+' travel time) of '+
          rows(Z.wells).map(function(r){ return lnk(r.name,r.lat,r.lng); }).join('; ') : 'not in a DWS wellhead protection zone')+
      row('Nearest DWS well', lnk(w.name,w.lat,w.lng)+' – '+w.d.toFixed(1)+' km')+
      row('Nearest DWS treatment plant', lnk(pl.name,pl.lat,pl.lng)+' – '+pl.d.toFixed(1)+' km')+
      row('Nearest injection-well WWTP', lnk(ij.name,ij.lat,ij.lng)+' – '+ij.d.toFixed(1)+' km')+
      \"</table><div class='ref'>Straight-line distances; they do not show which source actually serves this address. \"+
      \"Click a name to go there; click the yellow marker to return to this summary.</div></div>\";
  }

  function flash(lat,lng){
    var ring = L.circleMarker([lat,lng], {radius:18, color:'#ff00aa', weight:4, fill:false, interactive:false}).addTo(map);
    setTimeout(function(){ map.removeLayer(ring); }, 3000);
  }
  function goTo(lat,lng,name){
    map.closePopup();
    map.setView([lat,lng], Math.max(map.getZoom(), 15));
    flash(lat,lng);
    setTimeout(function(){
      var hit=null;
      map.eachLayer(function(l){
        if (hit || l===marker || !l.getLatLng || !l.getPopup || !l.getPopup()) return;
        var q=l.getLatLng(); if (Math.abs(q.lat-lat)<3e-5 && Math.abs(q.lng-lng)<3e-5) hit=l; });
      if (hit) hit.openPopup();
      else L.popup({maxWidth:300}).setLatLng([lat,lng]).setContent(\"<div class='wqcard'><div class='t'>\"+esc(name)+
             \"</div><div class='s'>This feature's layer is turned off – switch it on in the layers control for details.</div></div>\").openOn(map);
    }, 450);
  }
  function showArea(rings, popup){
    var ll = rings.map(function(r){ return arr(r[0]).map(function(x,i){ return [arr(r[1])[i], x]; }); });
    var poly = L.polygon(ll, {color:'#ff00aa', weight:3, dashArray:'6 4', fill:false, interactive:false}).addTo(map);
    map.closePopup(); map.fitBounds(poly.getBounds(), {padding:[40,40]});
    setTimeout(function(){ map.removeLayer(poly); }, 6000);
    if (popup) setTimeout(function(){ L.popup({maxWidth:420}).setLatLng(poly.getBounds().getCenter()).setContent(popup).openOn(map); }, 350);
  }
  // capture phase, so it also works inside popups (which stop click propagation)
  map.getContainer().addEventListener('click', function(e){
    var a = e.target.closest ? e.target.closest('a.wqgo') : null; if (!a) return;
    e.preventDefault(); e.stopPropagation();
    if (a.dataset.area){ var k=a.dataset.area.split(':'); var o=D[k[0]][+k[1]]; showArea(o.rings, o.popup); return; }
    goTo(+a.dataset.lat, +a.dataset.lng, a.textContent);
  }, true);
  // ---- tax parcels: live query of the County certified parcel layer (owner, acres, values)
  var pcl = null, nPin = 0;
  // County PARCELINFO (weekly). Returns the lot feature with .attributes = the lot record
  // (condo master if any) and .units = condominium unit records on the same lot.
  var PF = 'GIS_PARCELINFO_';
  function norm(t){
    var g = function(k){ var v = t[PF+k]; return (v==null || v==='') ? null : (typeof v === 'string' ? v.trim() : v); };
    var id = String(g('PARID') || t.PROD_PARCELS_PARCELID || '');
    var adr = g('ADDRESS'); if (adr) adr = adr.replace(/\\s+C\\d{6,}$/, '');   // drop condo-master code after the ZIP
    return { parid:id, cty_tmk:id.slice(0,8), owner:g('OWNER'), address:adr, acres:g('ACRES'),
             assessed:g('TOTAL_ASSESSED'), exempt:g('TOTAL_EXEMPTION'), taxable:g('TOTAL_TAXABLE'), exemptions:g('EXEMPTIONS'),
             yrblt:g('MAINYRBLT'), resla:g('TOTAL_RESLA'), rescount:g('RES_COUNT'), comla:g('TOTAL_COMLA'),
             condo:g('CONDONAME'), cpr:g('CPR') };
  }
  function parcelAt(lat,lng){
    var tol = 180/(256*Math.pow(2, map.getZoom()));   // ~½ pixel in degrees: lighter outlines when zoomed out
    var u = D.parcel_query+'?f=json&geometryType=esriGeometryPoint&inSR=4326&spatialRel=esriSpatialRelIntersects&outSR=4326'+
            '&returnGeometry=true&geometryPrecision=6&maxAllowableOffset='+tol.toPrecision(2)+'&outFields=PROD_PARCELS_PARCELID,'+
            ['PARID','OWNER','ADDRESS','ACRES','TOTAL_ASSESSED','TOTAL_EXEMPTION','TOTAL_TAXABLE','EXEMPTIONS','MAINYRBLT',
             'TOTAL_RESLA','RES_COUNT','TOTAL_COMLA','CONDONAME','CPR'].map(function(k){ return PF+k; }).join(',')+
            '&geometry='+lng+','+lat;
    return fetch(u).then(function(r){ return r.json(); }).then(function(j){
      var fs = j.features || []; if (!fs.length) return null;
      var recs = fs.map(function(f){ return norm(f.attributes); });
      var mi = recs.findIndex(function(a){ return /0000$/.test(a.parid); }); if (mi < 0) mi = 0;
      var units = recs.filter(function(a, i){ return i !== mi; }).sort(function(x, y){ return x.parid < y.parid ? -1 : 1; });
      return { geometry: fs[mi].geometry, attributes: recs[mi], units: units };
    });
  }
  function money(v){ return (v==null) ? '–' : '$'+Number(v).toLocaleString('en-US'); }
  function tmkOf(a){ var d = a.parid; if (d.length < 12) return d;
    return '(2) '+d[0]+'-'+d[1]+'-'+d.slice(2,5)+':'+d.slice(5,8)+(d.slice(8)==='0000' ? '' : '-'+d.slice(8)); }
  function qpub(a){ return a.parid ? 'https://qpublic.schneidercorp.com/Application.aspx?AppID=1029&PageTypeID=4&KeyValue='+a.parid : null; }
  // ---- postal (site) addresses on a parcel: County Site Address Points, PARCELID = County TMK + 4-digit unit
  var nAddr = 0;
  function addrSpan(a){ var id = 'wqaddr' + (++nAddr); setTimeout(function(){ fillAddress(a, id); }, 0);
    return \"<br>Address: <span id='\"+id+\"'>looking up…</span>\"; }
  function fillAddress(a, id){
    if (!a.cty_tmk) { var e0=document.getElementById(id); if (e0) e0.textContent='none on file'; return; }
    var u = D.address_query+'?f=json&returnGeometry=false&resultRecordCount=200'+
            '&outFields=FULLADDR,UNITTYPE,UNITID,CITY,POSTALCODE,STATUS'+
            '&where='+encodeURIComponent(\"PARCELID LIKE '\"+a.cty_tmk+\"%'\");
    fetch(u).then(function(r){ return r.json(); }).then(function(j){
      var el = document.getElementById(id); if (!el) return;
      var seen = {}, out = [];
      (j.features||[]).forEach(function(f){ var t=f.attributes;
        if (t.STATUS && /retired|inactive|historic/i.test(t.STATUS)) return;
        var line = [t.FULLADDR, (t.UNITTYPE||t.UNITID) ? [t.UNITTYPE,t.UNITID].filter(Boolean).join(' ') : null]
                     .filter(Boolean).join(', ') + ', ' + [t.CITY, 'HI', t.POSTALCODE].filter(Boolean).join(' ');
        if (!seen[line]) { seen[line]=1; out.push(line); } });
      if (!out.length) { el.textContent = 'none on file (County site-address points)'; return; }
      el.innerHTML = '<b>' + out.slice(0,3).map(esc).join('</b><br><b>') + '</b>' +
                     (out.length > 3 ? '<br>…and ' + (out.length-3) + ' more addresses on this parcel' : '');
    }).catch(function(){ var el=document.getElementById(id); if (el) el.textContent='address lookup needs internet access'; });
  }
  function parcelHtml(f, links){
    var a = f.attributes, u = f.units || [], h = '<b>'+esc(tmkOf(a))+'</b>';
    if (a.condo || u.length) h += ' · condominium'+(a.condo ? ' <b>'+esc(a.condo)+'</b>' : '')+(u.length ? ' ('+u.length+' units)' : '');
    // address: RPAD situs address; if it has none, fall back to County site-address points (lists every address on the lot)
    h += a.address ? '<br>Address: <b>'+esc(a.address)+'</b>' : (links ? addrSpan(a) : '');
    h += '<br>Owner: <b>'+esc(a.owner||'not listed')+'</b>';
    var v = []; if (a.acres!=null) v.push(a.acres+' acres');
    v.push('assessed '+money(a.assessed)+(a.exempt ? ', taxable '+money(a.taxable) : ''));
    h += '<br>'+v.join(' · ');
    if (a.exemptions) h += '<br>Exemptions: '+esc(a.exemptions.replace(/,/g, ', '));
    var b = []; if (a.yrblt) b.push('built '+a.yrblt); if (a.resla) b.push(Number(a.resla).toLocaleString('en-US')+' sq ft living');
    if (a.rescount > 1) b.push(a.rescount+' dwellings'); if (a.comla) b.push(Number(a.comla).toLocaleString('en-US')+' sq ft commercial');
    if (b.length) h += '<br>Buildings: '+b.join(', ');
    if (u.length){
      var tot = u.reduce(function(s, x){ return s + (x.assessed||0); }, 0);
      h += '<br>Units assessed together: '+money(tot);
      if (links){
        var n = 8;
        h += \"<div style='margin-top:3px'>\"+u.slice(0, n).map(function(x){
          var unit = x.address ? x.address.replace(/^.*\\d{5}\\s*/, '') : x.parid.slice(8);
          return \"<a href='\"+qpub(x)+\"' target='_blank'>Unit \"+esc(unit || x.parid.slice(8))+'</a> – '+esc(x.owner||'')+' – '+money(x.assessed);
        }).join('<br>')+(u.length > n ? '<br>…and '+(u.length-n)+' more units (see qPublic)' : '')+'</div>';
      }
    }
    if (links && qpub(a)) h += \"<br><a href='\"+qpub(a)+\"' target='_blank'>County property record (qPublic)</a>\";
    return h;
  }
  function ringsLL(g){ return g.rings.map(function(r){ return r.map(function(c){ return [c[1],c[0]]; }); }); }
  function ringsXY(g){ return g.rings.map(function(r){ return [r.map(function(c){return c[0];}), r.map(function(c){return c[1];})]; }); }
  function parcel(p){
    parcelAt(p.lat,p.lng).then(function(f){
      var el = document.getElementById(p.pid); if (!el) return;
      if (!f){ el.textContent = 'no parcel at this point'; return; }
      el.innerHTML = parcelHtml(f, true) +
        \"<div class='ref'>County of Maui RPAD parcel info (updated weekly)</div>\";
      if (pcl) map.removeLayer(pcl);
      pcl = L.polygon(ringsLL(f.geometry), {color:'#ff00aa', weight:2, fill:false, interactive:false, pane:'parcels'}).addTo(map);
    }).catch(function(){ var el=document.getElementById(p.pid); if (el) el.textContent='parcel lookup needs internet access'; });
  }

  // ---- hover tooltip over tax parcels (while the parcel layer is on, at any zoom)
  var parcelsOn = false, hov = null, hovPoly = null, hovTT = null, hovTimer = null, hovReq = 0;
  map.on('overlayadd', function(e){ if (e.name === D.parcel_group) parcelsOn = true; });
  map.on('overlayremove', function(e){ if (e.name === D.parcel_group){ parcelsOn = false; hideHover(); } });
  function hideHover(){
    clearTimeout(hovTimer); hovReq++;
    if (hovTT){ map.closeTooltip(hovTT); hovTT = null; }
    if (hovPoly){ map.removeLayer(hovPoly); hovPoly = null; }
    hov = null;
  }
  // Parcels are the top layer: while they are on (any zoom), the hover labels
  // and click popups of area polygons (water systems, wellhead zones, aquifers,
  // sewer areas) give way to the parcel. Points and lines keep priority.
  function parcelMode(){ return parcelsOn; }
  function isArea(l){ return l instanceof L.Polygon; }
  var openTT = [], mapClickAt = 0;
  map.on('tooltipopen', function(e){
    var t = e.tooltip;
    if (parcelMode() && isArea(t._source)){ setTimeout(function(){ if (t._source) t._source.closeTooltip(); }, 0); return; }
    if (t !== hovTT && openTT.indexOf(t) < 0) openTT.push(t);
  });
  map.on('tooltipclose', function(e){ var i = openTT.indexOf(e.tooltip); if (i >= 0) openTT.splice(i, 1); });
  map.getContainer().addEventListener('click', function(e){
    if (!(e.target.closest && e.target.closest('.leaflet-popup, .leaflet-control'))) mapClickAt = Date.now(); }, true);
  function otherTooltip(){ return openTT.some(function(t){ return t !== hovTT && !isArea(t._source); }); }
  map.on('mousemove', function(e){
    if (!parcelMode() || otherTooltip()){ hideHover(); return; }
    var ll = e.latlng;
    if (hov && inside(ll.lat, ll.lng, hov.rings)){ if (hovTT) hovTT.setLatLng(ll); return; }
    clearTimeout(hovTimer);
    hovTimer = setTimeout(function(){
      var req = ++hovReq;
      parcelAt(ll.lat, ll.lng).then(function(f){
        if (req !== hovReq || !parcelsOn) return;
        if (hovTT){ map.closeTooltip(hovTT); hovTT = null; }
        if (hovPoly){ map.removeLayer(hovPoly); hovPoly = null; }
        if (!f){ hov = null; return; }
        hov = {rings: ringsXY(f.geometry), f: f};
        hovPoly = L.polygon(ringsLL(f.geometry), {color:'#ffd400', weight:3, fill:false, interactive:false, pane:'parcels'}).addTo(map);
        hovTT = L.tooltip({className:'wqparcel-tt', direction:'top', offset:[0,-10], opacity:0.97})
          .setLatLng(ll).setContent(\"<div class='wqcard'><div class='t'>Tax parcel</div>\"+parcelHtml(f, false)+
            \"<div class='hint'>Click to freeze (qPublic link) · click & hold for the full water report</div></div>\");
        map.openTooltip(hovTT);
      }).catch(function(){});
    }, 220);
  });
  map.on('mouseout zoomstart', hideHover);

  // ---- click a lot (parcel layer on) to freeze its details in a popup with the qPublic link
  var lastPopupAt = 0, frozen = null;
  map.on('popupopen', function(e){
    var src = e.popup._source;
    if (parcelMode() && isArea(src) && Date.now() - mapClickAt < 60){   // area popup from a map click: the parcel wins
      // the area's click handler stopped the event, so the map never saw the click: do the parcel here
      setTimeout(function(){ map.closePopup(e.popup); parcelClick(e.popup.getLatLng()); }, 0); return; }
    lastPopupAt = Date.now();
  });
  function freezeParcel(f, ll){
    hideHover();
    if (frozen) map.removeLayer(frozen);
    frozen = L.polygon(ringsLL(f.geometry), {color:'#ff00aa', weight:3, fill:false, interactive:false, pane:'parcels'}).addTo(map);
    var html = \"<div class='wqcard'><div class='t'>Tax parcel</div>\"+parcelHtml(f, true)+
      \"<div class='ref'>County of Maui RPAD parcel info (updated weekly)</div>\"+
      \"<div class='hint'><a href='#' class='wqpin' data-lat='\"+ll.lat+\"' data-lng='\"+ll.lng+\"'>Show water report for this spot</a></div></div>\";
    var pop = L.popup({maxWidth:380}).setLatLng(ll).setContent(html).openOn(map);
    pop.on('remove', function(){ if (frozen){ map.removeLayer(frozen); frozen = null; } });
  }
  map.on('click', function(e){
    // skip if the click belonged to another feature (its popup just opened) or the parcel layer is off
    if (!parcelMode() || Date.now() - lastPopupAt < 80 || otherTooltip()) return;
    parcelClick(e.latlng);
  });
  function parcelClick(ll){
    if (hov && hov.f && inside(ll.lat, ll.lng, hov.rings)) { freezeParcel(hov.f, ll); return; }
    parcelAt(ll.lat, ll.lng).then(function(f){ if (f) freezeParcel(f, ll); }).catch(function(){});
  }
  map.getContainer().addEventListener('click', function(e){
    var a = e.target.closest ? e.target.closest('a.wqpin') : null; if (!a) return;
    e.preventDefault(); e.stopPropagation();
    show({lat:+a.dataset.lat, lng:+a.dataset.lng, label:'Selected parcel'}, true);
  }, true);

  function show(p, keepView){
    if (marker) map.removeLayer(marker);
    if (pcl) { map.removeLayer(pcl); pcl = null; }
    p.pid = 'wqparcel' + (++nPin);
    marker = L.circleMarker([p.lat,p.lng], {radius:9, color:'#000', weight:3, fillColor:'#ffd400', fillOpacity:1})
      .addTo(map).bindPopup(report(p), {maxWidth:420});
    marker.on('popupopen', function(){ parcel(p); });
    if (!keepView) map.setView([p.lat,p.lng], Math.max(map.getZoom(), 14));
    marker.openPopup();
  }

  // ---- click & hold (or right-click / long-press on touch) anywhere to drop a pin
  var holdT = null, holdAt = null, swallowClick = false;
  function cancelHold(){ if (holdT){ clearTimeout(holdT); holdT = null; } }
  function dropPin(ll){
    swallowClick = true; setTimeout(function(){ swallowClick = false; }, 800);
    show({lat:ll.lat, lng:ll.lng, label:'Dropped pin'}, true);
  }
  map.on('mousedown', function(e){
    if (e.originalEvent && e.originalEvent.button !== 0) return;
    cancelHold(); holdAt = e.containerPoint;
    holdT = setTimeout(function(){ holdT = null; dropPin(e.latlng); }, 600);
  });
  map.on('mousemove', function(e){ if (holdT && holdAt && e.containerPoint.distanceTo(holdAt) > 6) cancelHold(); });
  map.on('mouseup dragstart zoomstart movestart', cancelHold);
  map.on('contextmenu', function(e){ cancelHold(); dropPin(e.latlng); });
  // the click that ends a hold must not also open the popup of whatever is under the pointer
  map.getContainer().addEventListener('click', function(e){
    if (swallowClick){ swallowClick = false; e.stopPropagation(); e.preventDefault(); } }, true);

  var Ctl = L.Control.extend({ options:{position:'topleft'}, onAdd:function(){
    var d = L.DomUtil.create('div','wqsearch');
    d.innerHTML = \"<input type='text' placeholder='Address or GPS (20.889, -156.474)'><button>Go</button><div class='res'></div><div class='msg'></div>\";
    L.DomEvent.disableClickPropagation(d); L.DomEvent.disableScrollPropagation(d);
    var inp=d.querySelector('input'), res=d.querySelector('.res'), msg=d.querySelector('.msg');
    function list(c){ res.innerHTML=''; c.forEach(function(r){ var e=document.createElement('div'); e.textContent=r.label;
      e.onclick=function(){ res.innerHTML=''; show(r); }; res.appendChild(e); }); }
    function go(){
      var q=inp.value.trim(); res.innerHTML=''; msg.textContent=''; if(!q) return;
      var c=parseCoords(q); if(c){ show(c); return; }
      msg.textContent='Searching…';
      var b=D.bbox, ext=b.join(',');
      var esri='https://geocode.arcgis.com/arcgis/rest/services/World/GeocodeServer/findAddressCandidates?f=json&maxLocations=5&outFields=Match_addr'+
               '&searchExtent='+ext+'&location=-156.33,20.80&SingleLine='+encodeURIComponent(q);
      fetch(esri).then(function(r){return r.json();}).then(function(j){
        var c=(j.candidates||[]).filter(function(k){return k.score>=70;}).map(function(k){return {lat:k.location.y,lng:k.location.x,label:k.address};});
        if(c.length) return c;
        var nom='https://nominatim.openstreetmap.org/search?format=json&limit=5&bounded=1&viewbox='+b[0]+','+b[3]+','+b[2]+','+b[1]+'&q='+encodeURIComponent(q);
        return fetch(nom).then(function(r){return r.json();}).then(function(a){ return a.map(function(k){return {lat:+k.lat,lng:+k.lon,label:k.display_name};}); });
      }).then(function(c){
        msg.textContent = c.length ? '' : 'No match on Maui. Try a fuller address, or GPS like 20.889, -156.474';
        if(c.length){ show(c[0]); if(c.length>1) list(c.slice(1)); }
      }).catch(function(){ msg.textContent='Address search needs internet access. GPS coordinates work offline.'; });
    }
    d.querySelector('button').onclick=go;
    inp.addEventListener('keydown', function(e){ if(e.key==='Enter') go(); });
    return d; } });
  new Ctl().addTo(map);
  // parcel lines are drawn grey for light maps: brighten them over imagery
  function baseDark(name){ L.DomUtil[name === 'Imagery' ? 'addClass' : 'removeClass'](map.getContainer(), 'wq-imagery'); }
  map.on('baselayerchange', function(e){ baseDark(e.name); });
  baseDark('Imagery');
  // search box first in the top-left corner, zoom buttons underneath
  if (map.zoomControl){ map.removeControl(map.zoomControl); map.addControl(map.zoomControl); }
}"
m <- onRender(m, search_js, data = search_data)


# ── 10. Save outputs ─────────────────────────────────────────────────────────

if (!nzchar(Sys.getenv("RSTUDIO_PANDOC"))) {
  rs <- list.files("/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools", "^pandoc$", recursive = TRUE, full.names = TRUE)
  if (length(rs)) Sys.setenv(RSTUDIO_PANDOC = dirname(rs[1]))
}
self <- nzchar(Sys.which("pandoc")) || nzchar(Sys.getenv("RSTUDIO_PANDOC"))
saveWidget(m, out_html, selfcontained = self, title = "Maui water: sources, treatment, distribution, wastewater")
if (self) unlink(sub("\\.html$", "_files", out_html), recursive = TRUE) else
  message("pandoc not found: map saved with a _files folder alongside it.")

# Tables
fwrite(sources, file.path(data_dir, "sources.csv"))
fwrite(merge(facts, sources[, .(src_id = id, short, url)], by = "src_id", all.x = TRUE)[order(fid)],
       file.path(data_dir, "facts.csv"))
fwrite(wells[, .(Well_ID, Well_Name, Spud_Date, Latitude, Longitude, dws_source = dws, aquifer, sector,
                 sustainable_yield_mgd = sy, dws_system)], file.path(data_dir, "maui_wells_classified.csv"))
fwrite(wwtp[, .(wwtp_name, type, owner_type, permit, uic_num, injection_permit = injection, lat_dd, long_dd)],
       file.path(data_dir, "maui_wastewater_plants.csv"))

# SOURCES.md
md <- c("# Maui water map – sources", "",
        paste0("Generated by Scripts/maui_water_map.R on ", Sys.Date(), ". Facts checked ", checked_on, "."), "",
        "Every fact on the map is a row in facts.csv (source id, PDF page, locator).", "")
for (k in c("document", "news", "regulation", "dataset", "map")) {
  s <- sources[kind == k]
  if (!nrow(s)) next
  md <- c(md, paste0("## ", c(document = "Documents", news = "News reports", regulation = "Regulations",
                                dataset = "GIS datasets", map = "Existing maps found")[k]), "",
          sprintf("- **%s** – %s. %s, %s. <%s>%s", s$short, s$title, s$publisher, s$date, s$url,
                  ifelse(s$local, paste0(" (local copy: source_documents/", s$file, ")"), "")), "")
}
writeLines(md, file.path(data_dir, "SOURCES.md"))

message("Map:     ", out_html)
message("Sources: ", file.path(data_dir, "SOURCES.md"))
m
