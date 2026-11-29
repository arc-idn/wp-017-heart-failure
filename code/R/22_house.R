# Step 22. House look of the exhibits. A chart has no title, subtitle or source line of its own, because the caption of the exhibit carries title, unit, limit and
# source: labs() and plot_annotation() keep the axis labels and the titles of the panels of a multi-panel figure and hand the title, the subtitle and the source
# line of the whole figure to cap_fig(), which builds the caption after the chart is drawn. The data of a chart or a table are shown with English labels (the
# companion tables in outputs/tables keep the labels of the earlier editions, so every number can be compared with them). Reads nothing; writes nothing.

# ---- English display labels (the engine writes Indonesian category labels; province names and other proper nouns stay as they are) ------------------
EN_LEVEL <- c(
  "Laki-laki" = "Male", "Perempuan" = "Female", "Kelas I" = "Class I", "Kelas II" = "Class II", "Kelas III" = "Class III", "Tidak diketahui" = "Unknown",
  "Bukan Pekerja" = "Non-worker (BP)", "PPU" = "Formal-sector employee (PPU)", "PBPU (Mandiri)" = "Informal self-paying (PBPU)",
  "PBI APBN" = "Subsidised, central (PBI APBN)", "PBI APBD" = "Subsidised, regional (PBI APBD)",
  "PBI (Disubsidi)" = "PBI (subsidised)", "PBI (disubsidi)" = "PBI (subsidised)", "Non-PBI" = "Non-PBI",
  "Jawa" = "Java", "Sumatera" = "Sumatra", "Bali-Nusra" = "Bali and Nusa Tenggara", "Maluku-Papua" = "Maluku and Papua", "Kalimantan" = "Kalimantan", "Sulawesi" = "Sulawesi",
  "2 Ringan" = "2 Mild", "3 Sedang" = "3 Moderate", "4 Berat" = "4 Severe", "9 Lainnya" = "9 Other",
  "1 Ringan" = "1 Mild", "2 Sedang" = "2 Moderate", "3 Berat" = "3 Severe", "9 Paket lain" = "9 Other package",
  "RJ" = "Outpatient", "RI" = "Inpatient", "Rawat Jalan" = "Outpatient", "Rawat Inap" = "Inpatient",
  "GJ sistolik (I50.0)" = "Systolic (I50.0)", "GJ diastolik (I50.1)" = "Diastolic (I50.1)", "GJ hipertensif (I11/I13)" = "Hypertensive (I11, I13)",
  "GJ tak dirinci (I50.9)" = "Unspecified (I50.9)",
  "RS Kelas A" = "Hospital class A", "RS Kelas B" = "Hospital class B", "RS Kelas C" = "Hospital class C", "RS Kelas D" = "Hospital class D",
  "RS Khusus" = "Specialty hospital", "Klinik" = "Clinic", "Lainnya/Missing" = "Other or missing", "Lainnya" = "Other", "Publik" = "Public", "Swasta" = "Private",
  "Pernah rawat inap" = "Ever inpatient", "Hanya rawat jalan FKRTL" = "Hospital outpatient only", "Rawat jalan FKRTL saja" = "Hospital outpatient only",
  "Semua pasien GJ terlayani" = "All patients served", "Populasi JKN umum" = "All JKN members",
  "Rumah Sakit" = "Hospital", "Puskesmas" = "Community health centre", "Klinik Pratama" = "Primary clinic", "Dokter Umum" = "General practitioner",
  "Klinik Utama" = "Main clinic", "Apotik" = "Pharmacy", "Dokter Gigi" = "Dentist", "Laboratorium" = "Laboratory", "Pemerintah" = "Government",
  "Hipertensi (I10-15)" = "Hypertension (I10-15)", "Penyakit Jantung Iskemik (I20-25)" = "Ischaemic heart disease (I20-25)", "Diabetes (E10-14)" = "Diabetes (E10-14)",
  "Penyakit Ginjal Kronik (N17-19)" = "Chronic kidney disease (N17-19)", "Fibrilasi Atrium (I48)" = "Atrial fibrillation (I48)", "Stroke (I60-69)" = "Stroke (I60-69)",
  "PPOK/Asma (J40-44)" = "COPD and asthma (J40-44)", "Dislipidemia (E78)" = "Dyslipidaemia (E78)",
  "Dengan perawatan intensif" = "With intensive care", "Tanpa perawatan intensif" = "Without intensive care",
  "Dengan perawatan intensif (ICU/ICCU)" = "With intensive care (ICU or ICCU)",
  "FKL15A diagnosis utama (I50)" = "Main diagnosis (FKL15A, I50)", "GJ diagnosis utama (FKL15A I50)" = "Main diagnosis (FKL15A, I50)",
  "GJ via SDX/hipertensif saja (utama bukan I50)" = "Secondary diagnosis or hypertensive code only (main diagnosis not I50)",
  "GJ hanya diagnosis sekunder (SDX/hipertensif)" = "Secondary diagnosis or hypertensive code only (SDX)",
  "Hanya Z09 administratif (dikeluarkan)" = "Administrative code Z09 only (excluded)",
  "Pasien gagal jantung terlayani (FKRTL)" = "Patients served (hospital claims)", "Pernah kontak rawat jalan (RJ)" = "Any hospital outpatient contact",
  "Tindak lanjut RJ berkelanjutan (>=2 kunjungan RJ)" = "Sustained outpatient follow-up (2 or more visits)",
  "Pernah rawat inap (dekompensasi)" = "Ever admitted (decompensation)",
  "Rawat inap berulang (>=2 episode inap, dekompensasi berulang)" = "Repeat admission (2 or more episodes)",
  "(lihat ICD-10)" = "(see ICD-10)", "(nama tidak tersedia)" = "(name not available)",
  "Gagal jantung (heart failure)" = "Heart failure", "Pemeriksaan tindak lanjut" = "Follow-up examination", "Penyakit jantung iskemik kronik" = "Chronic ischaemic heart disease",
  "Penyakit jantung hipertensif" = "Hypertensive heart disease", "Diabetes melitus tipe 2" = "Type 2 diabetes mellitus", "Penyakit ginjal kronik" = "Chronic kidney disease",
  "Angina pektoris" = "Angina pectoris", "Infark miokard akut" = "Acute myocardial infarction", "Nyeri tenggorokan & dada" = "Pain in throat and chest",
  "Penyakit paru obstruktif kronik lain" = "Other chronic obstructive pulmonary disease", "Fibrilasi & flutter atrium" = "Atrial fibrillation and flutter",
  "Hipertensi esensial (primer)" = "Essential (primary) hypertension", "Penyakit jantung & ginjal hipertensif" = "Hypertensive heart and kidney disease",
  "Aritmia jantung lain" = "Other cardiac arrhythmias", "Takikardia paroksismal" = "Paroxysmal tachycardia", "Kardiomiopati" = "Cardiomyopathy",
  "Penyakit Kronis Kecil Lain-Lain" = "Other minor chronic conditions", "Penyakit Kronis Kecil Lainlain" = "Other minor chronic conditions (second spelling)",
  "Penyakit Kronis Besar Lain-Lain" = "Other major chronic conditions", "Prosedur Ekokardiografi" = "Echocardiography procedure",
  "Konsultasi Atau Pemeriksaan Lain-Lain" = "Other consultation or examination",
  "Gagal Jantung Kongestif Dan Kondisi Jantung Lain-Lain" = "Congestive heart failure and other heart conditions",
  "Kegagalan Jantung Ringan" = "Heart failure, mild", "Kegagalan Jantung Sedang" = "Heart failure, moderate", "Kegagalan Jantung Berat" = "Heart failure, severe",
  "Prosedur Dialisis" = "Dialysis procedure", "Prosedur Therapi Fisik Dan Prosedur Kecil Muskuloskletal" = "Physical therapy and minor musculoskeletal procedures",
  "Prosedur Ultrasound Lain-Lain" = "Other ultrasound procedures"
)
EN_COL <- c("Jenis Kelamin" = "Sex", "Kelas Rawat" = "Ward class", "Kelompok Usia" = "Age group", "Pulau" = "Island", "Segmentasi" = "Segment",
            "Nilai" = "Value", "Indikator" = "Indicator", "Jalur definisi" = "Diagnosis pathway")
en_vec <- function(x) {
  x <- as.character(x)
  hit <- x %in% names(EN_LEVEL)
  x[hit] <- unname(EN_LEVEL[x[hit]])
  pre <- !hit & grepl("^[A-Z][0-9]{2}: ", x)                       # a "code: name" label
  if (any(pre)) {
    nm <- sub("^[A-Z][0-9]{2}: ", "", x[pre]); h2 <- nm %in% names(EN_LEVEL); nm[h2] <- unname(EN_LEVEL[nm[h2]])
    x[pre] <- paste0(substr(x[pre], 1, 5), nm)
  }
  x
}
en_df <- function(d) {
  if (!is.data.frame(d)) return(d)
  for (j in seq_along(d)) {
    v <- d[[j]]
    if (is.factor(v)) { lv <- levels(v); nl <- en_vec(lv); if (!identical(lv, nl)) d[[j]] <- factor(en_vec(as.character(v)), levels = unique(nl)) }
    else if (is.character(v)) d[[j]] <- clean_txt(en_vec(v))
  }
  nm <- names(d); hit <- nm %in% names(EN_COL); nm[hit] <- unname(EN_COL[nm[hit]])
  hit2 <- !hit & nm %in% names(EN_LEVEL); nm[hit2] <- unname(EN_LEVEL[nm[hit2]])
  names(d) <- clean_txt(nm)
  d
}
ICDLAB$disease <- en_vec(ICDLAB$disease)

# ---- charts and tables drawn with the English labels --------------------------------------------------------------------------------------
# value labels sit beyond the bars, so the drawing area is not clipped and the theme leaves room on the right of each panel
ggplot <- function(data = NULL, mapping = ggplot2::aes(), ...) ggplot2::ggplot(data = if (is.data.frame(data)) en_df(data) else data, mapping = mapping, ...) + ggplot2::coord_cartesian(clip = "off")
th <- function(b = 10) theme_arc(b) + ggplot2::theme(plot.margin = ggplot2::margin(6, 48, 6, 6))
.en_values <- function(values) { if (!is.null(names(values))) names(values) <- en_vec(names(values)); values }
scale_fill_manual <- function(..., values) ggplot2::scale_fill_manual(..., values = .en_values(values))
scale_colour_manual <- function(..., values) ggplot2::scale_colour_manual(..., values = .en_values(values))
scale_color_manual <- scale_colour_manual
gt_en <- function(data = NULL, ...) gt::gt(en_df(data), ...)

# ---- number of an earlier exhibit -> its number in this paper (data/exhibit_numbers.csv, written when the paper is assembled) ------------------------
.XN <- if (file.exists("data/exhibit_numbers.csv")) read.csv("data/exhibit_numbers.csv", stringsAsFactors = FALSE) else data.frame(old = character(), label = character(), number = character())
xref <- function(x, mode = c("caption", "note")) {
  mode <- match.arg(mode)
  if (!length(x) || is.na(x) || !nrow(.XN)) return(x)
  m <- gregexpr("\\b(Figures?|Tables?) ([A-Z]\\.[0-9]+[a-z]?)\\b", x)
  if (m[[1]][1] == -1) return(x)
  hits <- regmatches(x, m)[[1]]
  for (h in unique(hits)) {
    key <- sub("^Figures", "Figure", sub("^Tables", "Table", h))
    i <- match(key, .XN$old)
    if (!is.na(i)) x <- gsub(h, if (mode == "caption") paste0("@", .XN$label[i]) else .XN$number[i], x, fixed = TRUE)
  }
  x
}
# sentences that only point to the figure beside a table ("Source as Figure J.5b.") become one plain statement
.src_as <- function(x) gsub("Source as (Figures?|Tables?) [A-Z0-9a-z., and]+?\\.(?= |$)", "Source: as the companion exhibit.", x, perl = TRUE)
tab_source_note <- function(data, source_note, ...) {
  s <- if (inherits(source_note, "from_markdown")) as.character(source_note) else as.character(source_note)
  s <- xref(clean_txt(.src_as(s)), "note")
  gt::tab_source_note(data, gt::md(s), ...)
}

# ---- the title, subtitle and source line of a figure go to its caption (cap_fig) --------------------------------------------------------
.CAP <- new.env()
.CAP$title <- NULL; .CAP$subtitle <- NULL; .CAP$caption <- NULL
.flat <- function(x) trimws(gsub("[[:space:]]+", " ", paste(x, collapse = " ")))
labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) {
  whole <- !is.null(title) && (!is.null(subtitle) || any(grepl("Unit:|^Figure [A-Z]", title)))
  if (whole) { .CAP$title <- title; .CAP$subtitle <- subtitle; .CAP$caption <- caption
    return(ggplot2::labs(...)) }
  if (!is.null(caption) && is.null(title)) .CAP$caption <- caption
  ggplot2::labs(..., title = title)
}
plot_annotation <- function(..., title = NULL, subtitle = NULL, caption = NULL) {
  .CAP$title <- title; .CAP$subtitle <- subtitle; .CAP$caption <- caption
  patchwork::plot_annotation(...)
}
# internal names and the language of the earlier editions that must not reach the reader (work codes, file names, the word "report" for this paper)
clean_txt <- function(x) {
  x <- gsub("NCD-E-20 Cardiometabolic Care 70-70-70 District Index, published survival estimates \\(analysis output [a-z0-9_]+\\)", "the Cardiometabolic Care analysis, published survival estimates", x)
  x <- gsub("NCD-E-20 patient-flow analysis \\(analysis output [a-z0-9_]+\\)", "the patient-flow analysis of the Cardiometabolic Care analysis", x)
  x <- gsub("NCD-E-20 Cardiometabolic Care 70-70-70 District Index", "the Cardiometabolic Care analysis", x, fixed = TRUE)
  x <- gsub(" \\(analysis output [a-z0-9_]+\\)", "", x)
  x <- gsub("cardiovascular outcome engine \\([a-z0-9_.]+\\)", "cardiovascular outcome analysis", x)
  x <- gsub("cardiovascular outcome engine", "cardiovascular outcome analysis", x, fixed = TRUE)
  x <- gsub(" \\(R/[0-9a-z_]+\\.R( section [0-9]+)?\\)", "", x)
  x <- gsub("R/03_outcomes.R", "the code of this paper", x, fixed = TRUE)
  x <- gsub(" \\(rujuk lanjut\\)", "", x)
  x <- gsub("NCD-E-20 c09, c10, c07b", "Cardiometabolic Care analysis: survival, return to care and patient flow", x, fixed = TRUE)
  x <- gsub("NCD-E-20 c09", "Cardiometabolic Care analysis, survival", x, fixed = TRUE); x <- gsub("NCD-E-20 c10", "Cardiometabolic Care analysis, return to care", x, fixed = TRUE)
  x <- gsub("NCD-E-20 c07b", "Cardiometabolic Care analysis, patient flow", x, fixed = TRUE)
  x <- gsub("NCD-E-20", "the Cardiometabolic Care analysis", x, fixed = TRUE)
  x <- gsub("the engine divides", "the cardiovascular outcome analysis divides", x, fixed = TRUE); x <- gsub("the engine's", "the cardiovascular outcome analysis's", x, fixed = TRUE)
  x <- gsub("report focus", "focus of the paper", x, fixed = TRUE)
  x <- gsub("this report's", "this paper's", x, fixed = TRUE); x <- gsub("this report", "this paper", x, fixed = TRUE); x <- gsub("This report", "This paper", x, fixed = TRUE)
  x <- gsub(" \\((A2|E3|I3|I4|I5|I6)\\)", "", x)
  x <- gsub(" | patient-based analysis 2017-2024 (member-link)", "", x, fixed = TRUE); x <- gsub(" | most recent year, most policy-relevant", "", x, fixed = TRUE)
  x <- gsub("automatic check; FLAG = needs review", "a FLAG marks a check that fails", x, fixed = TRUE)
  x <- gsub("genm (regular members)", "all regular members", x, fixed = TRUE); x <- gsub(" (denominator genm)", "", x, fixed = TRUE)
  x <- gsub("provincial general JKN members (genm)", "provincial JKN members", x, fixed = TRUE); x <- gsub("general JKN members of the same segment (genm)", "JKN members of the same segment", x, fixed = TRUE)
  x
}
# overrides of a subtitle that stated a cause or an interpretation: label of the exhibit -> description of the data (Appendix A.3 lists them)
CAP_SUB <- list()
CAP_TTL <- list()
cap_fig <- function() {
  lab <- tryCatch(knitr::opts_current$get("label"), error = function(e) NULL); if (!is.null(lab)) lab <- sub("^(fig|tbl)-", "", lab)
  ttl <- .flat(.CAP$title); sub <- .flat(.CAP$subtitle); src <- .flat(.CAP$caption)
  if (!is.null(lab) && !is.null(CAP_SUB[[lab]])) { sub <- CAP_SUB[[lab]]; if (is.function(sub)) sub <- sub() }
  if (!is.null(lab) && !is.null(CAP_TTL[[lab]])) ttl <- CAP_TTL[[lab]]
  ttl <- sub("^(Figure|Map) [A-Z0-9.]+[a-z]?\\s*[|:]\\s*", "", ttl)
  unit <- ""
  if (grepl("\\s*·\\s*Unit:", ttl)) { unit <- sub("^.*·\\s*Unit:\\s*", "", ttl); ttl <- sub("\\s*·\\s*Unit:.*$", "", ttl) }
  ttl <- sub("[.]$", "", ttl)
  out <- paste0("**", ttl, ".**", if (nzchar(unit)) paste0(" Unit: ", unit, ".") else "", if (nzchar(sub)) paste0(" ", sub) else "", if (nzchar(src)) paste0(" ", src) else "")
  .CAP$title <- NULL; .CAP$subtitle <- NULL; .CAP$caption <- NULL
  xref(clean_txt(out), "caption")
}

# ---- the caption of a table is built from the title that its header carried in the earlier editions -------------------------------------------------
cap_tbl <- function(title, sub = NULL) {
  t <- .flat(title); unit <- ""
  if (grepl("\u00b7", t)) { unit <- sub("^.*\u00b7\\s*", "", t); t <- sub("\\s*\u00b7.*$", "", t) }
  t <- gsub("\\*\\*", "", t); t <- sub("^Tables? [A-Z0-9.]+[a-z]?\\s*[|:]\\s*", "", t); t <- sub("[.]$", "", t)
  unit <- gsub("%%", "%", sub("^_", "", sub("_$", "", unit)), fixed = TRUE); unit <- sub("[.]$", "", unit)
  out <- t
  if (nzchar(unit)) out <- paste0(out, ". ", if (grepl("^Unit:", unit)) unit else unit)
  if (!is.null(sub) && nzchar(.flat(sub))) out <- paste0(out, ". ", sub("[.]$", "", gsub("^_|_$", "", .flat(sub))))
  xref(clean_txt(paste0(gsub("%%", "%", out, fixed = TRUE), ".")), "caption")
}

# ---- subtitles that stated a cause, an interpretation or a recommendation in the earlier editions: now a description of the data (Appendix A.3) -------------------------
CAP_SUB <- list(
  "f-cardiac" = "Hospital claims of the whole sample by three-character code of the admission diagnosis, weighted; the codes shown are those for hypertension, ischaemic heart disease, arrhythmia and heart failure (I10 to I52).",
  "a-year" = "Weighted unique patients with at least one claim in the year, by subtype.",
  "a-rate" = "Weighted patients per year divided by the national number of JKN members (DJSN). The fall in 2020 and 2021 coincides with the pandemic years.",
  "a-inc" = "Patients with their first heart failure claim in the series in the given year, divided by the national number of JKN members. The series starts in 2015, so the first years count as new some patients served before.",
  "a-subtype" = "One subtype for each patient, in the order systolic (I50.0), diastolic (I50.1), hypertensive (I11, I13) and unspecified (I50.9); the ejection fraction is not recorded.",
  "a-cum" = "Patient-years served in each year and their running total across years. The cumulative line counts a patient again in every year served, so it does not count unique patients.",
  "a-year-age" = "Share of patients by age group in each year.",
  "a-pyr" = "Weighted unique patients by age group and sex.",
  "a-geo" = "Weighted unique patients by island group of residence.",
  "b-fktp" = function() paste0("A total of ", fmt(A$fktp_note$n), " contacts coded I50 in primary care over the ten years, sample counts. Contacts coded with hypertension, ischaemic heart disease or heart failure number ", fmt(A$fktp_cardiac$n), "."),
  "c-care-year" = "Weighted claims by care level and year.",
  "c-sev" = "Package severity of inpatient episodes (field FKL23): 2 mild, 3 moderate, 4 severe. Value 1 marks outpatient claims and does not occur in inpatient records.",
  "c-los-band" = function() paste0("Median stay (bars) with the interquartile range, in days. The overall median is ", A$los_overall$median_los, " days."),
  "c-los-year-fig" = "Mean days of stay per inpatient episode by year.",
  "c-kelas" = "Class of the treating hospital (field FKL09).",
  "d-ref" = "Type of facility named as the referrer of the inpatient episode.",
  "d-reftrend" = "Share of hospital claims that carry a referral number from primary care (field FKP02), by year; the field is partly recorded from 2018.",
  "e-desert" = "Weighted patients served per 1,000 weighted JKN members of the province, for the 12 provinces with the lowest rates.",
  "f-cfr-age" = function() paste0("Death in hospital as the discharge status (FKL14 equal to 3) per 100 inpatient episodes. Overall rate ", pc2(A$cfr_overall$cfr_pct), " (", fmt(A$cfr_overall$deaths), " deaths in ", fmt(A$cfr_overall$n_inp), " inpatient episodes)."),
  "f-cfr-sev" = "Death in hospital per 100 inpatient episodes by package severity (field FKL23).",
  "f-m30-age" = function() paste0("Overall ", pc2(A$mort30$m30_pct), " (", fmt(A$mort30$d30), " deaths within 30 days in ", fmt(A$mort30$n_inp), " episodes); deaths in hospital only, not standardised for age and sex."),
  "f-cfr-year" = "Deaths in hospital per 100 inpatient episodes of each year.",
  "f-readmit-age" = function() paste0("Share of discharges followed by a new inpatient admission of the same patient within 30 days, by age group. Overall ", pc1(A$readmit$readmit30_pct), " within 30 days and ", pc1(A$readmit$readmit90_pct), " within 90 days."),
  "g-comorb" = "Share of patients with the diagnosis on any hospital claim of 2015 to 2024, as admission or secondary diagnosis; a lower bound, because secondary diagnoses are incompletely coded.",
  "g-count" = "Number of five conditions per patient: hypertension, ischaemic heart disease, diabetes, chronic kidney disease and atrial fibrillation.",
  "h-cost-year" = "Verified amount (FKL48) multiplied by the weight PSTV15, in trillion rupiah, national projection.",
  "h-cost-age" = "Mean verified amount per hospital claim (FKL48), in rupiah, by age group.",
  "h-cost-island" = function() paste0("Verified amount over 2015 to 2024 by island group of residence, in billion rupiah, national projection; total ", fx(A$cost_total_bil / 1000, 1), " trillion rupiah."),
  "h-cbg" = "Claims (sample) by group of the INA-CBG payment scheme; the labels are English glosses of the names of the groups.",
  "h-pareto" = "Share of the total verified amount carried by the highest per cent of patients by total amount.",
  "i-seg" = "Weighted patients served divided by the weighted members of the segment, per 100,000. PBI members are those whose contribution the state pays, a proxy for low income.",
  "i-isl" = "Weighted patients served divided by the weighted members of the island group, per 100,000.",
  "i-prov" = "Weighted patients served per 100,000 weighted members of the province.",
  "hf-map" = "Weighted patients served per 100,000 weighted members of each province; a darker colour is a higher rate.",
  "i-seg-rate" = function() paste0("Weighted patients served per 1,000 weighted members of the segment. The self-paying segment (PBPU) is at ", fx(ICL$r_pbpu, 2), " per 1,000 and the mean of the two subsidised segments (PBI) at ", fx(mean(ES$per_1000[grepl("^PBI", ES$pbi)]), 2), "."),
  "i-ci" = "Concentration index of the served rate and of ever having been admitted. The segments are ranked from the poorest to the richest in a fixed order (PBI APBN, PBI APBD, PBPU, PPU, non-worker); a positive value means that the rate is concentrated in the better-off segments.",
  "star-casc" = "Patients served, patients with sustained outpatient follow-up, patients ever admitted and patients admitted repeatedly.",
  "star-rj" = "Number of outpatient visits per patient; two or more visits stand for sustained follow-up.",
  "star-ri" = "Number of inpatient episodes among the patients ever admitted; two or more episodes stand for repeat admission.",
  "star-decomp" = "Package of the inpatient episode: heart failure packages (mild, moderate, severe) and other packages, which are episodes of patients with heart failure that carry the package of another condition.",
  "star-icu-year" = "Episodes whose package description names intensive care, by year; a lower bound."
)
CAP_TTL <- list("h-cost-island" = "Cumulative Heart Failure Expenditure by Island Group, 2015-2024")
