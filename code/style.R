# Shared display style and data entry.
source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
suppressPackageStartupMessages({
  library(ggplot2); library(patchwork); library(ggtext); library(ggrepel)
})

P23_ROOT <- project
P23_EXPL <- explore
WL <- file.path(P23_ROOT, "output")
FIG <- file.path(WL, "figures"); TAB <- file.path(WL, "tables"); OUTP <- file.path(Sys.getenv("P23_WORKDIR"), "display")
SITAB <- file.path(TAB, "si")
ASSETS <- file.path(P23_ROOT, "code", "assets")   # fixed inputs of the display code (base plan of Fig. 1)
for (d in c(FIG, TAB, SITAB, OUTP)) dir.create(d, showWarnings = FALSE, recursive = TRUE)
OUTC <- function(a, f) readr::read_csv(file.path(P23_EXPL, a, "outcome", f),
                                       show_col_types = FALSE, guess_max = 5000)

mm2in <- function(mm) mm / 25.4
W1 <- mm2in(85); W2 <- mm2in(178)

okabe_ito <- c("#0072B2", "#E69F00", "#009E73", "#D55E00", "#56B4E9", "#CC79A7",
               "#F0E442", "#000000")

# Role colours are shared by every figure: caregivers orange, staff blue.
ROLE_COL <- c(Caregiver = "#E69F00", HCW = "#0072B2")
ROLE_LAB <- c(Caregiver = "Caregivers", HCW = "Staff")
OCC_COL <- c(Physician = "#009E73", Nurse = "#CC79A7")
HOSP_SHORT <- c("Chaoyang Second People's Hospital" = "Chaoyang",
                "Linyi Traditional Chinese Medicine Hospital" = "Linyi TCM",
                "Linyi People's Hospital" = "Linyi People's",
                "Shengjing Hospital of China Medical University" = "Shengjing",
                "Liaoning Provincial People's Hospital" = "Liaoning Provincial")
SRC_ORDER <- source_labels                       # the ten sources in questionnaire order
SRC_LAB <- c("Children crying", "Child/caregiver talk", "Staff–caregiver talk",
             "Television cartoons", "Phone/tablet playback", "Footsteps/trolleys",
             "Electronic paging", "Medical equipment", "HVAC/disinfection",
             "Outdoor environment")
FAM_LAB <- c(SA_human = "Human voices", SA_media = "Media playback",
             SA_operations = "Operational sounds", SA_outdoor = "Outdoor environment")
FAM_OF <- c(rep("Human voices", 3), rep("Media playback", 2), rep("Operational sounds", 4), "Outdoor environment")
ZONE3 <- c("Waiting", "Consultation", "Infusion")
ZONE4 <- c("Waiting", "Consultation", "Infusion", "Lounge")
ZONE3_LAB <- c(Waiting = "Waiting area", Consultation = "Consultation room", Infusion = "Infusion area", Lounge = "Staff lounge")
RESP_ORDER <- c("NAR_communication", "NAR_attention", "NAR_stress", "NAR_fatigue", "NAR_vocal", "NAR_headache", "SEA")
RESP_LAB <- c(NAR_communication = "Communication interference", NAR_attention = "Attention disturbance",
              NAR_stress = "Stress", NAR_fatigue = "Fatigue", NAR_vocal = "Vocal strain",
              NAR_headache = "Headache", SEA = "Overall annoyance")
ZONE11_SHORT <- c("Registration and Payment Area" = "Registration",
                  "Pharmacy Dispensing Area" = "Pharmacy",
                  "Waiting Area" = "Waiting",
                  "Infusion Area" = "Infusion",
                  "Single-Physician Consultation Room" = "Single consultation",
                  "Shared Consultation Room" = "Shared consultation",
                  "Blood Collection Room" = "Blood collection",
                  "Venipuncture Area" = "Venipuncture",
                  "Medication Preparation Room" = "Medication preparation",
                  "Entrance Hall" = "Entrance hall",
                  "Staff Lounge" = "Staff lounge")

theme_pub <- function(base_size = 9, axis_title_size = 10) {
  theme_classic(base_size = base_size, base_family = "Helvetica") %+replace%
    theme(axis.line = element_line(colour = "black", linewidth = 0.4),
          axis.ticks = element_line(colour = "black", linewidth = 0.35),
          axis.ticks.length = unit(0.10, "cm"),
          axis.title = element_text(size = axis_title_size),
          axis.title.y = element_text(size = axis_title_size, angle = 90, margin = margin(r = 4)),
          axis.title.x = element_text(size = axis_title_size, margin = margin(t = 3)),
          axis.text = element_text(size = base_size, colour = "black"),
          legend.text = element_text(size = base_size),
          legend.title = element_blank(),
          legend.key = element_blank(),
          legend.key.size = unit(0.35, "cm"),
          legend.background = element_blank(),
          legend.margin = margin(0, 0, 0, 0),
          panel.grid = element_blank(),
          plot.title = element_blank(),
          plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA),
          plot.tag = element_text(size = 10, face = "bold", family = "Helvetica"),
          plot.margin = margin(4, 6, 4, 4))
}
sv <- function(p, name, w, h) {
  ggsave(file.path(FIG, name), p, width = w, height = h, dpi = 600, bg = "white",
         device = ragg::agg_png)
  cat("wrote", name, "\n")
}

# Plotmath labels (ISO 80000-8: italic quantity letter, roman subscript).
LAEQ <- 'italic(L)[plain("Aeq")]'
lab_laeq <- function(unit = "dB(A)", prefix = "") {
  parse(text = paste0(if (nzchar(prefix)) paste0('"', prefix, '"*') else "", LAEQ, '*" (', unit, ')"'))
}
lab_fluct <- parse(text = 'italic(L)[plain("A5")] - italic(L)[plain("A95")]*" (dB)"')
