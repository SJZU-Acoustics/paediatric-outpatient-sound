# =============================================================================
# Project 23 — writing package: the six main figures
# Figure 1 is the schematic plan of the measured department. Every value in
# Figures 2-6 is read from the outcome CSVs (A02, A03/A10, A11, A15, A16, A17,
# A06, A20) or refitted here with the identical helper-defined specification
# and checked against those CSVs before plotting.
# =============================================================================
source(file.path(Sys.getenv("P23_RELEASE"), "code/style.R"))
suppressPackageStartupMessages({ library(lmerTest); library(emmeans) })
emm_options(lmer.df = "satterthwaite")

# -----------------------------------------------------------------------------
# Figure 1 — schematic plan of the measured department with the eleven measurement points.
# assets/plan_base.png is the two-floor base plan (1898 x 1072 px) carried by the plan slide
# of the measurement campaign; it already marks ten points. Point positions are pixel
# coordinates on that image; the entrance-hall point is taken from the completed slide.
# -----------------------------------------------------------------------------
suppressPackageStartupMessages(library(magick))
plan_img <- image_read(file.path(ASSETS, "plan_base.png"))
stopifnot(image_info(plan_img)$width == 1898, image_info(plan_img)$height == 1072)
UP <- 3
a <- as.integer(image_data(image_resize(plan_img, paste0(100 * UP, "%"), filter = "Lanczos"), "rgb"))   # h x w x 3, 0-255
R <- a[, , 1]; G <- a[, , 2]; B <- a[, , 3]
is_dot <- (R - G) > 90 & R > 170                                    # the red point markers of the base image
is_tint <- (R - G) > 14 & R > 200 & !is_dot                         # the tinted department area
minc <- pmin(R, G, B); minc[is_dot | is_tint] <- 255
dark <- pmin(1, pmax(0, (215 - minc) / (215 - 70)))                 # wall darkness, 0 to 1
# fill the tinted area behind walls and markers: close the tint mask with a disc
m <- image_read(array(as.numeric(is_tint | is_dot), dim = c(dim(R), 1)))
m <- image_morphology(m, "Close", "Disk:9")
area <- as.integer(image_data(m, "gray"))[, , 1] > 127
ED <- c(21, 22, 773, 448) * UP                                      # paediatric emergency department, outside the study
other <- matrix(FALSE, nrow(R), ncol(R)); other[ED[2]:ED[4], ED[1]:ED[3]] <- TRUE
mix <- function(bg, fg, d) bg + (fg - bg) * d
col_bg <- function(k) ifelse(area, c(221, 234, 246)[k], ifelse(other, c(236, 236, 236)[k], 255))
out <- array(0, dim = c(dim(R), 3))
for (k in 1:3) out[, , k] <- mix(col_bg(k), 45, dark) / 255
plan_r <- as.raster(out)
PX <- tibble::tribble(~zone, ~x, ~y,
  "Registration and Payment Area", 521, 777, "Pharmacy Dispensing Area", 1372, 777, "Waiting Area", 970, 967,
  "Infusion Area", 1441, 341, "Single-Physician Consultation Room", 1509, 38, "Shared Consultation Room", 465, 1029,
  "Blood Collection Room", 1157, 311, "Venipuncture Area", 1392, 431, "Medication Preparation Room", 1234, 289,
  "Entrance Hall", 997, 285, "Staff Lounge", 1325, 45)
# refine the ten marked points to the centroid of the base image's marker; the entrance hall has none
dotxy <- which(is_dot, arr.ind = TRUE)
PX <- PX %>% rowwise() %>% mutate(n_marker = sum(abs(dotxy[, 2] / UP - x) < 14 & abs(dotxy[, 1] / UP - y) < 14),
  cx = if (n_marker > 30) mean(dotxy[abs(dotxy[, 2] / UP - x) < 14 & abs(dotxy[, 1] / UP - y) < 14, 2]) / UP else x,
  cy = if (n_marker > 30) mean(dotxy[abs(dotxy[, 2] / UP - x) < 14 & abs(dotxy[, 1] / UP - y) < 14, 1]) / UP else y) %>% ungroup()
stopifnot(sum(PX$n_marker > 30) == 10, PX$n_marker[PX$zone == "Entrance Hall"] == 0, max(abs(PX$cx - PX$x), abs(PX$cy - PX$y)) < 6)
zone_no <- acoustic %>% distinct(zone, zone_no)
PX <- PX %>% left_join(zone_no, by = "zone") %>% arrange(zone_no)
stopifnot(nrow(PX) == 11, !any(is.na(PX$zone_no)), identical(PX$zone_no, 1:11))
PLAN_LAB <- c("Registration and payment area", "Pharmacy dispensing area", "Waiting area", "Infusion area",
              "Single-physician consultation room", "Shared consultation room", "Blood collection room", "Venipuncture area",
              "Medication preparation room", "Entrance hall", "Staff lounge")
stopifnot(identical(tolower(sub(" and ", " and ", PX$zone)), tolower(sub("consultation room", "consultation room", PLAN_LAB))))
key <- tibble(no = 1:11, lab = PLAN_LAB, col = rep(1:3, each = 4)[1:11], rw = rep(1:4, 3)[1:11]) %>%
  mutate(kx = c(30, 660, 1290)[col], ky = -1072 - 60 - (rw - 1) * 62)
p1 <- ggplot() +
  annotation_raster(plan_r, xmin = 0, xmax = 1898, ymin = -1072, ymax = 0, interpolate = TRUE) +
  geom_point(data = PX, aes(cx, -cy), shape = 21, size = 5.2, fill = "white", colour = "black", stroke = 0.45) +
  geom_text(data = PX, aes(cx, -cy, label = zone_no), size = 2.9, family = "Helvetica", fontface = "bold") +
  annotate("text", x = 397, y = -328, label = "Paediatric emergency department", size = 2.8, family = "Helvetica", colour = "grey30") +
  annotate("text", x = 0, y = 34, label = "Level 1", size = 3.2, family = "Helvetica", hjust = 0, fontface = "bold") +
  annotate("text", x = 0, y = -572, label = "Level 2", size = 3.2, family = "Helvetica", hjust = 0, fontface = "bold") +
  geom_point(data = key, aes(kx, ky), shape = 21, size = 4.3, fill = "white", colour = "black", stroke = 0.45) +
  geom_text(data = key, aes(kx, ky, label = no), size = 2.45, family = "Helvetica", fontface = "bold") +
  geom_text(data = key, aes(kx + 38, ky, label = lab), size = 2.9, family = "Helvetica", hjust = 0) +
  coord_fixed(xlim = c(0, 1898), ylim = c(-1072 - 277, 60), expand = FALSE) +
  theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(2, 2, 2, 2))
sv(p1, "fig1_plan.png", W2, W2 * (1072 + 337) / 1898 + mm2in(1))

# -----------------------------------------------------------------------------
# Figure 2 — sound-source priorities by role (A02 means and contrasts; A11 relative contrasts)
# -----------------------------------------------------------------------------
rm_ <- OUTC("analysis_02_role_source_profiles", "role_means.csv")
prof <- bind_rows(lapply(1:10, function(i) tibble(
  source = SRC_LAB[i], group = rm_$group,
  mean = rm_[[paste0("SA_", i, "_harmonised_mean")]],
  sd = rm_[[paste0("SA_", i, "_harmonised_sd")]], n = rm_$n))) %>%
  mutate(se = sd / sqrt(n), low = mean - 1.96 * se, high = mean + 1.96 * se,
         source = factor(source, levels = rev(SRC_LAB)))
# check against the frozen data directly
chk <- dat %>% group_by(group) %>% summarise(across(all_of(source_cols), mean), .groups = "drop")
stopifnot(all(abs(chk$SA_5_harmonised - rm_$SA_5_harmonised_mean[match(chk$group, rm_$group)]) < 1e-9))

abs_c <- OUTC("analysis_02_role_source_profiles", "role_contrasts.csv") %>%
  filter(grepl("^SA_", variable)) %>%
  mutate(source = factor(SRC_LAB[as.integer(sub("SA_(\\d+)_harmonised", "\\1", variable))], levels = rev(SRC_LAB)),
         sig = q < 0.05)
rel_c <- OUTC("analysis_11_relative_source_priorities", "relative_source_role_contrasts.csv") %>%
  mutate(source = factor(SRC_LAB[match(source, SRC_ORDER)], levels = rev(SRC_LAB)), sig = q < 0.05, hospital = "Pooled")
rel_h <- OUTC("analysis_11_relative_source_priorities", "within_hospital_relative_sources.csv") %>%
  mutate(source = factor(SRC_LAB[match(source, SRC_ORDER)], levels = rev(SRC_LAB)),
         hospital = HOSP_SHORT[hospital])
stopifnot(!any(is.na(rel_h$source)), !any(is.na(rel_c$source)))

p1a <- ggplot(prof, aes(mean, source, colour = group)) +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0, orientation = "y", linewidth = 0.4,
                 position = position_dodge(width = 0.55)) +
  geom_point(size = 1.9, position = position_dodge(width = 0.55)) +
  scale_colour_manual(values = ROLE_COL, labels = ROLE_LAB) +
  scale_x_continuous(limits = c(1, 8.2), breaks = c(1, 3, 5, 7)) +
  labs(x = "Source annoyance (1–11)", y = NULL) +
  theme_pub() + theme(legend.position = "top", legend.justification = "left",
                      legend.margin = margin(0, 0, 0, 0), legend.box.margin = margin(0, 0, -4, 0))
p1b <- ggplot(abs_c, aes(estimate, source)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55", linetype = "22") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0, orientation = "y", linewidth = 0.4) +
  geom_point(aes(fill = sig), size = 2.1, shape = 21, colour = "black") +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_x_continuous(limits = c(-1.6, 3.2), breaks = c(-1, 0, 1, 2, 3)) +
  labs(x = "Staff − caregivers,\nabsolute rating (points)", y = NULL) +
  theme_pub() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
rel_all <- bind_rows(rel_c %>% select(source, hospital, estimate, low, high, sig),
                     rel_h %>% mutate(sig = NA) %>% select(source, hospital, estimate, low, high, sig)) %>%
  mutate(hospital = factor(hospital, levels = c("Pooled", "Chaoyang", "Linyi TCM")))
p1c <- ggplot(rel_all, aes(estimate, source, colour = hospital, shape = hospital)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55", linetype = "22") +
  geom_errorbar(data = filter(rel_all, hospital == "Pooled"), aes(xmin = low, xmax = high),
                width = 0, orientation = "y", linewidth = 0.4, colour = "black") +
  geom_point(data = filter(rel_all, hospital != "Pooled"), size = 1.5,
             position = position_nudge(y = ifelse(filter(rel_all, hospital != "Pooled")$hospital == "Chaoyang", 0.28, -0.28))) +
  geom_point(data = filter(rel_all, hospital == "Pooled"), aes(fill = sig), size = 2.1, colour = "black", shape = 21) +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_colour_manual(values = c(Pooled = "black", Chaoyang = "#D55E00", `Linyi TCM` = "#009E73"),
                      breaks = c("Chaoyang", "Linyi TCM")) +
  scale_shape_manual(values = c(Pooled = 21, Chaoyang = 17, `Linyi TCM` = 15), breaks = c("Chaoyang", "Linyi TCM")) +
  scale_x_continuous(limits = c(-2.2, 2.3), breaks = c(-2, -1, 0, 1, 2)) +
  labs(x = "Staff − caregivers,\nrelative rating (points)", y = NULL) +
  theme_pub() + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(),
                      legend.position = "top", legend.justification = "right",
                      legend.box.margin = margin(0, 0, -4, 0), plot.margin = margin(4, 6, 4, 14),
                      legend.text = element_text(size = 8), legend.key.spacing.x = unit(1, "pt"), legend.key.width = unit(8, "pt"))
f1 <- (p1a | p1b | p1c) + plot_layout(widths = c(1.45, 1, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
f1[[3]] <- f1[[3]] + theme(plot.tag.position = c(-0.09, 1))   # panel without y-axis text: letter clear of the axis and legend
sv(f1, "fig2_sources.png", W2, mm2in(92))

# -----------------------------------------------------------------------------
# Figure 3 — source-family contributions to perceived noise and overall annoyance (A15)
# -----------------------------------------------------------------------------
fam <- OUTC("analysis_15_source_relative_importance", "family_lmg_shares.csv") %>%
  filter(block == "annoyance") %>%
  mutate(label = factor(label, levels = rev(unname(FAM_LAB))),
         outcome = factor(outcome, levels = c("PNL_common", "SEA")))
stopifnot(nrow(fam) == 16, all(abs(tapply(fam$share, list(fam$group, fam$outcome), sum) - 1) < 1e-9))
p2 <- function(o, xl) ggplot(filter(fam, outcome == o), aes(100 * share, label, colour = group)) +
  geom_errorbar(aes(xmin = 100 * low, xmax = 100 * high), width = 0, orientation = "y", linewidth = 0.4,
                 position = position_dodge(width = 0.55)) +
  geom_point(size = 2, position = position_dodge(width = 0.55)) +
  scale_colour_manual(values = ROLE_COL, labels = ROLE_LAB) +
  scale_x_continuous(limits = c(0, 90), breaks = seq(0, 80, 20)) +
  labs(x = xl, y = NULL) + theme_pub() +
  theme(legend.position = "top", legend.justification = "left", legend.box.margin = margin(0, 0, -4, 0))
f2 <- (p2("PNL_common", "Share of source-explained variance\nin perceived noise (%)") |
       (p2("SEA", "Share of source-explained variance\nin overall annoyance (%)") +
          theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), plot.margin = margin(4, 6, 4, 14)))) +
  plot_layout(widths = c(1.3, 1)) + plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
f2[[2]] <- f2[[2]] + theme(plot.tag.position = c(-0.05, 1))   # panel without y-axis text: letter clear of the axis and legend
sv(f2, "fig3_families.png", W2, mm2in(76))

# -----------------------------------------------------------------------------
# Figure 4 — perceived noise across spaces by role, hospital and occupation
# (A10 three-way model refitted here and checked against its contrasts; A16 estimates)
# -----------------------------------------------------------------------------
zl <- zone_long(matched)
full <- lmer(PNL ~ group * zone_rating * hospital + gender + (1 | resp_id), zl, REML = TRUE)
em3 <- as.data.frame(emmeans(full, ~ group | zone_rating + hospital))
rp_chk <- as.data.frame(contrast(emmeans(full, ~ group | zone_rating + hospital), "revpairwise"))
rp_a10 <- OUTC("analysis_10_coverage_robustness", "hospital_role_zone_contrasts.csv")
stopifnot(all(abs(sort(rp_chk$estimate) - sort(rp_a10$estimate)) < 1e-6))
em3 <- em3 %>% mutate(hospital = HOSP_SHORT[as.character(hospital)],
                      zone_rating = factor(zone_rating, levels = ZONE3))
occ <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_zone_estimates.csv") %>%
  mutate(zone_rating = factor(zone_rating, levels = ZONE4), occupation = factor(occupation, levels = c("Physician", "Nurse")))
readr::write_csv(em3, file.path(OUTP, "f3_hospital_role_zone_emmeans.csv"))

pz <- function(d, hosp) ggplot(filter(d, hospital == hosp),
                               aes(zone_rating, emmean, colour = group, group = group)) +
  geom_line(linewidth = 0.5, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.12, linewidth = 0.4,
                position = position_dodge(width = 0.3)) +
  geom_point(size = 2, position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = ROLE_COL, labels = ROLE_LAB) +
  scale_y_continuous(limits = c(2, 10), breaks = c(2, 4, 6, 8, 10)) +
  scale_x_discrete(labels = c("Waiting", "Consult.", "Infusion")) +
  annotate("text", x = 3.45, y = 2.2, label = hosp, hjust = 1, size = 2.6, family = "Helvetica") +
  labs(x = NULL, y = "Adjusted noise rating (1–11)") + theme_pub() +
  theme(legend.position = "top", legend.justification = "left", legend.box.margin = margin(0, 0, -4, 0))
p3a <- pz(em3, "Chaoyang")
p3b <- pz(em3, "Linyi TCM") + theme(axis.title.y = element_blank())
p3c <- ggplot(occ, aes(zone_rating, emmean, colour = occupation, group = occupation)) +
  geom_line(linewidth = 0.5, position = position_dodge(width = 0.3)) +
  geom_errorbar(aes(ymin = lower.CL, ymax = upper.CL), width = 0.12, linewidth = 0.4,
                position = position_dodge(width = 0.3)) +
  geom_point(size = 2, position = position_dodge(width = 0.3)) +
  scale_colour_manual(values = OCC_COL, labels = c(Physician = "Physicians", Nurse = "Nurses")) +
  scale_y_continuous(limits = c(2, 10), breaks = c(2, 4, 6, 8, 10)) +
  scale_x_discrete(labels = c("Waiting", "Consult.", "Infusion", "Lounge")) +
  labs(x = NULL, y = NULL) + theme_pub() +
  theme(legend.position = "top", legend.justification = "left", legend.box.margin = margin(0, 0, -4, 0))
f3 <- (p3a | p3b | p3c) + plot_layout(widths = c(1.15, 1, 1.25)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f3, "fig4_spaces.png", W2, mm2in(70))

# -----------------------------------------------------------------------------
# Figure 5 — level and fluctuation across the eleven zones at a common one-minute
# duration (A20), and the three rated spaces beside perceptions at the measured hospital (A17, A20)
# -----------------------------------------------------------------------------
zp <- OUTC("analysis_20_revision_window_duration", "s19_common_window_zones.csv") %>%
  mutate(short = ZONE11_SHORT[zone])
stopifnot(nrow(zp) == 11, !any(is.na(zp$short)), sum(zp$frontier) == 3)
# hand-placed labels: x position (dB(A)), y position (dB) and horizontal justification (1 = right-aligned)
LAB_POS <- list("Shared consultation" = c(66.3, 21.5, 1), "Medication preparation" = c(66.3, 20.0, 1), "Blood collection" = c(65.3, 18.1, 1),
                "Single consultation" = c(61.5, 15.5, 1), "Registration" = c(78.4, 19.1, 0.5), "Venipuncture" = c(77.4, 14.9, 0.5),
                "Entrance hall" = c(71.5, 13.6, 1), "Pharmacy" = c(71.9, 12.4, 1), "Waiting" = c(76.6, 12.2, 0), "Infusion" = c(73.7, 10.1, 0.5),
                "Staff lounge" = c(47.9, 9.5, 0))
stopifnot(setequal(names(LAB_POS), zp$short))
zp$lx <- sapply(zp$short, function(z) LAB_POS[[z]][1]); zp$ly <- sapply(zp$short, function(z) LAB_POS[[z]][2]); zp$hj <- sapply(zp$short, function(z) LAB_POS[[z]][3])
zp$seg <- abs(zp$lx - zp$LAeq) > 2.5 | abs(zp$ly - zp$fluctuation) > 1.1
zp$sx <- ifelse(zp$hj == 1, zp$lx + 0.3, ifelse(zp$hj == 0, zp$lx - 0.3, zp$lx)); zp$sy <- ifelse(zp$hj == 0.5, zp$ly + sign(zp$fluctuation - zp$ly) * 0.42, zp$ly)
p4a <- ggplot(zp, aes(LAeq, fluctuation)) +
  geom_segment(data = filter(zp, seg), aes(x = LAeq, y = fluctuation, xend = sx, yend = sy), linewidth = 0.25, colour = "grey55") +
  geom_point(aes(fill = frontier), shape = 21, size = 2.3, colour = "black") +
  geom_text(aes(lx, ly, label = short, hjust = hj), size = 2.6, family = "Helvetica") +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_x_continuous(limits = c(44, 84), breaks = seq(45, 80, 5)) +
  scale_y_continuous(limits = c(8, 23), breaks = seq(8, 20, 4)) +
  labs(x = lab_laeq(), y = lab_fluct) + theme_pub()
pv <- OUTC("analysis_17_perception_measurement_concordance", "perceived_zone_ratings_measured_hospital.csv")
pm <- OUTC("analysis_20_revision_window_duration", "s22_rated_spaces.csv")   # ratings with one-minute zone summaries; consultation rooms pooled
stopifnot(nrow(pm) == 6, max(abs(pm$mean - pv$mean[match(paste(pm$group, pm$zone), paste(pv$group, pv$zone))])) < 1e-9)
pm <- pm %>% mutate(zone = factor(zone, levels = ZONE3))
# the two groups share each space's measured value, so points are offset horizontally by a fixed small amount;
# one hand-placed label per space (x, y, horizontal justification)
pvm <- function(xv, xl, xlim, xbr, off, labs) {
  d <- pm %>% mutate(xx = .data[[xv]] + ifelse(group == "HCW", off, -off))
  ggplot(d, aes(xx, mean, colour = group)) +
    geom_errorbar(aes(ymin = low, ymax = high), width = 0, linewidth = 0.4) +
    geom_point(aes(shape = zone), size = 2.3) +
    geom_text(data = labs, aes(x, y, label = zone, hjust = hj), inherit.aes = FALSE, size = 2.6, family = "Helvetica") +
    scale_colour_manual(values = ROLE_COL, labels = ROLE_LAB) +
    scale_shape_manual(values = c(Waiting = 16, Consultation = 17, Infusion = 15), guide = "none") +
    scale_x_continuous(limits = xlim, breaks = xbr) +
    scale_y_continuous(limits = c(3.5, 9.5), breaks = c(4, 6, 8)) +
    labs(x = xl, y = "Noise rating (1–11)") + theme_pub() +
    theme(legend.position = "top", legend.justification = "left", legend.box.margin = margin(0, 0, -4, 0))
}
p4b <- pvm("LAeq", lab_laeq(), c(64, 79.5), seq(65, 75, 5), 0.38,
           tibble(zone = ZONE3, x = c(76.35, 67.35, 72.7), y = c(7.3, 5.2, 7.7), hj = c(0, 0, 1)))
p4c <- pvm("fluctuation", lab_fluct, c(8, 22), seq(10, 22, 4), 0.32,
           tibble(zone = ZONE3, x = c(12.95, 17.2, 10.3), y = c(7.3, 5.2, 8.95), hj = c(0, 1, 0.5))) + theme(axis.title.y = element_blank())
f4 <- (p4a | p4b | p4c) + plot_layout(widths = c(1.25, 1, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f4, "fig5_acoustics.png", W2, mm2in(72))

# -----------------------------------------------------------------------------
# Figure 6 — perceived noise and the seven staff responses (A06), and the lounge
# rating given clinical-zone noise (A16)
# -----------------------------------------------------------------------------
s6 <- OUTC("analysis_06_noise_impacts", "PNL_impact_slopes.csv") %>%
  mutate(resp = factor(RESP_LAB[outcome], levels = rev(unname(RESP_LAB))), sig = q < 0.05, kind = ifelse(outcome == "SEA", "SEA", "impact"))
s16 <- OUTC("analysis_16_staff_occupation_and_lounge", "lounge_response_slopes_adjusted.csv") %>%
  mutate(resp = factor(RESP_LAB[outcome], levels = rev(unname(RESP_LAB))), sig = q < 0.05, kind = ifelse(outcome == "SEA", "SEA", "impact"))
stopifnot(nrow(s6) == 7, nrow(s16) == 7)
pf <- function(d, xl, xlim, xbr) ggplot(d, aes(estimate, resp)) +
  geom_vline(xintercept = 0, linewidth = 0.3, colour = "grey55", linetype = "22") +
  geom_hline(yintercept = 1.5, linewidth = 0.3, colour = "grey75") +
  geom_errorbar(aes(xmin = low, xmax = high), width = 0, orientation = "y", linewidth = 0.4) +
  geom_point(aes(fill = sig, shape = kind), size = 2.1, colour = "black") +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_shape_manual(values = c(impact = 21, SEA = 23), guide = "none") +
  scale_x_continuous(limits = xlim, breaks = xbr) +
  labs(x = xl, y = NULL) + theme_pub()
p5a <- pf(s6, "Change per point of perceived noise\n(three clinical spaces)", c(-0.05, 0.5), seq(0, 0.5, 0.1))
p5b <- pf(s16, "Change per point of lounge noise,\ngiven clinical-space noise", c(-0.05, 0.5), seq(0, 0.5, 0.1)) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank(), plot.margin = margin(4, 6, 4, 14))
f5 <- (p5a | p5b) + plot_layout(widths = c(1.35, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
f5[[2]] <- f5[[2]] + theme(plot.tag.position = c(-0.05, 1))   # panel without y-axis text: letter clear of the axis and legend
sv(f5, "fig6_responses.png", W2, mm2in(70))

cat("figures done\n")
