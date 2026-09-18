# =============================================================================
# Project 23 — writing package: the five main figures (stage 3)
# Every value is read from the stage-2 outcome CSVs (A02, A03/A10, A11, A13,
# A15, A16, A17, A06) or refitted here with the identical helper-defined
# specification and checked against those CSVs before plotting.
# =============================================================================
source(file.path(Sys.getenv("P23_RELEASE"), "code/style.R"))
suppressPackageStartupMessages({ library(lmerTest); library(emmeans) })
emm_options(lmer.df = "satterthwaite")

# -----------------------------------------------------------------------------
# Figure 1 — sound-source priorities by role (A02 means and contrasts; A11 relative contrasts)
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
  geom_point(aes(shape = sig), size = 2, fill = "black") +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21), guide = "none") +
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
                      legend.box.margin = margin(0, 0, -4, 0))
f1 <- (p1a | p1b | p1c) + plot_layout(widths = c(1.45, 1, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f1, "fig1_sources.png", W2, mm2in(92))

# -----------------------------------------------------------------------------
# Figure 2 — source-family contributions to perceived noise and overall annoyance (A15)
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
          theme(axis.text.y = element_blank(), axis.ticks.y = element_blank()))) +
  plot_layout(widths = c(1.3, 1)) + plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f2, "fig2_families.png", W2, mm2in(76))

# -----------------------------------------------------------------------------
# Figure 3 — perceived noise across spaces by role, hospital and occupation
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
  labs(x = NULL, y = "Adjusted perceived noise (1–11)") + theme_pub() +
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
sv(f3, "fig3_spaces.png", W2, mm2in(70))

# -----------------------------------------------------------------------------
# Figure 4 — level and fluctuation across the eleven zones (A13), and the
# three rated spaces beside perceptions at the measured hospital (A17)
# -----------------------------------------------------------------------------
zp <- OUTC("analysis_13_spatial_priority_profiles", "zone_priority_profiles.csv") %>%
  mutate(short = ZONE11_SHORT[zone], frontier = pareto_level_fluctuation)
stopifnot(!any(is.na(zp$short)))
# hand-placed labels: x position (dB(A)), y position (dB) and horizontal justification (1 = right-aligned)
LAB_POS <- list("Shared consultation" = c(66.3, 23.3, 1), "Medication preparation" = c(66.3, 22.0, 1), "Blood collection" = c(66.3, 20.6, 1),
                "Single consultation" = c(63.6, 17.9, 1), "Registration" = c(80.8, 16.9, 1), "Venipuncture" = c(81.8, 15.3, 1),
                "Entrance hall" = c(71.1, 14.3, 1), "Pharmacy" = c(71.6, 12.3, 1), "Waiting" = c(77.0, 12.5, 0), "Infusion" = c(73.7, 10.2, 0.5),
                "Staff lounge" = c(47.9, 9.5, 0))
stopifnot(setequal(names(LAB_POS), zp$short))
zp$lx <- sapply(zp$short, function(z) LAB_POS[[z]][1]); zp$ly <- sapply(zp$short, function(z) LAB_POS[[z]][2]); zp$hj <- sapply(zp$short, function(z) LAB_POS[[z]][3])
zp$seg <- abs(zp$lx - zp$LAeq) > 2.5 | abs(zp$ly - zp$fluctuation) > 1.1
zp$sx <- ifelse(zp$hj == 1, zp$lx + 0.3, ifelse(zp$hj == 0, zp$lx - 0.3, zp$lx)); zp$sy <- ifelse(zp$hj == 0.5, zp$ly + 0.35, zp$ly)
p4a <- ggplot(zp, aes(LAeq, fluctuation)) +
  geom_segment(data = filter(zp, seg), aes(x = LAeq, y = fluctuation, xend = sx, yend = sy), linewidth = 0.25, colour = "grey55") +
  geom_point(aes(fill = frontier), shape = 21, size = 2.3, colour = "black") +
  geom_text(aes(lx, ly, label = short, hjust = hj), size = 2.6, family = "Helvetica") +
  scale_fill_manual(values = c(`TRUE` = "black", `FALSE` = "white"), guide = "none") +
  scale_x_continuous(limits = c(44, 84), breaks = seq(45, 80, 5)) +
  scale_y_continuous(limits = c(8, 24), breaks = seq(8, 24, 4)) +
  labs(x = lab_laeq(), y = lab_fluct) + theme_pub()
pv <- OUTC("analysis_17_perception_measurement_concordance", "perceived_zone_ratings_measured_hospital.csv")
md <- OUTC("analysis_17_perception_measurement_concordance", "measured_descriptors_rated_spaces.csv") %>%
  filter(rated_space %in% ZONE3, !grepl("Single|Shared", zone))   # waiting, infusion, pooled consultation
stopifnot(nrow(md) == 3)
pm <- pv %>% left_join(md %>% select(rated_space, LAeq, fluctuation), by = c("zone" = "rated_space")) %>%
  mutate(zone = factor(zone, levels = ZONE3))
pvm <- function(xv, xl, xlim, xbr) ggplot(pm, aes(.data[[xv]], mean, colour = group)) +
  geom_errorbar(aes(ymin = low, ymax = high), width = 0, linewidth = 0.4) +
  geom_point(aes(shape = zone), size = 2.3) +
  ggrepel::geom_text_repel(aes(label = zone), size = 2.5, family = "Helvetica", show.legend = FALSE,
                           min.segment.length = 0.3, segment.size = 0.25, seed = 17, box.padding = 0.3,
                           nudge_x = ifelse(pm$group == "HCW", 1, -1) * diff(xlim) / 12) +
  scale_colour_manual(values = ROLE_COL, labels = ROLE_LAB) +
  scale_shape_manual(values = c(Waiting = 16, Consultation = 17, Infusion = 15), guide = "none") +
  scale_x_continuous(limits = xlim, breaks = xbr) +
  scale_y_continuous(limits = c(3.5, 9.5), breaks = c(4, 6, 8)) +
  labs(x = xl, y = "Perceived noise (1–11)") + theme_pub() +
  theme(legend.position = "top", legend.justification = "left", legend.box.margin = margin(0, 0, -4, 0))
p4b <- pvm("LAeq", lab_laeq(), c(64, 78), seq(65, 75, 5))
p4c <- pvm("fluctuation", lab_fluct, c(10, 22), seq(10, 22, 4)) + theme(axis.title.y = element_blank())
f4 <- (p4a | p4b | p4c) + plot_layout(widths = c(1.25, 1, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f4, "fig4_acoustics.png", W2, mm2in(72))

# -----------------------------------------------------------------------------
# Figure 5 — perceived noise and the seven staff responses (A06), and the lounge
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
p5a <- pf(s6, "Change per point of\nclinical-zone perceived noise", c(-0.05, 0.5), seq(0, 0.5, 0.1))
p5b <- pf(s16, "Change per point of lounge noise,\ngiven clinical-zone noise", c(-0.05, 0.5), seq(0, 0.5, 0.1)) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
f5 <- (p5a | p5b) + plot_layout(widths = c(1.35, 1)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag.position = c(0, 1))
sv(f5, "fig5_responses.png", W2, mm2in(70))

cat("figures done\n")
