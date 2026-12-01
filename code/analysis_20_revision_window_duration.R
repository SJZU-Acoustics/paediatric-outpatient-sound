# Zones compared at a common one-minute duration, and the zone summaries at the recorded segment lengths.
source(file.path(Sys.getenv("P23_RELEASE"), "code/helpers.R"))
a <- new_analysis('analysis_20_revision_window_duration')
w <- read.csv(file.path(core, 'acoustic_windows.csv'))
original <- acoustic
# Measurement days per zone. Measurement dates are not part of the deposit.
zone_days <- c('Registration and Payment Area' = 3L, 'Pharmacy Dispensing Area' = 2L, 'Waiting Area' = 4L,
               'Infusion Area' = 4L, 'Single-Physician Consultation Room' = 1L, 'Shared Consultation Room' = 1L,
               'Blood Collection Room' = 2L, 'Venipuncture Area' = 4L, 'Medication Preparation Room' = 1L,
               'Entrance Hall' = 3L, 'Staff Lounge' = 1L)
stopifnot(nrow(w) == 448, setequal(names(zone_days), unique(original$zone)))
energy <- function(level, weight = rep(1, length(level))) {
  10 * log10(weighted.mean(10^(level / 10), weight))
}
windows <- w %>% mutate(
  LAeq_pair = 10 * log10((10^(LAeq_L / 10) + 10^(LAeq_R / 10)) / 2),
  L5_pair = (L5_L + L5_R) / 2, L95_pair = (L95_L + L95_R) / 2
)
# Like A13, each recording carries equal weight for zone LAeq. Percentiles
# describe typical windows. Full-duration percentiles cannot be reconstructed.
zone_summary <- function(data, ear = 'pair', medians = FALSE) {
  records <- data %>% group_by(zone, recording_no) %>% summarise(
    windows = n(), total_seconds = sum(seconds),
    .level = energy(.data[[paste0('LAeq_', ear)]], seconds),
    upper = mean(.data[[paste0('L5_', ear)]]),
    lower = mean(.data[[paste0('L95_', ear)]]), .groups = 'drop')
  z <- records %>% group_by(zone) %>% summarise(
    recordings = n(), window_count = sum(windows), seconds = sum(total_seconds),
    LAeq = if (medians) median(.level) else energy(.level),
    L5 = if (medians) median(upper) else weighted.mean(upper, windows),
    L95 = if (medians) median(lower) else weighted.mean(lower, windows),
    fluctuation = if (medians) median(upper - lower) else weighted.mean(upper - lower, windows),
    .groups = 'drop') %>% mutate(level_rank = min_rank(desc(LAeq)),
      fluctuation_rank = min_rank(desc(fluctuation)), shift = level_rank - fluctuation_rank)
  z$frontier <- vapply(seq_len(nrow(z)), function(i)
    !any(z$LAeq >= z$LAeq[i] & z$fluctuation >= z$fluctuation[i] &
         (z$LAeq > z$LAeq[i] | z$fluctuation > z$fluctuation[i])), logical(1))
  z
}
variants <- list(primary = zone_summary(windows), left = zone_summary(windows, 'L'),
                 right = zone_summary(windows, 'R'), medians = zone_summary(windows, medians = TRUE))
for (i in 1:8) variants[[paste0('omit_position_', i)]] <- zone_summary(filter(windows, recording_no != i))
variants$full_windows_only <- zone_summary(filter(windows, seconds == 60))
variants$omit_blood_rec3 <- zone_summary(filter(windows, !(zone == 'Blood Collection Room' & recording_no == 3)))
variants$omit_two_rooms <- zone_summary(filter(windows, !zone %in% c('Blood Collection Room','Medication Preparation Room')))
results <- bind_rows(variants, .id = 'variant')
correlations <- results %>% group_by(variant) %>% summarise(
  zones = n(), level_fluctuation_rho = cor(LAeq, fluctuation, method='spearman'),
  level_background_rho = cor(LAeq, L95, method='spearman'), .groups='drop')
save_table(results, a, 'zone_sensitivity')
save_table(correlations, a, 'rank_correlations')
stability <- results %>% filter(variant %in% names(variants)[1:12]) %>% group_by(zone) %>%
  summarise(level_rank_min = min(level_rank), level_rank_max = max(level_rank),
            fluctuation_rank_min = min(fluctuation_rank), fluctuation_rank_max = max(fluctuation_rank),
            frontier_count = sum(frontier), variants = n(), .groups='drop')
s19 <- left_join(variants$primary, stability, by='zone') %>% arrange(level_rank)
save_table(s19, a, 's19_common_window_zones')
metrics <- c('LAeq','L5','L95','N','N5','N95','S','S5','S95','R','F','L5_L95')
s4 <- original %>% group_by(zone_no, zone) %>% summarise(
  recordings=n(), segment_minutes=first(duration_seconds)/60, days=unname(zone_days[first(zone)]),
  LAeq_energy=energy(LAeq_mean_ears),
  across(all_of(paste0(metrics,'_mean_ears')), list(mean=mean, sd=sd)), .groups='drop')
save_table(s4, a, 's4_original_duration_zones')
stopifnot(all(s4$recordings == 8), all(s19$recordings == 8), sum(s19$window_count) == 448)
comparison <- s19 %>% left_join(select(s4, zone, segment_minutes, LAeq_energy, L5_L95_mean_ears_mean), by='zone') %>%
  transmute(zone, segment_minutes, original_level=LAeq_energy, common_level=LAeq,
            original_fluctuation=L5_L95_mean_ears_mean, common_fluctuation=fluctuation,
            change_in_fluctuation=fluctuation-original_fluctuation)
save_table(comparison, a, 'duration_comparison')
# Panel c / S22 pools both consultation rooms, giving each recording equal weight.
spaces <- windows %>% filter(zone %in% c('Single-Physician Consultation Room','Shared Consultation Room',
                                          'Waiting Area','Infusion Area')) %>%
  mutate(recording_no = if_else(zone == 'Shared Consultation Room', recording_no + 8L, recording_no),
         zone=case_when(str_detect(zone,'Consultation') ~ 'Consultation',
                        zone == 'Waiting Area' ~ 'Waiting', TRUE ~ 'Infusion'))
ratings <- read.csv(file.path(explore, 'analysis_17_perception_measurement_concordance',
                              'outcome','perceived_zone_ratings_measured_hospital.csv'))
save_table(left_join(ratings, zone_summary(spaces), by='zone'), a, 's22_rated_spaces')
cohorts <- dat %>% count(hospital, group, questionnaire_version, name='respondents') %>%
  group_by(hospital) %>% mutate(within_role=respondents >= 10,
    matched_primary=n_distinct(group) == 2 && all(within_role),
    matched_sensitivity=n_distinct(group) == 2) %>% ungroup()
save_table(cohorts, a, 'hospital_role_samples')
stopifnot(all((dat %>% group_by(hospital) %>% summarise(k=n_distinct(questionnaire_version)))$k == 1),
          nrow(matched)==182, nrow(overlap)==193, nrow(large)==208,
          all(vapply(6:21, function(cut) identical(dat$resp_id[dat$stratum_n >= cut], large$resp_id), logical(1))))
stopifnot(length(unique(dat$resp_id))==219, n_distinct(dat$hospital)==5)
print(s19, width=Inf)
print(correlations)
