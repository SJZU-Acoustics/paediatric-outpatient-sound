# =============================================================================
# Project 23 — writing package: LaTeX table fragments (stage 3)
# Each fragment is a bare booktabs tabular; captions and table environments live
# in main/main.tex and supplementary/supplementary_information.tex.
# Sources: the frozen stage-1 tables (T1, T2) and the outcome CSVs (A02-A17, A19, A20).
# =============================================================================
source(file.path(Sys.getenv("P23_RELEASE"), "code/style.R"))

fnum <- function(x, d = 2) ifelse(is.na(x), "--", sub("^-", "$-$", sprintf(paste0("%.", d, "f"), x)))
fp <- function(p) ifelse(is.na(p), "--", ifelse(p < 0.001, "$<$0.001", sprintf("%.3f", p)))
fpeq <- function(p) ifelse(p < 0.001, "$p < 0.001$", paste0("$p$ = ", sprintf("%.3f", p)))   # p statement inside running text
fpperm <- function(p) sprintf("%.3f", p)   # permutation p: the smallest attainable value, 1/(B + 1), prints as 0.001
fci <- function(lo, hi, d = 2) paste0(fnum(lo, d), ", ", fnum(hi, d))
eci <- function(b, lo, hi, d = 2) paste0(fnum(b, d), " (", fci(lo, hi, d), ")")
pct <- function(n, N, d = 1) paste0(n, " (", sprintf(paste0("%.", d, "f"), 100 * n / N), ")")
esc <- function(x) gsub("%", "\\\\%", gsub("&", "\\\\&", x))
frag <- function(rows, header, align, name, extra_head = NULL) {
  lines <- c(paste0("\\begin{tabular}{", align, "}"), "\\toprule", extra_head,
             paste0(header, " \\\\"), "\\midrule", rows, "\\bottomrule", "\\end{tabular}")
  dest <- if (startsWith(name, "si_")) SITAB else TAB
  writeLines(lines, file.path(dest, name)); cat("wrote", name, "(", length(rows), "rows )\n")
}
row <- function(...) paste(c(...), collapse = " & ")
rr <- function(...) paste0(row(...), " \\\\")
mid <- "\\midrule"
sub_head <- function(txt, ncol) paste0("\\multicolumn{", ncol, "}{l}{\\emph{", txt, "}} \\\\")
SRC_TEX <- gsub("–", "--", SRC_LAB)
src_of <- function(v) SRC_TEX[as.integer(sub("^(relative_|rank_)?SA_(\\d+).*", "\\2", v))]
src_by_label <- function(l) SRC_TEX[match(l, SRC_ORDER)]
ROLE_TEX <- c(Caregiver = "Caregivers", HCW = "Staff")
OUT_TEX <- c(PNL_common = "Perceived noise", SEA = "Overall annoyance")
RESP_TEX <- RESP_LAB
ZONE_TEX <- c(Waiting = "Waiting area", Consultation = "Consultation room", Infusion = "Infusion area", Lounge = "Staff lounge")
HOSP_TEX <- c("Chaoyang Second People's Hospital" = "Chaoyang Second People's Hospital (Liaoning)",
              "Linyi Traditional Chinese Medicine Hospital" = "Linyi Traditional Chinese Medicine Hospital (Shandong)",
              "Linyi People's Hospital" = "Linyi People's Hospital (Shandong)",
              "Shengjing Hospital of China Medical University" = "Shengjing Hospital of China Medical University (Liaoning)",
              "Liaoning Provincial People's Hospital" = "Liaoning Provincial People's Hospital (Liaoning)")
HOSP_ORDER <- names(HOSP_TEX)

# =============================================================================
# Table 1 (main) — sample structure and participant characteristics
# =============================================================================
h <- filter(dat, group == "HCW"); cg <- filter(dat, group == "Caregiver")
stopifnot(nrow(h) == 91, nrow(cg) == 128, nrow(acoustic) == 88, n_distinct(acoustic$zone) == 11)
cnt <- table(factor(dat$hospital, levels = HOSP_ORDER), dat$group)
t1 <- c(sub_head("Hospital (province)", 3),
        sapply(HOSP_ORDER, function(hh) rr(paste0("\\quad ", HOSP_TEX[hh]), cnt[hh, "HCW"], cnt[hh, "Caregiver"])),
        rr("\\quad All hospitals", nrow(h), nrow(cg)),
        mid, sub_head("Characteristics, $n$ (\\%)", 3),
        rr("\\quad Women", pct(sum(h$gender == 2), nrow(h)), pct(sum(cg$gender == 2), nrow(cg))),
        rr("\\quad Age 20--30 / $<$20 years", pct(sum(h$age == 1), nrow(h)), pct(sum(cg$age == 1), nrow(cg))),
        rr("\\quad Age 31--40 / 20--39 years", pct(sum(h$age == 2), nrow(h)), pct(sum(cg$age == 2), nrow(cg))),
        rr("\\quad Age 41--50 / 40--59 years", pct(sum(h$age == 3), nrow(h)), pct(sum(cg$age == 3), nrow(cg))),
        rr("\\quad Age $\\geq$51 / $>$60 years", pct(sum(h$age >= 4), nrow(h)), pct(sum(cg$age == 4), nrow(cg))),
        rr("\\quad Physicians / nurses", paste0(sum(h$occupation == 1), " / ", sum(h$occupation == 2)), "--"),
        rr("\\quad Tenure $\\leq$10 years", pct(sum(h$tenure <= 2), nrow(h)), "--"),
        rr("\\quad Stay: $<$1 h or 1--2 h", "--", pct(sum(cg$length_of_stay <= 2), nrow(cg))),
        rr("\\quad Repeat visit", "--", pct(sum(cg$visit_frequency > 1), nrow(cg))),
        mid, sub_head("Analysis samples, $n$", 3),
        rr("\\quad Within-role models (hospital strata with $\\geq$10 respondents)", sum(large$group == "HCW"), sum(large$group == "Caregiver")),
        rr("\\quad Matched role comparison (Chaoyang and Linyi TCM)", sum(matched$group == "HCW"), sum(matched$group == "Caregiver")),
        rr("\\quad Four hospitals with both roles (sensitivity)", sum(overlap$group == "HCW"), sum(overlap$group == "Caregiver")),
        rr("\\quad Measured hospital (Chaoyang)", sum(h$hospital == HOSP_ORDER[1]), sum(cg$hospital == HOSP_ORDER[1])))
stopifnot(sum(large$group == "HCW") == 87, sum(large$group == "Caregiver") == 121, nrow(matched) == 182, nrow(overlap) == 193)
frag(t1, row("", "Staff", "Caregivers"), "lcc", "tab1_sample.tex")

# =============================================================================
# Table 2 (main) — analysis overview by research question (counts from the frozen data)
# =============================================================================
nS <- function(d) sum(d$group == "HCW"); nC <- function(d) sum(d$group == "Caregiver")
chao <- filter(dat, hospital == HOSP_ORDER[1])
stopifnot(nS(dat) == 91, nC(dat) == 128, nS(matched) == 61, nC(matched) == 121, nS(large) == 87, nC(large) == 121,
          nS(chao) == 40, nC(chao) == 87, sum(large$group == "HCW" & large$occupation == 1) == 34,
          sum(large$group == "HCW" & large$occupation == 2) == 53,
          setequal(unique(matched$hospital), HOSP_ORDER[1:2]),
          setequal(unique(large$hospital[large$group == "HCW"]), HOSP_ORDER[1:3]),
          setequal(unique(large$hospital[large$group == "Caregiver"]), HOSP_ORDER[1:2]))
H_ALL <- "All five"; H_M <- "Chaoyang, Linyi TCM"; H_S <- "Chaoyang, Linyi TCM, Linyi People's"
ov <- function(rq, what, hosp, samp, how, disp) rr(rq, what, hosp, samp, how, disp)
t2 <- c(
  ov("RQ1", "Source annoyance by role", H_ALL, paste0(nS(dat), " staff, ", nC(dat), " caregivers"),
     "Mean ratings with 95\\% confidence intervals", "Fig.~2a"),
  ov("", "Staff--caregiver differences in absolute and relative source ratings", H_M,
     paste0(nS(matched), " staff, ", nC(matched), " caregivers (matched sample, ", nrow(matched), ")"),
     "Linear models adjusted for hospital and gender; permutation test of the ten relative ratings together", "Fig.~2b, c; Tables~S6--S9"),
  ov("", "Contribution of each source to perceived noise and overall annoyance", paste0("Staff: ", H_S, ". Caregivers: ", H_M),
     paste0(nS(large), " staff, ", nC(large), " caregivers (within-role samples)"),
     "Variance decomposition with bootstrap intervals; cross-validated prediction", "Fig.~3; Tables~S10--S13"),
  ov("", "Nurse--physician differences in relative source ratings", H_S,
     paste0(sum(large$group == "HCW" & large$occupation == 1), " physicians, ", sum(large$group == "HCW" & large$occupation == 2), " nurses"),
     "Linear models adjusted for hospital, gender and tenure; joint permutation test", "Table~S14"),
  mid,
  ov("RQ2", "Noise ratings of three spaces by role", H_M, paste0("Matched sample, ", nrow(matched)),
     "Mixed models with a respondent intercept and role-by-space terms", "Fig.~4a, b; Tables~S6, S15, S16"),
  ov("", "Noise ratings of four staff spaces by occupation", H_S,
     paste0(sum(large$group == "HCW" & large$occupation == 1), " physicians, ", sum(large$group == "HCW" & large$occupation == 2), " nurses"),
     "Mixed model with occupation-by-space terms", "Fig.~4c; Table~S17"),
  ov("", "Source annoyance and the rating of each space", "As for the within-role samples", paste0(nS(large), " staff, ", nC(large), " caregivers"),
     "Mixed models with source-by-space terms, fitted within each role", "Table~3; Table~S18"),
  ov("", "Average level and fluctuation of the measured zones", "Chaoyang", { stopifnot(n_distinct(acoustic$zone) == 11); paste0(nrow(acoustic), " paired recordings in eleven zones") },
     "Zone summaries at a common one-minute duration; ranks and Spearman correlations", "Fig.~5a; Tables~S4, S19--S21"),
  ov("", "Noise ratings compared with the measured values", "Chaoyang", paste0(nS(chao), " staff, ", nC(chao), " caregivers"),
     "Descriptive comparison of group mean ratings with zone summaries", "Fig.~5b, c; Table~S22"),
  mid,
  ov("RQ3", "Perceived noise, lounge noise and seven staff responses", H_S, paste0(nS(large), " staff"),
     "Linear models adjusted for hospital, gender, occupation and tenure; ordinal models", "Fig.~6; Tables~S23--S28"),
  ov("", "Encounter history and occupational characteristics", paste0("Caregivers: ", H_M, ". Staff: ", H_S), paste0(nC(large), " caregivers, ", nS(large), " staff"),
     "Linear models adjusted for hospital and gender", "Table~4; Table~S29"))
frag(t2, row("", "Analysis", "Hospitals", "Respondents or recordings", "Statistical approach", "Displays"),
     ">{\\raggedright\\arraybackslash}p{0.7cm}>{\\raggedright\\arraybackslash}p{4.0cm}>{\\raggedright\\arraybackslash}p{3.0cm}>{\\raggedright\\arraybackslash}p{3.0cm}>{\\raggedright\\arraybackslash}p{4.6cm}>{\\raggedright\\arraybackslash}p{2.3cm}",
     "tab2_analysis_overview.tex")

# =============================================================================
# Table 3 (main) — source-category by space associations (A14 primary model)
# =============================================================================
fz <- OUTC("analysis_14_source_space_mapping", "family_zone_slopes.csv")
fi <- OUTC("analysis_14_source_space_mapping", "family_zone_interactions.csv")
jt <- OUTC("analysis_14_source_space_mapping", "joint_interaction_tests.csv")
stopifnot(nrow(fz) == 24, nrow(fi) == 8)
t2 <- unlist(lapply(c("Caregiver", "HCW"), function(g) c(
  sub_head(paste0(ROLE_TEX[g], " (", jt$n_respondents[jt$group == g], " respondents, ", jt$n_ratings[jt$group == g],
                  " ratings; joint likelihood-ratio $\\chi^2$ = ", fnum(jt$chisq[jt$group == g], 1), ", 8 d.f., ",
                  fpeq(jt$p[jt$group == g]), ")"), 7),
  sapply(names(FAM_LAB), function(f) {
    s <- fz[fz$group == g & fz$family == f, ]; i <- fi[fi$group == g & fi$family == f, ]
    rr(paste0("\\quad ", FAM_LAB[f]),
       sapply(ZONE3, function(z) eci(s$estimate[s$zone == z], s$low[s$zone == z], s$high[s$zone == z])),
       fnum(i$F, 2), fp(i$p), fp(i$q))
  }))))
frag(t2, row("Source category", "Waiting area", "Consultation room", "Infusion area", "$F$", "$p$", "$q$"),
     "lcccccc", "tab3_source_space.tex",
     extra_head = "& \\multicolumn{3}{c}{Change in the space's rating per point of category annoyance (95\\% CI)} & \\multicolumn{3}{c}{Category $\\times$ space} \\\\ \\cmidrule(lr){2-4}\\cmidrule(lr){5-7}")

# =============================================================================
# Table 4 (main) — encounter and occupational screen (A08, ten tests)
# =============================================================================
e8 <- OUTC("analysis_08_encounter_demographics", "encounter_demographic_slopes.csv")
TERM_TEX <- c(age = "Age category (per step)", length_of_stay = "Stay (per step)",
              return_visit = "Repeat visit (vs first day)", occupation2 = "Nurse (vs physician)", tenure = "Tenure category (per step)")
stopifnot(nrow(e8) == 10)
t3 <- unlist(lapply(c("Caregiver", "HCW"), function(g) c(
  sub_head(paste0(ROLE_TEX[g], " (", unique(e8$n[e8$group == g]), " respondents)"), 5),
  sapply(which(e8$group == g), function(i) rr(paste0("\\quad ", OUT_TEX[e8$outcome[i]]), TERM_TEX[e8$term[i]],
                                              fnum(e8$estimate[i], 2), fci(e8$low[i], e8$high[i]), fp(e8$q[i]))))))
frag(t3, row("Outcome", "Term", "Estimate", "95\\% CI", "$q$"), "llccc", "tab4_encounter.tex")

# =============================================================================
# SI fragments (named by content; numbered in the SI tex in citation order)
# =============================================================================
# --- Methods: the ten sources, their categories and the harmonised scales
sal <- OUTC("analysis_05_salience_prediction", "salience_annoyance.csv")
rm_ <- OUTC("analysis_02_role_source_profiles", "role_means.csv")
rows <- sapply(1:10, function(i) rr(i, SRC_TEX[i], FAM_OF[i],
  fnum(sal$frequency_mean[sal$source == SRC_ORDER[i]], 2),
  fnum(rm_[[paste0("SA_", i, "_harmonised_mean")]][rm_$group == "HCW"], 2),
  fnum(rm_[[paste0("SA_", i, "_harmonised_mean")]][rm_$group == "Caregiver"], 2)))
frag(rows, row("No.", "Sound source", "Category", "\\makecell{Staff\\\\frequency (1--5)}", "\\makecell{Staff\\\\annoyance (1--11)}", "\\makecell{Caregiver\\\\annoyance (1--11)}"),
     "lllccc", "si_sources.tex")

# --- administered wording of the questionnaire items (second version; rows for a longtable in the SI)
w <- function(item, zh, en, fmt) rr(item, zh, en, fmt)
wrows <- c(sub_head("Source frequency (staff form)", 4),
  w("Stem", "在您工作的环境中，感知到如下声音的频繁程度？", "In your working environment, how often do you hear the following sounds?", "1 非常少 (very rare) to 5 非常频繁 (very frequent)"),
  mid, sub_head("Source annoyance (both forms)", 4),
  w("Stem", "在您工作的环境中（医护版）／在您所处的环境中（家属版），以下声音在多大程度上打扰、干扰或烦扰您？", "In your working environment (staff) or in your present surroundings (caregivers), to what extent do the following sounds bother, disturb or annoy you?", "1 一点也不烦扰 (not at all) to 11 特别烦扰 (extremely)"),
  w("Children crying", "孩子哭闹声", "Children crying", "--"),
  w("Child/caregiver talk", "孩子、家长说话声", "Children and caregivers talking", "--"),
  w("Staff--caregiver talk", "医护和家长的沟通声", "Communication between staff and caregivers", "--"),
  w("Television cartoons", "电视播放动画片声", "Cartoons playing on television", "--"),
  w("Phone/tablet playback", "平板/手机播放声", "Sound played from tablets and phones", "--"),
  w("Footsteps/trolleys", "脚步、推车声", "Footsteps and trolleys", "--"),
  w("Electronic paging", "电子叫号声", "Electronic patient-calling system", "--"),
  w("Medical equipment", "医疗设备声", "Medical equipment", "--"),
  w("HVAC/disinfection", "空调、空气消毒机声", "Air conditioning and air-disinfection units", "--"),
  w("Outdoor environment", "室外环境声", "Outdoor environmental sound", "--"),
  mid, sub_head("Perceived noise level of the spaces (both forms; lounge on the staff form)", 4),
  w("Stem", "在以下空间区域，您感知到的噪声水平如何？", "What noise level do you perceive in the following spaces?", "1 非常安静 (very quiet) to 11 非常吵闹 (very noisy)"),
  w("Waiting area", "候诊区", "Waiting area", "--"),
  w("Consultation room", "诊室", "Consultation room", "--"),
  w("Infusion area", "输液区", "Infusion area", "--"),
  w("Staff lounge", "医护休息室", "Staff lounge", "--"),
  mid, sub_head("Impacts of noise and overall annoyance (staff form)", 4),
  w("Stem", "您觉得儿科门诊声环境对您有何影响？", "How does the sound environment of the paediatric outpatient department affect you?", "1 没有影响 (no impact), 轻微影响 (slight), 中等影响 (moderate), 较大影响 (considerable), 5 严重影响 (severe)"),
  w("Communication interference", "与他人交流", "Communicating with others", "--"),
  w("Attention disturbance", "集中注意力", "Concentrating", "--"),
  w("Overall annoyance", "烦恼情绪", "Feeling annoyed", "--"),
  w("Stress", "压力感", "Feeling stressed", "--"),
  w("Fatigue", "疲惫感", "Feeling tired", "--"),
  w("Vocal strain", "嗓音压力", "Strain on the voice", "--"),
  w("Headache", "感觉头痛", "Headache", "--"),
  mid, sub_head("Overall annoyance (caregiver form)", 4),
  w("Overall annoyance", "就诊期间，声环境是否会增加您的烦躁情绪？", "During the visit, does the sound environment increase your annoyance?", "1 完全没影响 (no impact) to 5 严重影响 (severe impact)"),
  mid, sub_head("Noise sensitivity (both forms)", 4),
  w("Stem", "最后，请根据您的日常感受，评价您自己对噪声的敏感程度", "Finally, rate your own sensitivity to noise from your everyday experience", "完全同意 (strongly agree) to 完全不同意 (strongly disagree); seven categories with 既不同意也不反对 (neither agree nor disagree) in the second version, six without it in the first"),
  w("Item 1", "当邻居很吵时，我会很烦躁", "I get annoyed when my neighbours are noisy", "--"),
  w("Item 2 (reversed)", "对于我来说，适应大多数噪声完全没困难", "I get used to most noises without much difficulty", "--"),
  w("Item 3", "我很难在一个吵闹的地方放松", "I find it hard to relax in a noisy place", "--"),
  w("Item 4", "如果有人制造的噪声让我无法入睡，或是不能好好工作，我会很抓狂", "I get mad at people who make noise that keeps me from falling asleep or getting work done", "--"),
  w("Item 5", "我对噪声敏感", "I am sensitive to noise", "--"),
  mid, sub_head("Characteristics", 4),
  w("Gender (both)", "您的性别是？男／女", "Gender: male / female", "Two categories"),
  w("Age (staff)", "您的年龄是？20--30岁／31--40岁／41--50岁／51--60岁／$\\geq$61岁", "Age: 20--30, 31--40, 41--50, 51--60, 61 years and over (the first version ended at 51--60)", "Ordered categories; 51 years and over pooled"),
  w("Age (caregivers)", "您的年龄是？$<$20／20--39／40--59／$>$60", "Age: under 20, 20--39, 40--59, over 60 years", "Ordered score 1 to 4"),
  w("Occupation (staff)", "您的岗位类别是？医生／护士", "Occupation: physician / nurse", "Two categories"),
  w("Tenure (staff)", "您的工作年限是？$\\leq$5年／6--10年／11--15年／16--20年／21--25年／26--30年／$\\geq$31年", "Years in the job: 5 or fewer, 6--10, 11--15, 16--20, 21--25, 26--30, 31 or more", "Ordered score 1 to 7"),
  w("Stay (caregivers)", "您今天在医院已停留的时间大约是？$<$1小时／1--2小时／2--3小时／$>$3小时", "Time spent in the hospital today: under 1 h, 1--2 h, 2--3 h, over 3 h", "Ordered score 1 to 4"),
  w("Repeat visit (caregivers)", "今天是您带孩子来就诊的第几天？第1天／2--3天／4--7天／超过一周", "Day of the current episode of care: first day, days 2--3, days 4--7, more than a week (first version: first day, under 3 days, over 3 days)", "First day versus a later day"))
writeLines(wrows, file.path(SITAB, "si_item_wording.tex")); cat("wrote si_item_wording.tex (", length(wrows), "rows )\n")

# --- A02 full role contrasts with sensitivities
rc <- OUTC("analysis_02_role_source_profiles", "role_contrasts.csv")
rs <- OUTC("analysis_02_role_source_profiles", "role_sensitivity.csv")
rw <- OUTC("analysis_02_role_source_profiles", "role_wave_interactions.csv")
VAR_TEX <- c(setNames(paste0(SRC_TEX, " annoyance"), paste0("SA_", 1:10, "_harmonised")),
             PNL_waiting_harmonised = "Waiting-area noise", PNL_consult_harmonised = "Consultation-room noise",
             PNL_infusion_harmonised = "Infusion-area noise", PNL_common = "Perceived noise (three-space mean)", SEA = "Overall annoyance")
rows <- sapply(rc$variable, function(v) { a <- rc[rc$variable == v, ]; o <- rs[rs$variable == v & rs$specification == "all four overlapping hospitals", ]
  s <- rs[rs$variable == v & rs$specification == "version-aware NSen", ]; w <- rw[rw$variable == v, ]
  rr(VAR_TEX[v], eci(a$estimate, a$low, a$high), fp(a$q), eci(o$estimate, o$low, o$high), eci(s$estimate, s$low, s$high), fnum(w$estimate, 2), fp(w$q)) })
frag(rows, row("Outcome", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "Estimate (95\\% CI)", "Estimate", "$q$"),
     "lcccccc", "si_role_contrasts.tex",
     extra_head = "& \\multicolumn{2}{c}{Primary ($n$ = 182)} & Four hospitals ($n$ = 193) & With noise sensitivity ($n$ = 182) & \\multicolumn{2}{c}{Role $\\times$ hospital} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-4}\\cmidrule(lr){5-5}\\cmidrule(lr){6-7}")

# --- A02 hospital-specific contrasts
hc <- OUTC("analysis_02_role_source_profiles", "hospital_role_contrasts.csv")
rows <- sapply(rc$variable, function(v) { a <- hc[hc$variable == v & hc$hospital == HOSP_ORDER[1], ]; b <- hc[hc$variable == v & hc$hospital == HOSP_ORDER[2], ]
  rr(VAR_TEX[v], eci(a$estimate, a$low, a$high), fp(a$p), eci(b$estimate, b$low, b$high), fp(b$p)) })
frag(rows, row("Outcome", "Estimate (95\\% CI)", "$p$", "Estimate (95\\% CI)", "$p$"), "lcccc", "si_role_contrasts_hospital.tex",
     extra_head = "& \\multicolumn{2}{c}{Chaoyang ($n$ = 127)} & \\multicolumn{2}{c}{Linyi TCM ($n$ = 55)} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-5}")

# --- A11 relative and rank contrasts, hospital-specific, role x hospital
relc <- OUTC("analysis_11_relative_source_priorities", "relative_source_role_contrasts.csv")
rank <- OUTC("analysis_11_relative_source_priorities", "rank_source_role_contrasts.csv")
relh <- OUTC("analysis_11_relative_source_priorities", "within_hospital_relative_sources.csv")
relw <- OUTC("analysis_11_relative_source_priorities", "relative_role_wave_interactions.csv")
rows <- sapply(SRC_ORDER, function(s) { a <- relc[relc$source == s, ]; b <- rank[rank$source == s, ]
  c1 <- relh[relh$source == s & relh$hospital == HOSP_ORDER[1], ]; c2 <- relh[relh$source == s & relh$hospital == HOSP_ORDER[2], ]; w <- relw[relw$source == s, ]
  rr(src_by_label(s), eci(a$estimate, a$low, a$high), fp(a$q), eci(b$estimate, b$low, b$high), fp(b$q),
     eci(c1$estimate, c1$low, c1$high), eci(c2$estimate, c2$low, c2$high), fnum(w$estimate, 2), fp(w$q)) })
frag(rows, row("Source", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$", "Chaoyang", "Linyi TCM", "Estimate", "$q$"),
     "lcccccccc", "si_relative_contrasts.tex",
     extra_head = "& \\multicolumn{2}{c}{Relative rating} & \\multicolumn{2}{c}{Within-person rank} & \\multicolumn{2}{c}{Relative rating, by hospital (95\\% CI)} & \\multicolumn{2}{c}{Role $\\times$ hospital} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}")

# --- A11 whole-profile permutation tests and role-classification information
wp <- OUTC("analysis_11_relative_source_priorities", "whole_profile_permutation.csv")
wh <- OUTC("analysis_11_relative_source_priorities", "within_hospital_profile_tests.csv")
cl <- OUTC("analysis_11_relative_source_priorities", "role_classification_performance.csv")
lo <- OUTC("analysis_11_relative_source_priorities", "leave_hospital_out_classification.csv")
MOD_TEX <- c(Hospital_gender = "Hospital and gender", Plus_mean_annoyance = "+ mean source annoyance", Plus_relative_profile = "+ ten relative ratings",
             Mean_and_gender = "Mean annoyance and gender", Relative_profile = "+ ten relative ratings")
rows <- c(sub_head("Permutation tests of the ten ratings together (1,000 permutations within hospital $\\times$ gender strata)", 5),
          rr("\\quad Relative ratings, matched sample", wp$n[1], fnum(wp$pseudo_F[1], 2), fpperm(wp$p_permutation[1]), fnum(wp$role_partial_R2[1], 3)),
          rr("\\quad Within-person ranks, matched sample", wp$n[2], fnum(wp$pseudo_F[2], 2), fpperm(wp$p_permutation[2]), fnum(wp$role_partial_R2[2], 3)),
          rr("\\quad Relative ratings, Chaoyang (Holm $p$)", wh$n[1], fnum(wh$pseudo_F[1], 2), fp(wh$p_holm[1]), "--"),
          rr("\\quad Relative ratings, Linyi TCM (Holm $p$)", wh$n[2], fnum(wh$pseudo_F[2], 2), fp(wh$p_holm[2]), "--"),
          mid, sub_head("Nested cross-validated role classification (AUC, balanced accuracy, Brier score)", 5),
          sapply(seq_len(nrow(cl)), function(i) rr(paste0("\\quad ", MOD_TEX[cl$model[i]]), 182, fnum(cl$AUC[i], 3), fnum(cl$balanced_accuracy[i], 3), fnum(cl$Brier[i], 3))),
          mid, sub_head("Leave-one-hospital-out classification (AUC, balanced accuracy, Brier score)", 5),
          sapply(seq_len(nrow(lo)), function(i) rr(paste0("\\quad ", HOSP_SHORT[lo$test_hospital[i]], ": ", MOD_TEX[lo$model[i]]), lo$n[i], fnum(lo$AUC[i], 3), fnum(lo$balanced_accuracy[i], 3), fnum(lo$Brier[i], 3))))
frag(rows, row("Test or model", "$n$", "Statistic", "$p$ or accuracy", "Partial $R^2$ or Brier"), "lcccc", "si_profile_tests.tex")

# --- A04 individual and joint source slopes
ind <- OUTC("analysis_04_source_associations", "individual_source_slopes.csv")
jnt <- OUTC("analysis_04_source_associations", "joint_source_slopes.csv")
br2 <- OUTC("analysis_04_source_associations", "source_block_R2.csv")
rows <- unlist(lapply(c("Caregiver", "HCW"), function(g) lapply(c("PNL_common", "SEA"), function(o) {
  b <- br2[br2$group == g & br2$outcome == o, ]
  c(sub_head(paste0(ROLE_TEX[g], ", ", tolower(OUT_TEX[o]), " ($n$ = ", b$n, "; $R^2$ ", fnum(b$base_R2, 2), " with controls, ", fnum(b$source_R2, 2), " with all ten sources)"), 5),
    sapply(1:10, function(i) { v <- paste0("SA_", i, "_harmonised"); a <- ind[ind$group == g & ind$outcome == o & ind$predictor == v, ]; j <- jnt[jnt$group == g & jnt$outcome == o & jnt$predictor == v, ]
      rr(paste0("\\quad ", SRC_TEX[i]), eci(a$estimate, a$low, a$high), fp(a$q), eci(j$estimate, j$low, j$high), fp(j$q)) })) })))
frag(rows, row("Source", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$"), "lcccc", "si_source_slopes.tex",
     extra_head = "& \\multicolumn{2}{c}{One source at a time (40 tests)} & \\multicolumn{2}{c}{All ten sources together (40 tests)} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-5}")

# --- A15 category shares (including the frequency x annoyance feature) and single-source shares
fam <- OUTC("analysis_15_source_relative_importance", "family_lmg_shares.csv")
src <- OUTC("analysis_15_source_relative_importance", "source_lmg_shares.csv")
BLK_TEX <- c(annoyance = "annoyance ratings", frequency_x_annoyance = "frequency $\\times$ annoyance products")
rows <- unlist(lapply(unique(paste(fam$group, fam$outcome, fam$block)), function(k) { p <- strsplit(k, " ")[[1]]
  d <- fam[fam$group == p[1] & fam$outcome == p[2] & fam$block == p[3], ]
  c(sub_head(paste0(ROLE_TEX[p[1]], ", ", tolower(OUT_TEX[p[2]]), ", ", BLK_TEX[p[3]], " ($n$ = ", d$n[1], "; source block $R^2$ = ", fnum(d$block_R2[1], 3), ", full model $R^2$ = ", fnum(d$full_R2[1], 3), ")"), 5),
    sapply(seq_len(nrow(d)), function(i) rr(paste0("\\quad ", d$label[i]), fnum(100 * d$share[i], 1), fci(100 * d$low[i], 100 * d$high[i], 1), fnum(d$p_rank_first[i], 3), fnum(d$lmg[i], 3)))) }))
frag(rows, row("Source category", "Share (\\%)", "95\\% interval", "P(ranks first)", "LMG $R^2$"), "lcccc", "si_family_lmg.tex")
rows <- unlist(lapply(unique(paste(src$group, src$outcome, src$block)), function(k) { p <- strsplit(k, " ")[[1]]
  d <- src[src$group == p[1] & src$outcome == p[2] & src$block == p[3], ]
  c(sub_head(paste0(ROLE_TEX[p[1]], ", ", tolower(OUT_TEX[p[2]]), ", ", BLK_TEX[p[3]], " ($n$ = ", d$n[1], ")"), 5),
    sapply(seq_len(nrow(d)), function(i) rr(paste0("\\quad ", src_by_label(d$label[i])), fnum(100 * d$share[i], 1), fci(100 * d$low[i], 100 * d$high[i], 1), fnum(d$p_rank_first[i], 3), fnum(d$lmg[i], 3)))) }))
frag(rows, row("Source", "Share (\\%)", "95\\% interval", "P(ranks first)", "LMG $R^2$"), "lcccc", "si_source_lmg.tex")

# --- A05 nested cross-validation and A15 leave-one-hospital-out prediction
pp <- OUTC("analysis_05_salience_prediction", "prediction_performance.csv")
lh <- OUTC("analysis_15_source_relative_importance", "leave_hospital_out_prediction.csv")
PM_TEX <- c(Baseline = "Hospital and demographics only", Source_annoyance = "+ ten source-annoyance ratings", Source_families = "+ four category means",
            Source_frequency = "+ ten source-frequency ratings", Frequency_and_annoyance = "+ frequency and annoyance (20 terms)", Frequency_x_annoyance = "+ ten frequency $\\times$ annoyance products")
rows <- c(unlist(lapply(c("Caregiver", "HCW"), function(g) lapply(c("PNL_common", "SEA"), function(o) { d <- pp[pp$group == g & pp$outcome == o, ]
  c(sub_head(paste0("Nested cross-validation: ", ROLE_TEX[g], ", ", tolower(OUT_TEX[o]), " (", d$predictions[1], " held-out predictions)"), 6),
    sapply(seq_len(nrow(d)), function(i) rr(paste0("\\quad ", PM_TEX[d$model[i]]), fnum(d$RMSE[i], 3), fnum(d$MAE[i], 3), fnum(d$CV_R2[i], 3), fnum(d$RMSE_improvement[i], 3), "--"))) }))),
  mid, sub_head("Leave-one-hospital-out, no hospital term: source model (baseline RMSE in the row label)", 6),
  sapply(seq_len(nrow(lh)), function(i) rr(paste0("\\quad ", ROLE_TEX[lh$group[i]], ", ", tolower(OUT_TEX[lh$outcome[i]]), ", ", HOSP_SHORT[lh$test_hospital[i]], " ($n$ = ", lh$n_test[i], "; baseline ", fnum(lh$baseline_RMSE[i], 3), ")"),
                                           fnum(lh$source_RMSE[i], 3), "--", "--", fnum(lh$improvement[i], 3), fnum(lh$improvement_recentred[i], 3))))
frag(rows, row("Model or held-out hospital", "RMSE", "MAE", "CV $R^2$", "Improvement", "\\makecell{Recentred\\\\improvement}"), "lccccc", "si_prediction.tex")

# --- A16 occupation: relative sources and profile test
ro <- OUTC("analysis_16_staff_occupation_and_lounge", "relative_source_occupation_contrasts.csv")
op <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_profile_permutation.csv")
rows <- c(sapply(seq_len(nrow(ro)), function(i) rr(src_by_label(ro$source[i]), eci(ro$estimate[i], ro$low[i], ro$high[i]), fp(ro$p[i]), fp(ro$q[i]))),
          mid, sub_head(paste0("Joint permutation test ($n$ = ", op$n, "; ", op$physicians, " physicians, ", op$nurses, " nurses): pseudo-$F$ = ", fnum(op$pseudo_F, 2), ", $p$ = ", fp(op$p_permutation), ", partial $R^2$ = ", fnum(op$occupation_partial_R2, 3)), 4))
frag(rows, row("Source (relative rating)", "Nurse $-$ physician (95\\% CI)", "$p$", "$q$"), "lccc", "si_occupation_sources.tex")

# --- A03 zone model: omnibus, estimates, Holm pairs
zo <- OUTC("analysis_03_zone_pattern", "zone_omnibus.csv"); ze <- OUTC("analysis_03_zone_pattern", "zone_estimates.csv")
zp <- OUTC("analysis_03_zone_pattern", "zone_pairwise_holm.csv"); rz <- OUTC("analysis_03_zone_pattern", "role_by_zone.csv")
TERM3 <- c(group = "Role", zone_rating = "Space", hospital = "Hospital", gender = "Gender", `group:zone_rating` = "Role $\\times$ space", `zone_rating:hospital` = "Space $\\times$ hospital")
rows <- c(sub_head("Type II tests (Satterthwaite d.f.)", 4),
          sapply(seq_len(nrow(zo)), function(i) rr(paste0("\\quad ", TERM3[zo$term[i]]), paste0(fnum(zo$`F value`[i], 2), " (", zo$NumDF[i], ", ", round(zo$DenDF[i]), ")"), fp(zo$`Pr(>F)`[i]), "")),
          mid, sub_head("Estimated marginal means (95\\% CI), averaged over the matched hospital composition", 4),
          sapply(seq_len(nrow(ze)), function(i) rr(paste0("\\quad ", ROLE_TEX[ze$group[i]], ", ", ZONE_TEX[ze$zone_rating[i]]), eci(ze$emmean[i], ze$lower.CL[i], ze$upper.CL[i]), "", "")),
          mid, sub_head("Pairwise space contrasts within role (Holm-adjusted $p$)", 4),
          sapply(seq_len(nrow(zp)), function(i) rr(paste0("\\quad ", ROLE_TEX[zp$group[i]], ": ", gsub(" - ", " $-$ ", zp$contrast[i])), paste0(fnum(zp$estimate[i], 2), " (", fnum(zp$SE[i], 2), ")"), fp(zp$p.value[i]), "")),
          mid, sub_head("Staff $-$ caregivers within each space (Holm-adjusted $p$ across the three spaces)", 4),
          sapply(seq_len(nrow(rz)), function(i) rr(paste0("\\quad ", ZONE_TEX[rz$zone_rating[i]]), paste0(fnum(rz$estimate[i], 2), " (", fnum(rz$SE[i], 2), ")"), fp(rz$p.value[i]), fp(rz$p_holm_all_zones[i]))))
frag(rows, row("Term, mean or contrast", "$F$ (d.f.) or estimate (SE or 95\\% CI)", "$p$", "Holm $p$"), "lccc", "si_zone_model.tex")

# --- A10 hospital x role x space
ho <- OUTC("analysis_10_coverage_robustness", "hospital_role_zone_omnibus.csv"); hcz <- OUTC("analysis_10_coverage_robustness", "hospital_role_zone_contrasts.csv")
em3 <- readr::read_csv(file.path(OUTP, "f3_hospital_role_zone_emmeans.csv"), show_col_types = FALSE)
TERMH <- c(TERM3, `group:hospital` = "Role $\\times$ hospital", `group:zone_rating:hospital` = "Role $\\times$ space $\\times$ hospital")
rows <- c(sub_head("Type II tests", 4),
          sapply(seq_len(nrow(ho)), function(i) rr(paste0("\\quad ", TERMH[ho$term[i]]), paste0(fnum(ho$`F value`[i], 2), " (", ho$NumDF[i], ", ", round(ho$DenDF[i]), ")"), fp(ho$`Pr(>F)`[i]), "")),
          mid, sub_head("Estimated marginal means (95\\% CI) by hospital, role and space", 4),
          sapply(seq_len(nrow(em3)), function(i) rr(paste0("\\quad ", em3$hospital[i], ", ", ROLE_TEX[em3$group[i]], ", ", ZONE_TEX[em3$zone_rating[i]]), eci(em3$emmean[i], em3$lower.CL[i], em3$upper.CL[i]), "", "")),
          mid, sub_head("Staff $-$ caregivers within each hospital and space (Holm-adjusted across six contrasts)", 4),
          sapply(seq_len(nrow(hcz)), function(i) rr(paste0("\\quad ", HOSP_SHORT[hcz$hospital[i]], ", ", ZONE_TEX[hcz$zone_rating[i]]), paste0(fnum(hcz$estimate[i], 2), " (", fnum(hcz$SE[i], 2), ")"), fp(hcz$p.value[i]), fp(hcz$p_holm[i]))))
frag(rows, row("Term, mean or contrast", "$F$ (d.f.) or estimate (SE or 95\\% CI)", "$p$", "Holm $p$"), "lccc", "si_hospital_zone.tex")

# --- A16 occupation x space
oo <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_zone_omnibus.csv"); oc <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_zone_contrasts.csv")
oe <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_zone_estimates.csv"); ow <- OUTC("analysis_16_staff_occupation_and_lounge", "zone_pairs_within_occupation.csv")
TERMO <- c(occupation = "Occupation", zone_rating = "Space", hospital = "Hospital", gender = "Gender", tenure = "Tenure", `occupation:zone_rating` = "Occupation $\\times$ space", `zone_rating:hospital` = "Space $\\times$ hospital")
rows <- c(sub_head("Type II tests", 4),
          sapply(seq_len(nrow(oo)), function(i) rr(paste0("\\quad ", TERMO[oo$term[i]]), paste0(fnum(oo$`F value`[i], 2), " (", oo$NumDF[i], ", ", round(oo$DenDF[i]), ")"), fp(oo$`Pr(>F)`[i]), "")),
          mid, sub_head("Estimated marginal means (95\\% CI)", 4),
          sapply(seq_len(nrow(oe)), function(i) rr(paste0("\\quad ", oe$occupation[i], "s, ", ZONE_TEX[oe$zone_rating[i]]), eci(oe$emmean[i], oe$lower.CL[i], oe$upper.CL[i]), "", "")),
          mid, sub_head("Nurses $-$ physicians within each space (Holm-adjusted across four)", 4),
          sapply(seq_len(nrow(oc)), function(i) rr(paste0("\\quad ", ZONE_TEX[oc$zone_rating[i]]), paste0(fnum(oc$estimate[i], 2), " (", fnum(oc$SE[i], 2), ")"), fp(oc$p.value[i]), fp(oc$p_holm[i]))),
          mid, sub_head("Pairwise space contrasts within occupation (Holm-adjusted $p$)", 4),
          sapply(seq_len(nrow(ow)), function(i) rr(paste0("\\quad ", c(`1` = "Physicians", `2` = "Nurses")[as.character(ow$occupation[i])], ": ", gsub(" - ", " $-$ ", ow$contrast[i])), paste0(fnum(ow$estimate[i], 2), " (", fnum(ow$SE[i], 2), ")"), fp(ow$p.value[i]), "")))
frag(rows, row("Term, mean or contrast", "$F$ (d.f.) or estimate (SE or 95\\% CI)", "$p$", "Holm $p$"), "lccc", "si_occupation_zone.tex")

# --- A14 individual-source x space interactions with zone-specific slopes
si14 <- OUTC("analysis_14_source_space_mapping", "source_zone_interactions.csv"); sz14 <- OUTC("analysis_14_source_space_mapping", "source_zone_slopes.csv")
rows <- unlist(lapply(c("Caregiver", "HCW"), function(g) c(sub_head(ROLE_TEX[g], 7),
  sapply(SRC_ORDER, function(s) { a <- si14[si14$group == g & si14$source == s, ]; b <- sz14[sz14$group == g & sz14$source == s, ]
    rr(paste0("\\quad ", src_by_label(s)), sapply(ZONE3, function(z) eci(b$estimate[b$zone == z], b$low[b$zone == z], b$high[b$zone == z])), fnum(a$F, 2), fp(a$p), fp(a$q)) }))))
frag(rows, row("Source", "Waiting area", "Consultation room", "Infusion area", "$F$", "$p$", "$q$"), "lcccccc", "si_source_zone.tex",
     extra_head = "& \\multicolumn{3}{c}{Change in the space's rating per annoyance point (95\\% CI)} & \\multicolumn{3}{c}{Source $\\times$ space (20 tests)} \\\\ \\cmidrule(lr){2-4}\\cmidrule(lr){5-7}")

# --- A20 acoustic descriptors by zone at the recorded segment length (mean and SD over eight
#     recordings; LAeq energy mean), with segment length and measurement days; values checked against A09
zap <- OUTC("analysis_20_revision_window_duration", "s4_original_duration_zones.csv")
zap09 <- OUTC("analysis_09_acoustic_structure", "zone_acoustic_profiles.csv")
stopifnot(nrow(zap) == 11, all(zap$recordings == 8), setequal(zap$zone, zap09$zone),
          max(abs(zap$LAeq_energy - zap09$LAeq_energy[match(zap$zone, zap09$zone)])) < 1e-9,
          max(abs(zap$L5_L95_mean_ears_mean - zap09$L5_L95_mean_ears_mean[match(zap$zone, zap09$zone)])) < 1e-9,
          max(abs(zap$F_mean_ears_sd - zap09$F_mean_ears_sd[match(zap$zone, zap09$zone)])) < 1e-9,
          all(zap$segment_minutes %in% c(1, 10)), sum(zap$segment_minutes == 10) == 5)
ms <- function(m, s, d = 1) paste0(fnum(m, d), " (", fnum(s, d), ")")
rows <- sapply(seq_len(nrow(zap)), function(i) { r <- zap[i, ]
  rr(ZONE11_SHORT[r$zone], r$segment_minutes, r$days, fnum(r$LAeq_energy, 1), ms(r$LAeq_mean_ears_mean, r$LAeq_mean_ears_sd), ms(r$L5_mean_ears_mean, r$L5_mean_ears_sd), ms(r$L95_mean_ears_mean, r$L95_mean_ears_sd), ms(r$L5_L95_mean_ears_mean, r$L5_L95_mean_ears_sd),
     ms(r$N_mean_ears_mean, r$N_mean_ears_sd), ms(r$N5_mean_ears_mean, r$N5_mean_ears_sd), ms(r$N95_mean_ears_mean, r$N95_mean_ears_sd),
     ms(r$S_mean_ears_mean, r$S_mean_ears_sd, 2), ms(r$S5_mean_ears_mean, r$S5_mean_ears_sd, 2), ms(r$S95_mean_ears_mean, r$S95_mean_ears_sd, 2), ms(r$R_mean_ears_mean, r$R_mean_ears_sd, 2), ms(r$F_mean_ears_mean, r$F_mean_ears_sd, 2)) })
frag(rows, row("Zone", "\\makecell{Segment\\\\(min)}", "Days", "\\makecell{$L_{\\mathrm{Aeq}}$\\\\energy}", "$L_{\\mathrm{Aeq}}$", "$L_{\\mathrm{A5}}$", "$L_{\\mathrm{A95}}$", "$L_{\\mathrm{A5}}-L_{\\mathrm{A95}}$", "$N$", "$N_5$", "$N_{95}$", "$S$", "$S_5$", "$S_{95}$", "$R$", "$F$"),
     "lccccccccccccccc", "si_acoustic_zones.tex")

# --- A09 ear agreement
ea <- OUTC("analysis_09_acoustic_structure", "ear_agreement.csv")
EAR_TEX <- c(LAeq = "$L_{\\mathrm{Aeq}}$", L5 = "$L_{\\mathrm{A5}}$", L95 = "$L_{\\mathrm{A95}}$", N = "$N$", N5 = "$N_5$", N95 = "$N_{95}$", S = "$S$", S5 = "$S_5$", S95 = "$S_{95}$", R = "$R$", F = "$F$")
rows <- sapply(seq_len(nrow(ea)), function(i) rr(EAR_TEX[ea$metric[i]], ea$pairs[i], fnum(ea$mean_L_minus_R[i], 3), fnum(ea$mean_abs_difference[i], 3), fnum(ea$max_abs_difference[i], 2), fnum(ea$rho[i], 3), fnum(ea$ICC_absolute_agreement[i], 3)))
frag(rows, row("Descriptor", "Pairs", "\\makecell{Mean\\\\left $-$ right}", "\\makecell{Mean\\\\$|$difference$|$}", "\\makecell{Max\\\\$|$difference$|$}", "\\makecell{Spearman\\\\$\\rho$}", "\\makecell{ICC (absolute\\\\agreement)}"), "lcccccc", "si_ear_agreement.tex")

# --- A20 level and fluctuation at a common one-minute duration, with ranks across twelve variants
cw <- OUTC("analysis_20_revision_window_duration", "s19_common_window_zones.csv")
rcw <- OUTC("analysis_20_revision_window_duration", "rank_correlations.csv")
zs <- OUTC("analysis_20_revision_window_duration", "zone_sensitivity.csv")
STD12 <- c("primary", "left", "right", "medians", paste0("omit_position_", 1:8))
stopifnot(nrow(cw) == 11, all(cw$variants == 12), sum(cw$window_count) == 448, all(STD12 %in% rcw$variant))
r12 <- rcw[rcw$variant %in% STD12, ]
rng <- function(a, b) ifelse(a == b, as.character(a), paste0(a, "--", b))
sgn <- function(x) sub("^-", "$-$", as.character(x))
rows <- c(sapply(seq_len(nrow(cw)), function(i) { r <- cw[i, ]
  rr(ZONE11_SHORT[r$zone], r$window_count, fnum(r$LAeq, 1), fnum(r$L95, 1), fnum(r$fluctuation, 1), r$level_rank, r$fluctuation_rank, sgn(r$shift),
     rng(r$level_rank_min, r$level_rank_max), rng(r$fluctuation_rank_min, r$fluctuation_rank_max), paste0(r$frontier_count, " / 12")) }),
  mid, sub_head(paste0("Average level against fluctuation, Spearman $\\rho$: primary ", fnum(r12$level_fluctuation_rho[r12$variant == "primary"], 2), "; range ", fnum(min(r12$level_fluctuation_rho), 2), " to ", fnum(max(r12$level_fluctuation_rho), 2)), 11),
  sub_head(paste0("Average level against background level, Spearman $\\rho$: primary ", fnum(r12$level_background_rho[r12$variant == "primary"], 2), "; range ", fnum(min(r12$level_background_rho), 2), " to ", fnum(max(r12$level_background_rho), 2)), 11),
  { b <- zs[zs$variant == "omit_blood_rec3" & zs$zone == "Blood Collection Room", ]; f <- zs[zs$variant == "full_windows_only", ]; o <- zs[zs$variant == "omit_two_rooms", ]
    stopifnot(o$fluctuation_rank[o$zone == "Shared Consultation Room"] == 1,
              all(f$level_rank[match(cw$zone, f$zone)] == cw$level_rank), all(f$fluctuation_rank[match(cw$zone, f$zone)] == cw$fluctuation_rank))
    sub_head(paste0("Blood collection room with one recording omitted (Supplementary Methods): ", fnum(b$LAeq, 1), " dB(A), fluctuation ", fnum(b$fluctuation, 1), " dB (rank ", b$fluctuation_rank, ")"), 11) })
frag(rows, row("Zone", "Windows", "\\makecell{Average\\\\level\\\\(dB(A))}", "\\makecell{Background\\\\level\\\\(dB(A))}", "\\makecell{Fluctuation\\\\(dB)}", "\\makecell{Level\\\\rank}", "\\makecell{Fluctuation\\\\rank}", "Shift",
               "\\makecell{Level rank\\\\range}", "\\makecell{Fluctuation\\\\rank range}", "Frontier"), "lcccccccccc", "si_common_window.tex")

# --- A09/A10 acoustic PCA
pl <- OUTC("analysis_09_acoustic_structure", "zone_PCA_loadings.csv"); pv <- OUTC("analysis_09_acoustic_structure", "zone_PCA_variance.csv"); pc <- OUTC("analysis_10_coverage_robustness", "PCA_coverage.csv")
FEAT_TEX <- c(LAeq_mean_ears = "$L_{\\mathrm{Aeq}}$", N_mean_ears = "$N$", S_mean_ears = "$S$", R_mean_ears = "$R$", F_mean_ears = "$F$", L95_mean_ears = "$L_{\\mathrm{A95}}$", L5_L95_mean_ears = "$L_{\\mathrm{A5}}-L_{\\mathrm{A95}}$")
rows <- c(sapply(seq_len(nrow(pl)), function(i) rr(FEAT_TEX[pl$feature[i]], fnum(pl$PC1[i], 2), fnum(pl$PC2[i], 2), fnum(pl$PC3[i], 2))),
          mid, rr("Variance fraction", fnum(pv$variance_fraction[1], 3), fnum(pv$variance_fraction[2], 3), fnum(pv$variance_fraction[3], 3)),
          rr("Without the staff lounge (seven descriptors)", fnum(pc$PC1_fraction[pc$specification == "without_lounge_seven"], 3), fnum(pc$PC2_fraction[pc$specification == "without_lounge_seven"], 3), "--"),
          rr("Five core descriptors, all zones", fnum(pc$PC1_fraction[pc$specification == "all_zones_five"], 3), fnum(pc$PC2_fraction[pc$specification == "all_zones_five"], 3), "--"))
frag(rows, row("Descriptor", "PC1", "PC2", "PC3"), "lccc", "si_acoustic_pca.tex")

# --- A17 exceedance counts
ex <- OUTC("analysis_17_perception_measurement_concordance", "threshold_exceedance_by_zone.csv")
rows <- sapply(seq_len(nrow(ex)), function(i) rr(ZONE11_SHORT[ex$zone[i]], ex$LAeq_above_60[i], ex$LAeq_above_65[i], ex$LAeq_above_70[i], ex$LAeq_above_75[i], ex$L95_above_55[i], ex$L95_above_60[i], ex$L95_above_65[i], paste0(fnum(ex$LAeq_min[i], 1), "--", fnum(ex$LAeq_max[i], 1))))
frag(rows, row("Zone", "$>$60", "$>$65", "$>$70", "$>$75", "$>$55", "$>$60", "$>$65", "$L_{\\mathrm{Aeq}}$ range"), "lcccccccc", "si_exceedance.tex",
     extra_head = "& \\multicolumn{4}{c}{$L_{\\mathrm{Aeq}}$ above threshold (dB(A))} & \\multicolumn{3}{c}{$L_{\\mathrm{A95}}$ above threshold (dB(A))} & \\\\ \\cmidrule(lr){2-5}\\cmidrule(lr){6-8}")

# --- A17 perceived ratings at the measured hospital
pz <- OUTC("analysis_17_perception_measurement_concordance", "perceived_zone_ratings_measured_hospital.csv")
tz <- OUTC("analysis_17_perception_measurement_concordance", "within_person_top_zone.csv"); po <- OUTC("analysis_17_perception_measurement_concordance", "within_person_pairwise_ordering.csv")
rows <- c(sub_head("Mean rating (bootstrap 95\\% CI) and share rating the space 8 or above", 4),
          sapply(seq_len(nrow(pz)), function(i) rr(paste0("\\quad ", ROLE_TEX[pz$group[i]], ", ", ZONE_TEX[pz$zone[i]], " ($n$ = ", pz$n[i], ")"), eci(pz$mean[i], pz$low[i], pz$high[i]), fnum(100 * pz$share_8_or_more[i], 1), pz$perceived_rank[i])),
          mid, sub_head("Each respondent's highest-rated space, share (\\%)", 4),
          sapply(seq_len(nrow(tz)), function(i) rr(paste0("\\quad ", ROLE_TEX[tz$group[i]], ": ", tz$top[i]), tz$n[i], fnum(100 * tz$share[i], 1), "")),
          mid, sub_head("Within-person orderings, share (\\%)", 4),
          unlist(lapply(seq_len(nrow(po)), function(i) c(
            rr(paste0("\\quad ", ROLE_TEX[po$group[i]], ": waiting above infusion"), "", fnum(100 * po$waiting_above_infusion[i], 1), ""),
            rr(paste0("\\quad ", ROLE_TEX[po$group[i]], ": infusion above waiting"), "", fnum(100 * po$infusion_above_waiting[i], 1), ""),
            rr(paste0("\\quad ", ROLE_TEX[po$group[i]], ": waiting above consultation"), "", fnum(100 * po$waiting_above_consultation[i], 1), ""),
            rr(paste0("\\quad ", ROLE_TEX[po$group[i]], ": infusion above consultation"), "", fnum(100 * po$infusion_above_consultation[i], 1), "")))))
ms22 <- OUTC("analysis_20_revision_window_duration", "s22_rated_spaces.csv") %>% filter(group == "HCW")
stopifnot(nrow(ms22) == 3, setequal(ms22$zone, ZONE3))
rows <- c(rows, mid, sub_head("Measured average level, dB(A), and one-minute fluctuation, dB, of the rated spaces", 4),
          sapply(ZONE3, function(z) { r <- ms22[ms22$zone == z, ]
            rr(paste0("\\quad ", ZONE_TEX[z], " (", r$recordings, " recordings)"), fnum(r$LAeq, 1), fnum(r$fluctuation, 1), "") }))
frag(rows, row("Role and space", "Mean (95\\% CI), $n$ or level", "Share $\\geq$8 (\\%), share or fluctuation", "Rank"), "lccc", "si_perceived_measured.tex")

# --- A06/A10 staff responses under further adjustment (q for every set: A06 saved p only for the two intermediate sets)
s6 <- OUTC("analysis_06_noise_impacts", "PNL_impact_slopes.csv"); s6a <- OUTC("analysis_06_noise_impacts", "PNL_with_source_annoyance.csv")
s6n <- OUTC("analysis_06_noise_impacts", "PNL_with_NSen.csv"); s10 <- OUTC("analysis_10_coverage_robustness", "staff_with_annoyance_and_NSen.csv")
stopifnot(nrow(s6a) == 7, nrow(s6n) == 7, nrow(s10) == 7, max(abs(p.adjust(s10$p, "BH") - s10$q)) < 1e-12)
s6a$q <- p.adjust(s6a$p, "BH"); s6n$q <- p.adjust(s6n$p, "BH")
cell <- function(d, o) c(eci(d$estimate[d$outcome == o], d$low[d$outcome == o], d$high[d$outcome == o]), fp(d$q[d$outcome == o]))
rows <- sapply(RESP_ORDER, function(o) rr(RESP_TEX[o], cell(s6, o), cell(s6a, o), cell(s6n, o), cell(s10, o)))
frag(rows, row("Response", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$"), "lcccccccc", "si_staff_responses_adjusted.tex",
     extra_head = "& \\multicolumn{2}{c}{Primary} & \\multicolumn{2}{c}{+ mean source annoyance} & \\multicolumn{2}{c}{+ noise sensitivity} & \\multicolumn{2}{c}{+ both} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}")

# --- A10 ordinal
od <- OUTC("analysis_10_coverage_robustness", "ordinal_staff_impacts.csv")
rows <- sapply(RESP_ORDER, function(o) { r <- od[od$outcome == o, ]; rr(RESP_TEX[o], fnum(r$log_OR, 3), eci(r$OR, r$low, r$high), fp(r$p), fp(r$q)) })
frag(rows, row("Response", "Log-odds per point", "Odds ratio (95\\% CI)", "$p$", "$q$"), "lcccc", "si_ordinal.tex")

# --- A12 specificity
sp <- OUTC("analysis_12_communication_specificity", "response_specificity_slopes.csv"); sf <- OUTC("analysis_12_communication_specificity", "specificity_fully_adjusted.csv")
CON_TEX <- c(communication_specific = "Communication minus the other five impacts", task_interference_specific = "Communication and attention minus stress, fatigue, vocal strain and headache")
PRED_TEX <- c(PNL_common = "Perceived noise", SA_human = "Human-voice annoyance", SA_media = "Media-playback annoyance", SA_operations = "Operational-sound annoyance", SA_outdoor = "Outdoor annoyance")
rows <- c(unlist(lapply(names(CON_TEX), function(o) c(sub_head(CON_TEX[o], 4), sapply(which(sp$outcome == o), function(i) rr(paste0("\\quad ", PRED_TEX[sp$predictor[i]]), eci(sp$estimate[i], sp$low[i], sp$high[i]), fp(sp$p[i]), fp(sp$q[i])))))),
          mid, sub_head("Perceived noise with all four source categories also in the model", 4),
          sapply(seq_len(nrow(sf)), function(i) rr(paste0("\\quad ", c(communication_specific = "Communication-specific contrast", task_interference_specific = "Task-interference contrast")[sf$outcome[i]]), eci(sf$estimate[i], sf$low[i], sf$high[i]), fp(sf$p[i]), "--")))
frag(rows, row("Contrast and predictor", "Estimate (95\\% CI)", "$p$", "$q$"), "lccc", "si_specificity.tex")

# --- A16 occupation responses at equal perceived noise
orr <- OUTC("analysis_16_staff_occupation_and_lounge", "occupation_response_contrasts.csv")
rows <- sapply(RESP_ORDER, function(o) { r <- orr[orr$outcome == o, ]; rr(RESP_TEX[o], eci(r$estimate, r$low, r$high), fp(r$p), fp(r$q)) })
frag(rows, row("Response", "Nurse $-$ physician (95\\% CI)", "$p$", "$q$"), "lccc", "si_occupation_responses.tex")

# --- A16 lounge: descriptives, then the three slope specifications
ld <- OUTC("analysis_16_staff_occupation_and_lounge", "lounge_descriptives.csv"); lu <- OUTC("analysis_16_staff_occupation_and_lounge", "lounge_response_slopes_unadjusted.csv")
la <- OUTC("analysis_16_staff_occupation_and_lounge", "lounge_response_slopes_adjusted.csv"); cg16 <- OUTC("analysis_16_staff_occupation_and_lounge", "common_response_slopes_given_lounge.csv")
rows <- sapply(seq_len(nrow(ld)), function(i) rr(ifelse(ld$hospital[i] == "All sizeable strata", "All three hospitals", HOSP_SHORT[ld$hospital[i]]), ld$n[i], fnum(ld$lounge_mean[i], 2), fnum(ld$common_mean[i], 2), fnum(100 * ld$share_lounge_below_common[i], 1), fnum(100 * ld$share_lounge_at_most_3[i], 1), ifelse(is.na(ld$gap_mean[i]), "--", eci(ld$gap_mean[i], ld$gap_low[i], ld$gap_high[i]))))
frag(rows, row("Hospital", "$n$", "\\makecell{Lounge\\\\mean}", "\\makecell{Clinical\\\\mean}", "\\makecell{Lounge below\\\\clinical (\\%)}", "\\makecell{Lounge\\\\$\\leq$3 (\\%)}", "\\makecell{Lounge $-$ clinical\\\\(95\\% CI)}"), "lcccccc", "si_lounge_descriptives.tex")
l19 <- OUTC("analysis_19_post_review_lounge_adjustment", "lounge_slopes_further_adjustment.csv"); l19 <- l19[l19$specification == "with_both", ]
stopifnot(nrow(l19) == 7)
rows <- sapply(RESP_ORDER, function(o) rr(RESP_TEX[o], eci(lu$estimate[lu$outcome == o], lu$low[lu$outcome == o], lu$high[lu$outcome == o]), fp(lu$p[lu$outcome == o]),
                                          eci(la$estimate[la$outcome == o], la$low[la$outcome == o], la$high[la$outcome == o]), fp(la$q[la$outcome == o]),
                                          eci(l19$estimate[l19$outcome == o], l19$low[l19$outcome == o], l19$high[l19$outcome == o]), fp(l19$q[l19$outcome == o]),
                                          eci(cg16$estimate[cg16$outcome == o], cg16$low[cg16$outcome == o], cg16$high[cg16$outcome == o]), fp(cg16$p[cg16$outcome == o])))
frag(rows, row("Response", "Estimate (95\\% CI)", "$p$", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$q$", "Estimate (95\\% CI)", "$p$"), "lcccccccc", "si_lounge_slopes.tex",
     extra_head = "& \\multicolumn{2}{c}{Lounge alone} & \\multicolumn{2}{c}{Lounge, given clinical noise} & \\multicolumn{2}{c}{\\makecell{Lounge, given clinical noise, mean\\\\source annoyance and noise sensitivity}} & \\multicolumn{2}{c}{Clinical noise, given lounge} \\\\ \\cmidrule(lr){2-3}\\cmidrule(lr){4-5}\\cmidrule(lr){6-7}\\cmidrule(lr){8-9}")

# --- A08/A10 encounter sensitivity
en <- OUTC("analysis_08_encounter_demographics", "encounter_with_NSen.csv"); rv <- OUTC("analysis_10_coverage_robustness", "repeat_visit_specifications.csv")
SPEC_TEX <- c(primary = "Primary (ordered categories)", categorical = "Categorical age and stay", with_PNL = "+ perceived noise", with_sources_and_PNL = "+ perceived noise and mean source annoyance", with_NSen = "+ noise sensitivity (version-aware)")
rv <- rv[!(rv$specification == "with_PNL" & rv$outcome == "PNL_common"), ]   # the outcome cannot be its own predictor: that row duplicates the primary model
spec_tex <- function(sp, out) if (out == "PNL_common" && sp == "with_sources_and_PNL") "+ mean source annoyance" else SPEC_TEX[[sp]]
rows <- c(sub_head("All ten screen terms with version-aware noise sensitivity added", 4),
          sapply(seq_len(nrow(en)), function(i) rr(paste0("\\quad ", ROLE_TEX[en$group[i]], ", ", tolower(OUT_TEX[en$outcome[i]]), ": ", TERM_TEX[en$term[i]]), eci(en$estimate[i], en$low[i], en$high[i]), fp(en$p[i]), "")),
          mid, sub_head("Repeat visit (vs first day) under alternative specifications, caregivers ($n$ = 121)", 4),
          sapply(seq_len(nrow(rv)), function(i) rr(paste0("\\quad ", tolower(OUT_TEX[rv$outcome[i]]), ": ", spec_tex(rv$specification[i], rv$outcome[i])), eci(rv$estimate[i], rv$low[i], rv$high[i]), fp(rv$p[i]), fnum(rv$r2[i], 3))))
frag(rows, row("Model and term", "Estimate (95\\% CI)", "$p$", "$R^2$"), "lccc", "si_encounter_sensitivity.tex")

# --- A10 reliability
rl <- OUTC("analysis_10_coverage_robustness", "reliability_feature_coverage.csv")
BLK2 <- c(SA_ten = "Ten source-annoyance ratings", PNL_three = "Three clinical-space ratings", SS_ten = "Ten source-frequency ratings", Impacts_six = "Six staff impacts", NSen_five = "Five noise-sensitivity items")
rows <- sapply(seq_len(nrow(rl)), function(i) rr(paste0(sub(" verified subset", "", ROLE_TEX[sub(" verified subset", "", rl$group[i])]), ": ", BLK2[rl$block[i]]), rl$n[i], rl$items[i], fnum(rl$alpha[i], 2), fnum(100 * rl$first_PC_fraction[i], 1), rl$components_eigenvalue_gt1[i]))
frag(rows, row("Role and block", "$n$", "Items", "Cronbach's $\\alpha$", "\\makecell{First\\\\component (\\%)}", "\\makecell{Eigenvalues\\\\$>$1}"), "lccccc", "si_reliability.tex")

cat("tables done\n")
