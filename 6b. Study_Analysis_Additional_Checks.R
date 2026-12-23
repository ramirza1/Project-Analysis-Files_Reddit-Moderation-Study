# ==================================================
# ADDITIONAL CHECKS BEFORE SUBMISSION
#
# 1. Alignment gap (opposed minus aligned) overall and at each
#    civility level, with 95% CIs.
# 2. Direct test of whether the alignment gap differs by party
#    (party x alignment). Replaces comparing one party's significant
#    effect with the other's non-significant one.
# 3. Overall party difference in recognition and severity.
# 4. Alignment gap in severity among FLAGGED posts only. Both outcomes
#    come from one response item, so this asks whether severity adds
#    anything beyond recognition. Conditional on flagging, which
#    alignment itself affects, so read it as descriptive.
# 5. Aligned political posts vs the non-political baseline. Asks whether
#    the political gap is only a reaction to opposed content.
# 6. Sizes of the six order blocks against equal allocation.
# 7. Alignment gap among participants who flagged the clear spam post
#    (filler S1), used as an attention check. Not preregistered.
#
# Input:  Input_data_long/Moderation_Data_Long_Format.rds (script 1)
# Output: csv_output_results/Checks_*.csv,
#         txt_output_full_results/Additional_Checks_Results.txt
# Run standalone, before script 7.
# ==================================================

library(tidyverse)
library(lme4)
library(lmerTest)

df_long <- readRDS("Input_data_long/Moderation_Data_Long_Format.rds")

civ_levels <- c("Civil", "Borderline", "Uncivil")

df_political <- df_long %>%
  filter(ContentType == "Political") %>%
  mutate(
    Party     = if_else(str_starts(as.character(PoliticalLeaning), "Dem"),
                        "Democrat", "Republican"),
    Civility  = factor(as.character(Civility), levels = civ_levels),
    Alignment = factor(as.character(Alignment), levels = c("Aligned", "Opposed"))
  )

df_baseline <- df_long %>%
  filter(ContentType == "Baseline") %>%
  mutate(Civility = factor(as.character(Civility), levels = civ_levels))

# Every participant should have six political and three baseline rows
stopifnot(
  all(count(df_political, ParticipantID)$n == 6),
  all(count(df_baseline,  ParticipantID)$n == 3)
)

dvs <- c("ViolationRecognition", "EnforcementSeverity")

# Mean of within-person differences, with a paired t-test
gap_row <- function(d) {
  tt <- t.test(d)
  tibble(N = length(d), Gap = mean(d), CI_low = tt$conf.int[1],
         CI_high = tt$conf.int[2], t = unname(tt$statistic),
         df = unname(tt$parameter), p = tt$p.value, dz = mean(d) / sd(d))
}

# One opposed-minus-aligned difference per person
person_gap <- function(df, dv) {
  df %>%
    group_by(ParticipantID, Party, Alignment) %>%
    summarise(m = mean(.data[[dv]]), .groups = "drop") %>%
    pivot_wider(names_from = Alignment, values_from = m) %>%
    mutate(d = Opposed - Aligned)
}


## 1. ALIGNMENT GAP, OVERALL AND BY CIVILITY LEVEL

gap_civility <- map_dfr(dvs, function(dv) {
  bind_rows(
    gap_row(person_gap(df_political, dv)$d) %>% mutate(Civility = "Overall"),
    map_dfr(civ_levels, ~ gap_row(
      person_gap(filter(df_political, Civility == .x), dv)$d) %>%
        mutate(Civility = .x))
  ) %>% mutate(DV = dv)
}) %>% relocate(DV, Civility)


## 2. DOES THE ALIGNMENT GAP DIFFER BY PARTY?
# With two alignment levels, a Welch test on person-level gaps tests the
# party x alignment interaction without assuming equal variances.

party_gap <- map_dfr(dvs, function(dv) {
  g   <- person_gap(df_political, dv)
  dem <- g$d[g$Party == "Democrat"]; rep <- g$d[g$Party == "Republican"]
  tt  <- t.test(dem, rep)
  tibble(DV = dv, N_Dem = length(dem), N_Rep = length(rep),
         Gap_Dem = mean(dem), Gap_Rep = mean(rep),
         Diff = mean(dem) - mean(rep), CI_low = tt$conf.int[1],
         CI_high = tt$conf.int[2], t = unname(tt$statistic),
         df = unname(tt$parameter), p = tt$p.value)
})


## 3. OVERALL PARTY DIFFERENCE

party_main <- map_dfr(dvs, function(dv) {
  m   <- df_political %>% group_by(ParticipantID, Party) %>%
    summarise(m = mean(.data[[dv]]), .groups = "drop")
  dem <- m$m[m$Party == "Democrat"]; rep <- m$m[m$Party == "Republican"]
  tt  <- t.test(rep, dem)
  tibble(DV = dv, Mean_Dem = mean(dem), Mean_Rep = mean(rep),
         Diff = mean(rep) - mean(dem), CI_low = tt$conf.int[1],
         CI_high = tt$conf.int[2], p = tt$p.value)
})


## 4. SEVERITY AMONG FLAGGED POSTS ONLY
# People flag different numbers of posts, so this uses a mixed model with
# a participant random intercept, as in script 6. A model with participant
# fixed effects (purely within-person) is reported as a check on it.

df_flagged <- filter(df_political, ViolationRecognition == 1)

m_flag <- lmer(EnforcementSeverity ~ Civility + Alignment + (1 | ParticipantID),
               data = df_flagged, REML = TRUE)
stopifnot(length(m_flag@optinfo$conv$lme4) == 0)

co <- summary(m_flag)$coefficients["AlignmentOpposed", ]
tc <- qt(0.975, co["df"])

m_flag_fe <- lm(EnforcementSeverity ~ Civility + Alignment + factor(ParticipantID),
                data = df_flagged)
fe_b  <- coef(m_flag_fe)[["AlignmentOpposed"]]
fe_ci <- confint(m_flag_fe, "AlignmentOpposed")

flagged <- tibble(
  Model   = c("Mixed model (random intercept)", "Participant fixed effects"),
  N_obs   = nrow(df_flagged),
  N_part  = n_distinct(df_flagged$ParticipantID),
  Gap     = c(co["Estimate"], fe_b),
  CI_low  = c(co["Estimate"] - tc * co["Std. Error"], fe_ci[1]),
  CI_high = c(co["Estimate"] + tc * co["Std. Error"], fe_ci[2]),
  p       = c(co["Pr(>|t|)"],
              summary(m_flag_fe)$coefficients["AlignmentOpposed", 4])
)


## 5. ALIGNED POLITICAL POSTS VS NON-POLITICAL BASELINE

aligned_vs_np <- map_dfr(dvs, function(dv) {
  map_dfr(civ_levels, function(civ) {
    a <- df_political %>% filter(Civility == civ, Alignment == "Aligned") %>%
      select(ParticipantID, a = all_of(dv))
    b <- df_baseline %>% filter(Civility == civ) %>%
      select(ParticipantID, b = all_of(dv))
    j <- inner_join(a, b, by = "ParticipantID")
    gap_row(j$a - j$b) %>%
      mutate(DV = dv, Civility = civ, Mean_Aligned = mean(j$a),
             Mean_NonPolitical = mean(j$b))
  })
}) %>%
  group_by(DV) %>% mutate(p_holm = p.adjust(p, "holm")) %>% ungroup() %>%
  relocate(DV, Civility, Mean_Aligned, Mean_NonPolitical)


## 6. ORDER BLOCK SIZES

blocks    <- df_political %>% distinct(ParticipantID, Order) %>% count(Order)
chi       <- chisq.test(blocks$n)
block_tab <- tibble(ChiSq = unname(chi$statistic), df = unname(chi$parameter),
                    p = chi$p.value, Min_n = min(blocks$n), Max_n = max(blocks$n))



## 7. PARTICIPANTS WHO FLAGGED THE CLEAR SPAM POST

spam <- filter(df_long, Condition == "S1")
stopifnot(nrow(spam) == n_distinct(df_political$ParticipantID))
attentive_ids <- spam$ParticipantID[spam$ViolationRecognition == 1]

attentive <- map_dfr(dvs, function(dv) {
  gap_row(person_gap(filter(df_political, ParticipantID %in% attentive_ids), dv)$d) %>%
    mutate(DV = dv, Share_flagged_spam = length(attentive_ids) / nrow(spam))
}) %>% relocate(DV)


## SAVE

write_csv(gap_civility,  "csv_output_results/Checks_AlignmentGap_ByCivility.csv")
write_csv(party_gap,     "csv_output_results/Checks_AlignmentGap_ByParty.csv")
write_csv(party_main,    "csv_output_results/Checks_PartyDifference.csv")
write_csv(flagged,       "csv_output_results/Checks_Severity_FlaggedOnly.csv")
write_csv(aligned_vs_np, "csv_output_results/Checks_Aligned_vs_NonPolitical.csv")
write_csv(block_tab,     "csv_output_results/Checks_BlockSizes.csv")
write_csv(attentive,     "csv_output_results/Checks_AlignmentGap_Attentive.csv")

report <- function() {
  show <- function(title, x) {
    cat("\n--- ", title, " ---\n", sep = "")
    print(as.data.frame(x), digits = 3, row.names = FALSE)
  }
  cat("ADDITIONAL CHECKS\n")
  cat("Participants:", n_distinct(df_political$ParticipantID), "\n")
  show("1. Alignment gap (opposed - aligned), overall and by civility", gap_civility)
  show("2. Alignment gap by party (Welch test on person-level gaps)", party_gap)
  show("3. Overall party difference (Republican - Democrat)", party_main)
  show("4. Severity gap among flagged posts only, adjusted for civility", flagged)
  show("5. Aligned political - non-political, by civility", aligned_vs_np)
  show("6. Order blocks", blocks)
  show("6. Order blocks vs equal allocation", block_tab)
  show("7. Alignment gap among participants who flagged the clear spam post", attentive)
}

report()
sink("txt_output_full_results/Additional_Checks_Results.txt")
report()
sink()
