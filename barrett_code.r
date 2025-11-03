#Packages
library(stargazer)
library(survival)
library(haven)      
library(data.table) 
library(fixest)     
library(ggplot2)    

##### Pagalyan's Original Replication Code

data <- read.csv("C:/Users/emmac/OneDrive/Desktop/J3 - Replication Files/final_data_paglayan_repeat wars columns revised.csv")
dt <- as.data.table(data)

# --- Create variables ---
dt[, everCW := !is.na(begin_yr)]
dt[, yeargphcent := year - begin_yr]        

# Restrict to -10 to +20 window
dt <- dt[is.na(yeargphcent) | (yeargphcent >= -10 & yeargphcent <= 20)]
dt[is.na(yeargphcent), yeargphcent := year]

# Pre-period: pre2-pre10 (pre1 omitted as baseline)
for(n in 2:10) dt[, paste0("pre", n) := as.integer(yeargphcent == -n)]

# Post-period: post0-post20
for(n in 0:20) dt[, paste0("post", n) := as.integer(yeargphcent == n)]

# --- Event-study regression ---
pre_vars <- paste0("pre", 2:10)
post_vars <- paste0("post", 0:20)
all_vars <- c(pre_vars, post_vars)

event_formula <- as.formula(
  paste("primratio ~", paste(all_vars, collapse = " + "), "| Countryid + year")
)

event_reg <- feols(fml = event_formula, cluster = ~Countryid, data = dt)
summary(event_reg)


### CONTROLS
#Make sure values are numeric
cols_to_convert <- c("national_civics_contents", "teacher_training_ideology", 
                     "Polity2", "compuls_exist", "free_exist", 
                     "national_civics_prim", 
                     "school_lead_prim", 
                     "statecap_base_fiscal_edu", "v2peedueq", "c_base", 
                     "c_fiscal", "c_comp", "statecap_base_fiscal", 
                     "v2clrspct")

dt[, (cols_to_convert) := lapply(.SD, as.numeric), .SDcols = cols_to_convert]

dt$exemption <- ifelse(dt$compuls_exempt == 2 | dt$compuls_exempt == 3 | 
                         dt$compuls_exempt == 4, 1, 0)
#Create aggregate scores
dt$exemption <- ifelse(dt$compuls_exempt %in% c(2, 3, 4), 1, 
                       ifelse(is.na(dt$compuls_exempt), NA, 0))
dt$ideological_focus <- ifelse(dt$national_civics_contents == 2 | dt$national_civics_contents == 3 | 
                               dt$national_civics_contents == 4 |
                               dt$national_civics_contents == 6 |
                               dt$national_civics_contents == 7, 1, 0)
dt$teacher_ideology <- ifelse(dt$teacher_training_ideology == 3 | dt$teacher_training_ideology == 4, 1, 0)


controls_1<- c("Polity2", "compuls_exist", "free_exist", "exemption", "national_civics_prim",
             "ideological_focus", "school_lead_prim", "teacher_ideology", 
             "statecap_base_fiscal_edu", "v2peedueq", "c_base", "c_fiscal", 
             "c_comp", "statecap_base_fiscal", "v2clrspct")

controls_2 <- c("Polity2")

controls_3 <- c("compuls_exist", "free_exist", "exemption", "national_civics_prim",
                "ideological_focus", "school_lead_prim", "teacher_ideology")

controls_4 <- c("statecap_base_fiscal_edu", "v2peedueq", "c_base", "c_fiscal", 
                "c_comp","statecap_base_fiscal", "v2clrspct")

# Create formula with different controls
event_formula_1 <- as.formula(
  paste("primratio ~", 
        paste(c(all_vars, controls_1), collapse = " + "),
        "| Countryid + year")
)
  
event_formula_2 <- as.formula(
  paste("primratio ~", 
        paste(c(all_vars, controls_2), collapse = " + "),
        "| Countryid + year")
)
    
event_formula_3 <- as.formula(
  paste("primratio ~", 
        paste(c(all_vars, controls_3), collapse = " + "),
        "| Countryid + year")
)
      
event_formula_4 <- as.formula(
  paste("primratio ~", 
        paste(c(all_vars, controls_4), collapse = " + "),
        "| Countryid + year")
)
        
#Run ES Regressions with different controls

  event_reg_1 <- feols(fml = event_formula_1, cluster = ~Countryid, data = dt)
  summary(event_reg_1)
  
  event_reg_2 <- feols(fml = event_formula_2, cluster = ~Countryid, data = dt)
  summary(event_reg_2)
  
  event_reg_3 <- feols(fml = event_formula_3, cluster = ~Countryid, data = dt)
  summary(event_reg_3)
  
  event_reg_4 <- feols(fml = event_formula_4, cluster = ~Countryid, data = dt)
  summary(event_reg_4)
  
  etable(event_reg_1, event_reg_2, event_reg_3, event_reg_4, tex = TRUE)
  
  
 ###Effect of Civil War on Ideological Education
  #Change the QOI - Do Civil Wars have an effect on ideological mandates in education?
  event_form_ideology1 <- as.formula(
    paste("national_civics_prim ~", paste(all_vars, collapse = " + "), "| Countryid + year")
  )
  
  event_reg_i1 <- feols(fml = event_form_ideology1, cluster = ~Countryid, data = dt)
  summary(event_reg_i1)
  
  event_form_ideology2 <- as.formula(
    paste("ideological_focus ~", paste(all_vars, collapse = " + "), "| Countryid + year")
  )
  
  event_reg_i2 <- feols(fml = event_form_ideology2, cluster = ~Countryid, data = dt)
  summary(event_reg_i2)
  stargazer(event_reg_i2, type = "latex")
  
  event_form_ideology3 <- as.formula(
    paste("teacher_ideology ~", paste(all_vars, collapse = " + "), "| Countryid + year")
  )
  
  event_reg_i3 <- feols(fml = event_form_ideology3, cluster = ~Countryid, data = dt)
  summary(event_reg_i3)
  
  dt$ideology_score <- ifelse(dt$national_civics_prim == 1 | dt$ideological_focus == 1 | 
                                dt$teacher_ideology == 1, 1, 0)
  
  event_form_ideology4 <- as.formula(
    paste("ideology_score ~", paste(all_vars, collapse = " + "), "| Countryid + year")
  )
  
  event_reg_i4 <- feols(fml = event_form_ideology4, cluster = ~Countryid, data = dt)
  summary(event_reg_i4)
  
  
  
##Plot (different regressions can be put in the coef_dt below, and p can then be used to visualize each result)
  coef_dt <- data.table(
    term = names(coef(event_reg_1)),
    estimate = coef(event_reg_1),
    se = sqrt(diag(vcov(event_reg_1)))
  )
  
  coef_dt[, type := fifelse(grepl("^pre", term), "pre", "post")]
  coef_dt[type=="pre", year_rel := -as.numeric(gsub("pre", "", term))]
  coef_dt[type=="post", year_rel := as.numeric(gsub("post", "", term))]
  
  # Confidence intervals
  coef_dt[, `:=`(
    lower = estimate - 1.96*se,
    upper = estimate + 1.96*se
  )]
  
 
  # Split pre and post
  pre_dt <- coef_dt[type=="pre"]
  post_dt <- coef_dt[type=="post"]
  
  p <- ggplot() +
    # Pre-period
    geom_errorbar(data=pre_dt, aes(x=year_rel, ymin=lower, ymax=upper), width=0.2, color="grey50") +
    geom_point(data=pre_dt, aes(x=year_rel, y=estimate), size=3, color="black") +
    # Post-period
    geom_errorbar(data=post_dt, aes(x=year_rel, ymin=lower, ymax=upper), width=0.2, color="grey50") +
    geom_point(data=post_dt, aes(x=year_rel, y=estimate), size=3, color="black") +
    geom_vline(xintercept=0, linetype="dashed", color="grey50") +
    geom_hline(yintercept=0, linetype="dashed", color="grey50") +
    labs(
      x = "Years since Civil War",
      y = "Effect on Primary School Enrollment Rate",
      title = "Extra Controls"
    ) +
    scale_x_continuous(breaks = seq(-10,20,2)) +
    scale_y_continuous(limits = c(-30, 50)) +
    theme_minimal()
  
  print(p)
  
  
  ## CPH Model/Logistic Regressions
  
  # Cox Analysis
  
  dt_cox <- dt[!is.na(end_yr) & year >= end_yr & !is.na(primratio)]
  
  setorder(dt_cox, Countryid, year)
  dt_cox[, time_start := year - end_yr]
  dt_cox[, time_end := time_start + 1]
  
  dt_cox[, last_year := (year == max(year)), by = Countryid]
  dt_cox[, second_war_event := as.integer(Future.Civil.War == 1 & last_year == TRUE)]
  dt_cox[is.na(second_war_event), second_war_event := 0]
  
  cox_model <- coxph(Surv(time_start, time_end, second_war_event) ~ primratio,
                     data = dt_cox,
                     cluster = Countryid)
  summary(cox_model)
  cox.zph(cox_model)
  
  
  #Logistic Regression 
  logit_model <- glm(Future.Civil.War ~ 
                       primratio + 
                       Polity2 + 
                       compuls_exist + 
                       free_exist + 
                       exemption +
                       c_comp + 
                       v2peedueq,
                     data = dt,
                     family = binomial(link = "logit"))
  
  summary(logit_model)

  
  stargazer(cox_model,
            type = "latex",
            title = "Cox Proportional Hazards Model: Effect of Primary Enrollment on Second Civil War",
            dep.var.labels = "Hazard of Second Civil War",
            covariate.labels = "Primary Enrollment Ratio",
            omit.stat = c("max.rsq"),
            star.cutoffs = c(0.05, 0.01, 0.001),
            notes = "Robust standard errors clustered by country.",
            header = FALSE,
            single.row = FALSE,
            out = "cox_baseline.tex")
  
  
  stargazer(cox_model, logit_model)
  

  #Graph CPH Results
 
  pred_data <- data.frame(
    primratio = seq(min(dt_cox$primratio, na.rm = TRUE), 
                    max(dt_cox$primratio, na.rm = TRUE), 
                    length.out = 100)
  )
  
  pred_data$hr <- exp(coef(cox_model)["primratio"] * pred_data$primratio)
  
 #confidence intervals
  se <- sqrt(vcov(cox_model)["primratio", "primratio"])
  pred_data$hr_lower <- exp((coef(cox_model)["primratio"] - 1.96*se) * pred_data$primratio)
  pred_data$hr_upper <- exp((coef(cox_model)["primratio"] + 1.96*se) * pred_data$primratio)
  
  pCPH <- ggplot(pred_data, aes(x = primratio, y = hr)) +
    geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
    geom_ribbon(aes(ymin = hr_lower, ymax = hr_upper), alpha = 0.2, fill = "darkblue") +
    geom_line(size = 1.2, color = "darkblue") +
    labs(
      title = "Predicted Hazard Ratio Across Primary Enrollment Levels",
      subtitle = "With 95% Confidence Interval",
      x = "Primary Enrollment Ratio",
      y = "Hazard Ratio for Second Civil War"
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 11)
    )
  
  print(pCPH)

  
##Plot Log Regression Results
  logit_results <- broom::tidy(logit_model, conf.int = TRUE, exponentiate = TRUE)
  logit_results <- logit_results[logit_results$term != "(Intercept)", ]
  logit_results$term <- factor(logit_results$term, 
                               levels = logit_results$term[order(logit_results$estimate)])
  
  pl <- ggplot(logit_results, aes(x = estimate, y = term)) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "red", size = 1) +
    geom_point(size = 4, aes(color = p.value < 0.05)) +
    geom_errorbarh(aes(xmin = conf.low, xmax = conf.high), height = 0.3, size = 1) +
    scale_color_manual(values = c("gray50", "darkblue"), 
                       labels = c("Not Significant", "p < 0.05"),
                       name = "") +
    labs(
      title = "Logistic Regression: Predictors of Second Civil War",
      subtitle = "Odds Ratios with 95% Confidence Intervals",
      x = "Odds Ratio",
      y = ""
    ) +
    theme_minimal() +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold", size = 14),
      plot.subtitle = element_text(hjust = 0.5, size = 11),
      axis.text.y = element_text(size = 11),
      legend.position = "bottom"
    )
  
  print(pl)