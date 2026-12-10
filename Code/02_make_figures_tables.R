# Step 2: tables and figures (lines 2776-3660 of the 2021 script af_descriptive.R).
# Reads: Data/processed/allcountries_cleaned.csv.
# Writes: Manuscript/Figures/fig1_*, fig2_*, figA1_* to figA6_*.png;
#         Manuscript/Tables/table2_*, table3_*, table4_*.tex. Its own Tables 5 and 6
#         (equal to the _updated versions of Step 3) go to Data/processed/unused/.
# Paper: Figs. 1, 2, Tables 2 to 4, SI Figs. A1 to A6.

source(here::here("Code", "setup_packages_and_helpers.R"))
# fixest >= 0.10 etable(file = ) appends to an existing file; remove old copies.
dir.create(here::here("Data", "processed", "unused"), recursive = TRUE, showWarnings = FALSE)
unlink(here::here("Data", "processed", "unused", c("lpm_elec_allfe.tex", "lpm_cook_allfe.tex")))

# DESCRIPTIVE ANALYSIS ---------------------------------------------------------

allcountries_cleaned <- readr::read_csv(
  here::here("Data", "processed", "allcountries_cleaned.csv"),
  col_types = cols(.default = col_double(), HHID = col_factor(),
                   Country = col_factor(), 
                   admin1 = col_factor(), admin2 = col_factor(), 
                   strata = col_factor(), psu = col_factor()))

# Summmary statistics ----------------------------------------------------------

a <- allcountries_cleaned %>% 
  select(Country, elec_sdg, elec_af, availability_af, srv_af, elec_affordability_af) %>% 
  group_by(Country) %>% 
  summarise("Total Households" = n(), elec_sdg = sum(elec_sdg == 1), 
            across(c(elec_af, availability_af, srv_af, elec_affordability_af), 
                   ~sum(!is.na(.)))
  ) %>% 
  transmute(Country = Country, `Total Households`, `SDG7.1.1 Households` = elec_sdg,
         "Energy Services Completeness" = srv_af, 
         "Supply Availability Completeness" = availability_af,
         "Supply Affordability Completeness" = elec_affordability_af) %>% 
  mutate(across(c(`Energy Services Completeness`:`Supply Affordability Completeness`), 
                ~scales::percent(./`SDG7.1.1 Households`, accuracy = 1)))

names <- pull(a,1)
a_T <- as.data.frame(as.matrix(t(a[,-1])))
names(a_T) <- names

b <- allcountries_cleaned %>% 
  select(Country, cook_sdg, cook_af, cleanfuelmths_af, primarystoveclean_af, cook_affordability_af) %>% 
  group_by(Country) %>% 
  summarise(cook_sdg = sum(cook_sdg == 1), 
            across(c(cook_af, cleanfuelmths_af, primarystoveclean_af, cook_affordability_af), 
                   ~sum(!is.na(.)))
  ) %>% 
  transmute(Country = Country, `SDG7.1.2 Households` = cook_sdg,
            "Stove Time-use Completeness" = primarystoveclean_af, 
            "Fuel Availability Completeness" = cleanfuelmths_af,
            "Fuel Affordability Completeness" = cook_affordability_af)%>% 
  mutate(across(c(`Stove Time-use Completeness`:`Fuel Affordability Completeness`), 
                ~scales::percent(./`SDG7.1.2 Households`, accuracy = 1)))

names <- pull(b,1)
b_T <- as.data.frame(as.matrix(t(b[,-1])))
names(b_T) <- names

c <- rbind(a_T,b_T)

stargazer::stargazer(c, out = here("Manuscript", "Tables", "table2_complete_cases_sdg.tex"),
                     summary = F, float = F)

# Comparing AF and SDG indicators at national level (electricity) --------------

# Create barplots comparing CF and AF, and visualise missing data for transparency
allcountry_elec_nataf <- allcountries_cleaned %>%
  mutate(
    across(c(availability_af, elec_affordability_af, srv_af),
           ~case_when(
             elec_sdg == 0 ~ "Unserved",
             . == 1 ~ "Decent",
             . == 0 ~ "Not Decent",
             TRUE ~ "Missing"), .names = "{.col}_plot"),
    elec_SDG = factor(case_when(
      elec_sdg == 1 ~ "Served",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Missing", "Served")),
    elec_AF = factor(case_when(
      elec_af == 1 ~ "Decent",
      elec_af == 0 ~ "Not Decent",
      elec_sdg == 0 ~ "Unserved",
      TRUE ~ "Missing"), levels = c("Unserved", "Missing", "Not Decent", "Decent")),
    elec_SDGandAF = factor(case_when(
      elec_af == 1 & elec_sdg == 1 ~ "Served (CFandAF)",
      elec_sdg == 1 ~ "Served (CFonly)",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Served (CFonly)", "Served (CFandAF)")),
    Group = case_when(
      elec_SDGandAF == "Served (CFandAF)" ~ "NA",
      elec_SDGandAF == "Unserved" ~ "NA",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot == "Not Decent" ~ "Services",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot == "Not Decent" & 
        srv_af_plot %in% c("Decent") ~ "Availability",
      elec_affordability_af_plot == "Not Decent" & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot %in% c("Decent") ~ "Affordability",
      elec_AF == "Missing" & elec_SDG == "Served" ~ "Missing",
      TRUE ~ "Several"),
    Group = factor(Group, levels = c("Affordability", "Availability", "Services", "Several", "Missing")),
    Region = ifelse(rural == 1, "Rural", "Urban")
  ) 

nat_elec_group <- allcountry_elec_nataf %>% 
  transmute(
    Country = Country, 
    "CF Aggregate" = elec_sdg,
    Affordability = elec_affordability_af,
    Availability = availability_af, 
    Services = srv_af,
    strata = strata,
    weight = weight) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(`CF Aggregate` = survey_mean(`CF Aggregate`),
            across(c(Affordability, Availability, Services), ~survey_mean(., na.rm = T))) %>% 
  select(-matches("_se")) %>% 
  pivot_longer(cols = c(Affordability, Availability, Services)) %>% 
  mutate(Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia"))
  )

elec_a <- nat_elec_group %>% 
  ggplot(aes(Country, value*`CF Aggregate`, fill = name, label = ifelse(value > 0.01,scales::percent(value, accuracy = 1), ''))) +
  geom_col(aes(Country, `CF Aggregate`/3), inherit.aes = F, alpha = 0.5) +
  geom_text(aes(Country, `CF Aggregate`, label = scales::percent(`CF Aggregate`, accuracy = 1)), 
                inherit.aes = F, nudge_x = 0.1, hjust  = -0.4, alpha = 0.2, vjust = 1) +
  geom_col(position = position_dodge2()) +
  geom_text(position = position_dodge2(width = 0.9), show.legend = F, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  scale_fill_manual(values = c("#0571b0","#fe9929","#88419d","#e31a1c"), 
                    breaks = c("Affordability", "Availability", "Services")) + 
  labs(y = "Share of households",
       subtitle = "SDG7.1.1 (Electricity) Status & AF Dimensions",
       fill = "AF Dimension") +
  theme_bw()

nat_elecalluvial <- allcountry_elec_nataf %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country, elec_SDG, elec_AF, Group, elec_affordability_af_plot, availability_af_plot, srv_af_plot) %>% 
  srvyr::survey_count() %>% 
  group_by(Country) %>% 
  mutate(prop = n / sum(n),
         Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia")),
         across(matches("plot"), ~factor(., levels = c("Unserved", "Missing", "Not Decent", "Decent")))
  )

nat_elecalluvial %>% 
  ggplot(aes(axis1 = elec_SDG, axis2 = elec_AF, axis3 = elec_affordability_af_plot, axis4 = availability_af_plot, 
             axis5 = srv_af_plot,
             y = prop)) +
  scale_x_discrete(limits = c("SDG7.1.1", "AF", "Affordability",
                              "Availability", "Services"), expand = c(.2, .05)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c( "#0571b0","#fe9929","#88419d","#e31a1c", "grey20"), 
                    breaks = c("Affordability", "Availability", "Services", "Several", "Missing")) + 
  geom_alluvium(aes(fill = Group)) + 
  geom_stratum() + 
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) + 
  facet_wrap(~Country, scales = "free_x", ncol = 2) +
  labs(fill = "Households considered 'served' by SDG7.1.1, nevertheless constrained by: ",
       y = "Share of households") +
  theme_bw() +
  theme(legend.position = "top")

ggsave(here("Manuscript","Figures","figA1_electricity_sankey.png"),
       device = "png", width = 12, height = 12, units = "in")

# Comparing AF and SDG indicators at national level (cooking) ------------------

# Create barplots comparing CF and AF, and visualise missing data for transparency
allcountry_cook_nataf <- allcountries_cleaned %>%
  mutate(
    across(c(cleanfuelmths_af, cook_affordability_af, primarystoveclean_af),
           ~case_when(
             cook_sdg == 0 ~ "Unserved",
             . == 1 ~ "Decent",
             . == 0 ~ "Not Decent",
             TRUE ~ "Missing"), .names = "{.col}_plot"),
    cook_SDG = factor(case_when(
      cook_sdg == 1 ~ "Served",
      cook_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Missing", "Served")),
    cook_AF = factor(case_when(
      cook_af == 1 ~ "Decent",
      cook_af == 0 ~ "Not Decent",
      cook_sdg == 0 ~ "Unserved",
      TRUE ~ "Missing"), levels = c("Unserved", "Missing", "Not Decent", "Decent")),
    cook_SDGandAF = factor(case_when(
      cook_af == 1 & cook_sdg == 1 ~ "Served (CFandAF)",
      cook_sdg == 1 ~ "Served (CFonly)",
      cook_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Served (CFonly)", "Served (CFandAF)")),
    Group = case_when(
      cook_SDGandAF == "Served (CFandAF)" ~ "NA",
      cook_SDGandAF == "Unserved" ~ "NA",
      cook_affordability_af_plot %in% c("Decent") & 
        cleanfuelmths_af_plot %in% c("Decent") & 
        primarystoveclean_af_plot == "Not Decent" ~ "Time-use",
      cook_affordability_af_plot %in% c("Decent") & 
        cleanfuelmths_af_plot == "Not Decent" & 
        primarystoveclean_af_plot %in% c("Decent") ~ "Availability",
      cook_affordability_af_plot == "Not Decent" & 
        cleanfuelmths_af_plot %in% c("Decent") & 
        primarystoveclean_af_plot %in% c("Decent") ~ "Affordability",
      cook_AF == "Missing" & cook_SDG == "Served" ~ "Missing",
      TRUE ~ "Several"),
    Group = factor(Group, levels = c("Affordability", "Availability", "Time-use", "Several", "Missing")),
    Region = ifelse(rural == 1, "Rural", "Urban")
  )

nat_cook_group <- allcountry_cook_nataf %>% 
  transmute(
    Country = Country, 
    "CF Aggregate" = cook_sdg,
    Affordability = cook_affordability_af,
    Availability = cleanfuelmths_af, 
    "Time-use" = primarystoveclean_af,
    strata = strata,
    weight = weight) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(`CF Aggregate` = survey_mean(`CF Aggregate`),
            across(c(Affordability, Availability, `Time-use`), ~survey_mean(., na.rm = T))) %>% 
  select(-matches("_se")) %>% 
  pivot_longer(cols = c(Affordability, Availability, `Time-use`)) %>% 
  mutate(Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia"))
  )

cook_a <- nat_cook_group %>% 
  ggplot(aes(Country, value*`CF Aggregate`, fill = name, label = ifelse(`CF Aggregate` > 0.1,scales::percent(value, accuracy = 1), ''))) +
  geom_col(aes(Country, `CF Aggregate`/3), inherit.aes = F, alpha = 0.5) +
  geom_text(aes(Country, `CF Aggregate`, label = scales::percent(`CF Aggregate`, accuracy = 1)), 
            inherit.aes = F, nudge_x = 0.1, hjust  = -0.4, alpha = 0.2, vjust = 1) +
  geom_col(position = position_dodge2()) +
  geom_text(position = position_dodge2(width = 0.9), show.legend = F, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  scale_fill_manual(values = c("#0571b0","#fe9929","#88419d","#e31a1c"), 
                    breaks = c("Affordability", "Availability", "Time-use")) + 
  labs(y = "Share of households",
       subtitle = "SDG7.1.2 (Clean Cooking) Status & AF Dimensions",
       fill = "AF Dimension") +
  theme_bw()

wrap_plots(elec_a, cook_a, ncol = 1) & guides(fill = guide_legend(reverse = T))

ggsave(here("Manuscript","Figures","fig1_af_vs_sdg_barchart.png"),
       device = "png", width = 7, height = 8, units = "in")

nat_cookalluvial <- allcountry_cook_nataf %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country, cook_SDG, cook_AF, Group, cook_affordability_af_plot, cleanfuelmths_af_plot, primarystoveclean_af_plot) %>% 
  srvyr::survey_count() %>% 
  group_by(Country) %>% 
  mutate(prop = n / sum(n),
         Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia")),
         across(matches("plot"), ~factor(., levels = c("Unserved", "Missing", "Not Decent", "Decent")))
  )

nat_cookalluvial %>% 
  ggplot(aes(axis1 = cook_SDG, axis2 = cook_AF, axis3 = cook_affordability_af_plot, axis4 = cleanfuelmths_af_plot, 
             axis5 = primarystoveclean_af_plot,
             y = prop)) +
  scale_x_discrete(limits = c("SDG7.1.2", "AF", "Affordability",
                              "Availability", "Time-use"), expand = c(.2, .05)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c( "#0571b0","#fe9929","#88419d","#e31a1c", "grey20"), 
                    breaks = c("Affordability", "Availability", "Time-use", "Several", "Missing")) + 
  geom_alluvium(aes(fill = Group)) + 
  geom_stratum() + 
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) + 
  facet_wrap(~Country, scales = "free_x", ncol = 2) +
  labs(fill = "Households considered 'served' by SDG7.1.2, nevertheless constrained by: ",
       y = "Share of households") +
  theme_bw() +
  theme(legend.position = "top")

ggsave(here("Manuscript","Figures","figA2_cooking_sankey.png"),
       device = "png", width = 12, height = 12, units = "in")

# ECDF plots showing distributions for CFonly households (electricity) ---------

a <- allcountries_cleaned %>%
  filter(!is.na(elec_af), elec_sdg == 1) %>% 
  mutate(elexp_total = ifelse(elec_sdg == 0, NA, elexp_total),
         elexpshare = elexp_total / medexp_quint) %>% 
  ggplot(aes(elexpshare, colour = Country, label = Country, weight = weight)) +
  stat_ecdf_wtd(show.legend = F) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(0,0.2)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.1 households)",
       subtitle = "Relative electricity costs (less than ... %)") +
  theme_bw() +
  theme(legend.position = "top")

a <- a +
  geom_label_repel(aes(x = round(x,2), y = y, label = label,
                      colour = label), nudge_x = +0.1,
                  inherit.aes = F, min.segment.length = 0, show.legend = F,
             data = layer_data(a) %>% group_by(label) %>% 
               slice(which.min(abs(x - 0.05))) %>% 
               filter((1-y) > 0.1),
             segment.curvature = -0.1,
             segment.ncp = 3,
             segment.angle = 20,
             segment.linetype = 2,
             segment.square = T)

b <- allcountries_cleaned %>% 
  filter(!is.na(elec_af), elec_sdg == 1) %>% 
  select(Country, availability, weight) %>% 
  ggplot(aes(availability, colour = Country, label = Country, weight = weight)) +
  stat_ecdf_wtd(aes(y = 1 - ..y..), show.legend = F, geom = "line") +
  scale_x_continuous(breaks = seq(24,0,-4)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(24,0)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.1 households)",
       subtitle = "Electricity availability (at least ... hours)") +
  theme_bw() +
  theme(legend.position = "top")

b <- b +
  geom_label_repel(aes(x = round(x,2), y = y, label = label,
                       colour = label), box.padding = unit(0.1, "inches"), nudge_x = -10, nudge_y = 0.1,
                   inherit.aes = F, min.segment.length = 0, show.legend = F,
                   data = layer_data(b) %>% group_by(label) %>% 
                     slice(which.min(abs(x - 16))) %>% 
                     filter((y) > 0.1),
                   segment.curvature = -0.1,
                   segment.ncp = 3,
                   segment.angle = 20,
                   segment.linetype = 2,
                   segment.square = T)

c <- allcountries_cleaned %>% 
  filter(!is.na(elec_af), elec_sdg == 1) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(
    Affluent = survey_mean(srv_affluent),
    Decent = survey_mean(srv_decent) + Affluent,
    Minimum = survey_mean(srv_minimum) + Decent,
    None = survey_mean(srv_none) + Minimum,
  ) %>% 
  select(-matches("_se")) %>% 
  pivot_longer(cols = None:Affluent) %>% 
  mutate(name = factor(name, levels = c("Affluent", "Decent", "Minimum", 
                                        "None")))

c <- c %>% 
  ggplot(aes(name, value, group = Country, colour = Country)) +
  geom_line(show.legend = F) +
  geom_point(show.legend = F) + 
  geom_label_repel(aes(label = Country),
                   box.padding = unit(0.1, "inches"),
                   data = c %>% filter(name == "Decent"), show.legend = F,
                   segment.curvature = -0.1,
                   segment.ncp = 2,
                   segment.angle = 20,
                   segment.linetype = 2,
                   segment.square = T) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.1 households)",
       subtitle = "Access to energy services (at least ... services)") +
  theme_bw() +
  theme(legend.position = "bottom")

# ECDF plots showing distributions for CFonly households (cooking) ---------

d <- allcountries_cleaned %>%
  filter(!is.na(cook_af), cook_sdg == 1) %>% 
  mutate(cookexp_total = ifelse(cook_sdg == 0, NA, cookexp_total),
         cookexpshare = cookexp_total / medexp_quint) %>% 
  filter(cookexpshare > 0) %>% 
  ggplot(aes(cookexpshare, colour = Country, label = Country, weight = weight)) +
  stat_ecdf_wtd(show.legend = F) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(0,0.2)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.2 households)",
       subtitle = "Relative clean cookfuel costs (less than ... %)") +
  theme_bw() +
  theme(legend.position = "top")

d <- d +
  geom_label_repel(aes(x = round(x,2), y = y, label = label,
                       colour = label), nudge_x = +1,
                   inherit.aes = F, min.segment.length = 0, show.legend = F,
                   data = layer_data(d) %>% group_by(label) %>% 
                     slice(which.min(abs(x - 0.05))) %>% 
                     filter((1-y) > 0.1),
                   segment.curvature = -0.1,
                   segment.ncp = 3,
                   segment.angle = 20,
                   segment.linetype = 2,
                   segment.square = T)

e <- allcountries_cleaned %>% 
  filter(!is.na(cook_af), cook_sdg == 1) %>% 
  ggplot(aes(cleanfuelmths, colour = Country, label = Country, weight = weight)) +
  stat_ecdf_wtd(aes(y = 1 - ..y..), show.legend = F) +
  scale_x_continuous(breaks = seq(12,0,-2)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(12,0)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.2 households)",
       subtitle = "Clean cookfuel availability (at least ... months)") +
  theme_bw() +
  theme(legend.position = "top")

f <- allcountries_cleaned %>% 
  filter(!is.na(cook_af), cook_sdg == 1) %>% 
  ggplot(aes(stoveuseminutes_clean / (stoveuseminutes_clean + stoveuseminutes_solids), 
             colour = Country, label = Country, weights = weight)) +
  stat_ecdf_wtd(aes(y = 1 - ..y..), show.legend = F) +
  scale_x_continuous(breaks = seq(1,0,-0.2),
                     labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(1,0)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1.2 households)",
       subtitle = "Relative time using clean stove (at least ... %)") +
  theme_bw() +
  theme(legend.position = "top")

f <- f +
  geom_label_repel(aes(x = round(x,2), y = y, label = label,
                       colour = label), box.padding = unit(0.1, "inches"), nudge_x = -1, nudge_y = 0.1,
                   inherit.aes = F, min.segment.length = 0, show.legend = F,
                   data = layer_data(f) %>% group_by(label) %>% 
                     filter(x <= 0.8) %>% 
                     slice(which.min(abs(x - 0.8))),
                   segment.curvature = -0.1,
                   segment.ncp = 3,
                   segment.angle = 20,
                   segment.linetype = 2,
                   segment.square = T)

wrap_plots(c,b,a,f,e,d, ncol = 3)

ggsave(here("Manuscript","Figures","fig2_af_vs_sdg_ecdf.png"),
       device = "png", width = 12, height = 8, units = "in")

# Analysis of households considered served by both SDG7.1.1 and SDG7.1.2 -------

fullserved <- allcountries_cleaned %>% 
  mutate(served_both = as.numeric(elec_sdg == 1 & cook_sdg == 1))

a <- fullserved %>% 
  group_by(Country) %>% 
  filter(served_both == 1) %>% 
  mutate(expshare = (cookexp_total + elexp_total) / medexp_quint) %>% 
  ggplot(aes(expshare, colour = Country, label = Country, weight = weight)) +
  stat_ecdf_wtd(show.legend = F) +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  coord_cartesian(xlim = c(0,0.2)) +
  labs(x = NULL, 
       y = "Cumulative probability (SDG7.1 (both) households)",
       subtitle = "Relative electricity and clean cookfuel costs (less than ... %)") +
  theme_bw() +
  theme(legend.position = "top")

a +
  geom_label_repel(aes(x = round(x,2), y = y, label = label,
                       colour = label), nudge_x = +0.2,
                   inherit.aes = F, min.segment.length = 0, show.legend = F,
                   data = layer_data(a) %>% group_by(label) %>% 
                     slice(which.min(abs(x - 0.1))),
                   segment.curvature = -0.1,
                   segment.ncp = 3,
                   segment.angle = 20,
                   segment.linetype = 2,
                   segment.square = T)

ggsave(here("Manuscript","Figures","figA3_ecdf_all_served.png"),
       device = "png", width = 6, height = 6, units = "in")

# Aggregates to compare with the MTF reports -----------------------------------

mtf_comparison_elec <- allcountries_cleaned %>% 
  mutate(
    Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                         "Ethiopia", "Nepal", "Kenya",
                                         "Niger", "STP", "Zambia")),
    Country = fct_rev(Country)
    ) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(Grid = srvyr::survey_mean(grid),
         OG = survey_mean(grid == 0 & (mg == 1 | solar == 1 | batt == 1)),
         Availability = survey_mean(availability_af, na.rm = T),
         Affordability = survey_mean(elec_affordability_af, na.rm = T)
         ) %>% 
  select(-matches("_se")) %>% 
  mutate(across(c(Grid:Affordability), ~scales::percent(.,accuracy = 2))) 

report_data_elec <- tibble::tribble(
                   ~Country, ~Grid_Report, ~OG_Report, ~Availability_Report, ~Affordability_Report,
                   "Zambia",        "38%",       "5%",                "87%",                 "84%",
                      "STP",        "69%",       "2%",                "92%",                   "-",
                    "Niger",        "16%",       "4%",                "85%",                 "58%",
                    "Kenya",        "39%",      "26%",                "70%",                 "98%",
                    "Nepal",        "72%",      "23%",                "78%",                "100%",
                 "Ethiopia",        "33%",      "24%",                "51%",                "100%",
                 "Honduras",        "84%",       "4%",                "92%",                 "96%",
                  "Myanmar",        "39%",      "48%",                "51%",                "100%",
                 "Cambodia",        "72%",      "26%",                "75%",                 "91%",
                   "Rwanda",        "24%",       "5%",                "77%",                   "-"
                 )

mtf_comparison_elec <- left_join(mtf_comparison_elec, report_data_elec) %>% 
  select(Country,
         matches("Grid"), matches("OG"), matches("Availability"), 
         matches("Affordability"))

mtf_comparison_cook <- allcountries_cleaned %>% 
  mutate(
    Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                         "Ethiopia", "Nepal", "Kenya",
                                         "Niger", "STP", "Zambia")),
    Country = fct_rev(Country),
  ) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(BLEN = srvyr::survey_mean(cook_sdg),
            Availability = survey_mean(cleanfuelmths_af, na.rm = T),
            Affordability = survey_mean(cook_affordability_af, na.rm = T)
  ) %>% 
  select(-matches("_se")) %>% 
  mutate(across(c(BLEN:Affordability), ~scales::percent(.,accuracy = 2))) 

report_data_cook <- tibble::tribble(
                        ~Country, ~BLEN_Report, ~Availability_Report, ~Affordability_Report,
                        "Zambia",        "17%",                "97%",                 "75%",
                           "STP",         "1%",                  "-",                   "-",
                         "Niger",         "5%",                "93%",                 "93%",
                         "Kenya",        "16%",                  "-",                 "79%",
                         "Nepal",        "28%",                "99%",                 "86%",
                      "Ethiopia",         "4%",                "96%",                 "72%",
                      "Honduras",        "36%",                "99%",                 "85%",
                       "Myanmar",        "24%",                  "-",                 "81%",
                      "Cambodia",        "33%",                "84%",                 "94%",
                        "Rwanda",         "0%",                  "-",                   "-"
                      )


mtf_comparison_cook <- left_join(mtf_comparison_cook, report_data_cook) %>% 
  select(Country, BLEN, BLEN_Report, matches("Availability"),
          matches("Affordability"))

stargazer::stargazer(mtf_comparison_elec, 
                     out = here("Manuscript", "Tables", "table3_mtf_comparison_electricity.tex"),
                     summary = F, rownames = F, float = F)

stargazer::stargazer(mtf_comparison_cook, 
                     out = here("Manuscript", "Tables", "table4_mtf_comparison_cooking.tex"),
                     summary = F, rownames = F, float = F)

# Regression analysis ----------------------------------------------------------

# Subset dataframe (note: Rwanda and STP removed as no expenditure data available)
lpm_df_elec <- allcountry_elec_nataf %>% 
  mutate(across(c(rural, expgrp_quint), ~factor(.)),
         PSU = paste0(Country,psu),
         weight = as.numeric(weight)) %>% 
  filter(elec_SDG != "Unserved")

lpm_df_cook <- allcountry_cook_nataf %>%
  mutate(across(c(rural, expgrp_quint), ~factor(.)),
         PSU = paste0(Country,psu),
         weight = as.numeric(weight)) %>% 
  filter(cook_SDG != "Unserved")

a <- fixest::feols(
  fml = c(srv_af, availability_af, elec_affordability_af) ~ 
    expgrp_quint | Country^rural^admin2,
  data = lpm_df_elec,
  weights = ~weight,
  cluster = ~PSU)

b <- fixest::feols(
  fml = c(primarystoveclean_af, cleanfuelmths_af, cook_affordability_af) ~ 
    expgrp_quint | Country^rural^admin2,
  data = lpm_df_cook,
  weights = ~weight,
  cluster = ~PSU)

etable(a, digits = 3, tex = T,
       dict = c(rural = "Rural", admin2 = "AdminLevel2", 
                expgrp_quint2 = "ExpenditureQuintile2",
                expgrp_quint3 = "ExpenditureQuintile3",
                expgrp_quint4 = "ExpenditureQuintile4",
                expgrp_quint5 = "ExpenditureQuintile5",
                availability_af = "Decent Availability",
                srv_af = "Decent Services",
                elec_affordability_af = "Decent Affordability"), 
       file = here("Data", "processed", "unused", "lpm_elec_allfe.tex"))

etable(b, digits = 3, tex = T, 
       dict = c(rural = "Rural", admin2 = "AdminLevel2", 
                expgrp_quint2 = "ExpenditureQuintile2",
                expgrp_quint3 = "ExpenditureQuintile3",
                expgrp_quint4 = "ExpenditureQuintile4",
                expgrp_quint5 = "ExpenditureQuintile5",
                cleanfuelmths_af = "Decent Availability",
                primarystoveclean_af = "Decent Time-use",
                cook_affordability_af = "Decent Affordability"), 
       file = here("Data", "processed", "unused", "lpm_cook_allfe.tex"))

# Sensitivity analysis ---------------------------------------------------------
# Re-analysis setting electricity services to tier 3 (affluent) in the AF

allcountries_cleaned <- readr::read_csv(
  here::here("Data", "processed", "allcountries_cleaned.csv"),
  col_types = cols(.default = col_double(), HHID = col_factor(),
                   Country = col_factor(), 
                   admin1 = col_factor(), admin2 = col_factor(), 
                   strata = col_factor(), psu = col_factor()))

# Calculate AF decent electricity access
allcountries_cleaned <- allcountries_cleaned %>% 
  rowwise() %>% 
  mutate(
    # first create AF dimensions as-is
    srv_af = as.numeric(sum(srv_affluent, na.rm = T) > 0),
    # now calculate af
    elec_af = as.numeric(availability_af == 1 & srv_af == 1 & elec_affordability_af == 1),
    elec_af = ifelse(is.na(availability_af) | is.na(srv_af) | is.na(elec_affordability_af), NA, elec_af)
  ) %>%
  ungroup()

# Set AF dimensions to never be better than the CF (e.g. fix case where supply is "affordable" because household has no access to electricity)
allcountries_cleaned <- allcountries_cleaned %>% 
  mutate(
    across(c(srv_af), ~ifelse(elec_sdg == 0,NA,.))
  )

# Create barplots comparing CF and AF, and visualise missing data for transparency
allcountry_elec_nataf <- allcountries_cleaned %>%
  mutate(
    across(c(availability_af, elec_affordability_af, srv_af),
           ~case_when(
             elec_sdg == 0 ~ "Unserved",
             . == 1 ~ "Decent",
             . == 0 ~ "Not Decent",
             TRUE ~ "Missing"), .names = "{.col}_plot"),
    elec_SDG = factor(case_when(
      elec_sdg == 1 ~ "Served",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Missing", "Served")),
    elec_AF = factor(case_when(
      elec_af == 1 ~ "Decent",
      elec_af == 0 ~ "Not Decent",
      elec_sdg == 0 ~ "Unserved",
      TRUE ~ "Missing"), levels = c("Unserved", "Missing", "Not Decent", "Decent")),
    elec_SDGandAF = factor(case_when(
      elec_af == 1 & elec_sdg == 1 ~ "Served (CFandAF)",
      elec_sdg == 1 ~ "Served (CFonly)",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Served (CFonly)", "Served (CFandAF)")),
    Group = case_when(
      elec_SDGandAF == "Served (CFandAF)" ~ "NA",
      elec_SDGandAF == "Unserved" ~ "NA",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot == "Not Decent" ~ "Services",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot == "Not Decent" & 
        srv_af_plot %in% c("Decent") ~ "Availability",
      elec_affordability_af_plot == "Not Decent" & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot %in% c("Decent") ~ "Affordability",
      elec_AF == "Missing" & elec_SDG == "Served" ~ "Missing",
      TRUE ~ "Several"),
    Group = factor(Group, levels = c("Affordability", "Availability", "Services", "Several", "Missing")),
    Region = ifelse(rural == 1, "Rural", "Urban")
  ) 

nat_elec_group <- allcountry_elec_nataf %>% 
  transmute(
    Country = Country, 
    "CF Aggregate" = elec_sdg,
    Affordability = elec_affordability_af,
    Availability = availability_af, 
    Services = srv_af,
    strata = strata,
    weight = weight) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country) %>% 
  summarise(`CF Aggregate` = survey_mean(`CF Aggregate`),
            across(c(Affordability, Availability, Services), ~survey_mean(., na.rm = T))) %>% 
  select(-matches("_se")) %>% 
  pivot_longer(cols = c(Affordability, Availability, Services)) %>% 
  mutate(Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia"))
  )

nat_elec_group %>% 
  ggplot(aes(Country, value*`CF Aggregate`, fill = name, label = ifelse(value > 0.01,scales::percent(value, accuracy = 1), ''))) +
  geom_col(aes(Country, `CF Aggregate`/3), inherit.aes = F, alpha = 0.5) +
  geom_text(aes(Country, `CF Aggregate`, label = scales::percent(`CF Aggregate`, accuracy = 1)), 
            inherit.aes = F, nudge_x = 0.1, hjust  = -0.4, alpha = 0.2, vjust = 1) +
  geom_col(position = position_dodge2()) +
  geom_text(position = position_dodge2(width = 0.9), show.legend = F, size = 3) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  scale_fill_manual(values = c("#0571b0","#fe9929","#88419d","#e31a1c"), 
                    breaks = c("Affordability", "Availability", "Services")) + 
  labs(y = "Share of households",
       subtitle = "SDG7.1.1 (Electricity) Status & AF Dimensions",
       fill = "AF Dimension") +
  theme_bw()

ggsave(here("Manuscript","Figures","figA4_electricity_barchart_sensitivity.png"),
       device = "png", width = 7, height = 4, units = "in")

# Further analysis -------------------------------------------------------------

allcountries_cleaned <- readr::read_csv(
  here::here("Data", "processed", "allcountries_cleaned.csv"),
  col_types = cols(.default = col_double(), HHID = col_factor(),
                   Country = col_factor(), 
                   admin1 = col_factor(), admin2 = col_factor(), 
                   strata = col_factor(), psu = col_factor()))

# Create barplots comparing CF and AF, and visualise missing data for transparency
allcountry_elec_nataf <- allcountries_cleaned %>%
  mutate(
    across(c(availability_af, elec_affordability_af, srv_af),
           ~case_when(
             elec_sdg == 0 ~ "Unserved",
             . == 1 ~ "Decent",
             . == 0 ~ "Not Decent",
             TRUE ~ "Missing"), .names = "{.col}_plot"),
    elec_SDG = factor(case_when(
      elec_sdg == 1 ~ "Served",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Missing", "Served")),
    elec_AF = factor(case_when(
      elec_af == 1 ~ "Decent",
      elec_af == 0 ~ "Not Decent",
      elec_sdg == 0 ~ "Unserved",
      TRUE ~ "Missing"), levels = c("Unserved", "Missing", "Not Decent", "Decent")),
    elec_SDGandAF = factor(case_when(
      elec_af == 1 & elec_sdg == 1 ~ "Served (CFandAF)",
      elec_sdg == 1 ~ "Served (CFonly)",
      elec_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Served (CFonly)", "Served (CFandAF)")),
    Group = case_when(
      elec_SDGandAF == "Served (CFandAF)" ~ "NA",
      elec_SDGandAF == "Unserved" ~ "NA",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot == "Not Decent" ~ "Services",
      elec_affordability_af_plot %in% c("Decent") & 
        availability_af_plot == "Not Decent" & 
        srv_af_plot %in% c("Decent") ~ "Availability",
      elec_affordability_af_plot == "Not Decent" & 
        availability_af_plot %in% c("Decent") & 
        srv_af_plot %in% c("Decent") ~ "Affordability",
      elec_AF == "Missing" & elec_SDG == "Served" ~ "Missing",
      TRUE ~ "Several"),
    Group = factor(Group, levels = c("Affordability", "Availability", "Services", "Several", "Missing")),
    Region = ifelse(rural == 1, "Rural", "Urban")
  ) 

nat_elec_group <- allcountry_elec_nataf %>% 
  filter(!is.na(expgrp_quint)) %>% 
  transmute(
    ExpQuint = factor(expgrp_quint),
    Country = Country, 
    Access = elec_sdg,
    Affordability = elec_affordability_af,
    Availability = availability_af, 
    Services = srv_af,
    strata = strata,
    weight = weight) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country, ExpQuint) %>% 
  summarise(Access = survey_mean(Access),
            across(c(Affordability, Availability, Services), ~survey_mean(., na.rm = T))) %>% 
  select(-matches("_se")) %>% 
  mutate(across(c(Affordability, Availability, Services), ~.*Access)) %>% 
  pivot_longer(cols = c(Access, Affordability, Availability, Services)) %>% 
  mutate(Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia")),
         name = factor(name, levels = c("Access", "Services", "Availability", "Affordability"))
  )

allcountry_cook_nataf <- allcountries_cleaned %>%
  mutate(
    across(c(cleanfuelmths_af, cook_affordability_af, primarystoveclean_af),
           ~case_when(
             cook_sdg == 0 ~ "Unserved",
             . == 1 ~ "Decent",
             . == 0 ~ "Not Decent",
             TRUE ~ "Missing"), .names = "{.col}_plot"),
    cook_SDG = factor(case_when(
      cook_sdg == 1 ~ "Served",
      cook_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Missing", "Served")),
    cook_AF = factor(case_when(
      cook_af == 1 ~ "Decent",
      cook_af == 0 ~ "Not Decent",
      cook_sdg == 0 ~ "Unserved",
      TRUE ~ "Missing"), levels = c("Unserved", "Missing", "Not Decent", "Decent")),
    cook_SDGandAF = factor(case_when(
      cook_af == 1 & cook_sdg == 1 ~ "Served (CFandAF)",
      cook_sdg == 1 ~ "Served (CFonly)",
      cook_sdg == 0 ~ "Unserved"), levels = c("Unserved", "Served (CFonly)", "Served (CFandAF)")),
    Group = case_when(
      cook_SDGandAF == "Served (CFandAF)" ~ "NA",
      cook_SDGandAF == "Unserved" ~ "NA",
      cook_affordability_af_plot %in% c("Decent") & 
        cleanfuelmths_af_plot %in% c("Decent") & 
        primarystoveclean_af_plot == "Not Decent" ~ "Time-use",
      cook_affordability_af_plot %in% c("Decent") & 
        cleanfuelmths_af_plot == "Not Decent" & 
        primarystoveclean_af_plot %in% c("Decent") ~ "Availability",
      cook_affordability_af_plot == "Not Decent" & 
        cleanfuelmths_af_plot %in% c("Decent") & 
        primarystoveclean_af_plot %in% c("Decent") ~ "Affordability",
      cook_AF == "Missing" & cook_SDG == "Served" ~ "Missing",
      TRUE ~ "Several"),
    Group = factor(Group, levels = c("Affordability", "Availability", "Time-use", "Several", "Missing")),
    Region = ifelse(rural == 1, "Rural", "Urban")
  )

nat_cook_group <- allcountry_cook_nataf %>% 
  filter(!is.na(expgrp_quint)) %>% 
  transmute(
    ExpQuint = factor(expgrp_quint),
    Country = Country, 
    Access = cook_sdg,
    Affordability = cook_affordability_af,
    Availability = cleanfuelmths_af, 
    "Time-use" = primarystoveclean_af,
    strata = strata,
    weight = weight) %>% 
  srvyr::as_survey(., strata = strata, weights = weight) %>% 
  group_by(Country, ExpQuint) %>% 
  summarise(Access = survey_mean(Access),
            across(c(Affordability, Availability, `Time-use`), ~survey_mean(., na.rm = T))) %>% 
  select(-matches("_se")) %>% 
  mutate(across(c(Affordability, Availability, `Time-use`), ~.*Access)) %>% 
  pivot_longer(cols = c(Access, Affordability, Availability, `Time-use`)) %>% 
  mutate(Country = factor(Country, levels = c("Rwanda", "Cambodia", "Myanmar", "Honduras", 
                                              "Ethiopia", "Nepal", "Kenya",
                                              "Niger", "STP", "Zambia")),
         name = factor(name, levels = c("Access", "Time-use", "Availability", "Affordability"))
  )

nat_elec_group %>% 
  ggplot(aes(ExpQuint, value, colour = name, group = name, shape = name,
             label = ifelse(value > 0.01,scales::percent(value, accuracy = 1), ''))) +
  geom_line() +
  geom_point() +
  facet_wrap(~Country, scales = "free_x") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  labs(y = "Share of households in expenditure quintile",
       subtitle = "SDG7.1.1 (Electricity) Status & AF Dimensions by Expenditure Quintile",
       colour = NULL,
       shape = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave(here("Manuscript","Figures","figA5_electricity_quintiles.png"),
       device = "png", width = 7, height = 7, units = "in")

nat_cook_group %>% 
  ggplot(aes(ExpQuint, value, colour = name, group = name, shape = name,
             label = ifelse(value > 0.01,scales::percent(value, accuracy = 1), ''))) +
  geom_line() +
  geom_point() +
  facet_wrap(~Country, scales = "free_x") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0,1)) +
  labs(y = "Share of households in expenditure quintile",
       subtitle = "SDG7.1.2 (Clean Cooking) Status & AF Dimensions by Expenditure Quintile",
       colour = NULL,
       shape = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")

ggsave(here("Manuscript","Figures","figA6_cooking_quintiles.png"),
       device = "png", width = 7, height = 7, units = "in")
