
# --- 01: prep
# --- let's start by preparing the data

rm(list = ls()) ## clean-up

## first, load the necessary packages
pacman::p_load(
  tidyverse,
  readstata13,
  plyr,
  igraph,
  qgraph,
  ggraph,
  hrbrthemes,
  sjPlot,
  lme4,
  optimx,
  psych,
  sjstats,
  extrafont,
  janitor,
  stringr,
  ggpubr,
  reshape2,
  gridExtra,
  coefplot,
  corclass,
  lavaan,
  RColorBrewer,
  grid)

## let's load in the data
df_all <-
  read.dta13("./data/NSYR_ALL.dta") %>% ## this is for belief-only data
  subset(
    select = c(
      agecats,
      faith,
      prayansr,
      miracle,
      comitgod,
      aftrlife,
      angels,
      demons,
      miracles,
      god,
      godclose,
      judgeday,
      godview,
      spiritua,
      okayconv,
      viewrel,
      congmust,
      okaypick,
      learnrel,
      doubts,
      onlyone
    )
  )
ages <- sort(unique(df_all$agecats)) ## vector of unique ages
thresh <- 50 ## min number of respondents for correlations to be gathered

## main user functions
## the following contains user-written functions for the main analyses. 
## I am indebted to Daniel DellaPosta for the replication code.

## function 1: gather correlations from the observed samples
compute_correlations_all <- function(dinput) {
  pairs_g <- vector()
  for (a in ages) {
    d1 <- subset(dinput, agecats == a) ## reduce for each age
    if (!(empty(d1))) {
      for (y in 1:ncol(d1)) {
        for (x in 1:ncol(d1)) {
          if (y > x) {
            n <- pairwiseCount(d1[, y], d1[, x])
            if (n > thresh) {
              var1 <- colnames(d1)[x]
              var2 <- colnames(d1)[y]
              pairs_g <- append(pairs_g, paste(var1, var2, a, n, sep = ","))
            }
          }
        }
      }
    }
  }
  
  compute_correlations_1 <- function(i) {
    var1 <- str_split(pairs_g[i], ",")[[1]][1]
    var2 <- str_split(pairs_g[i], ",")[[1]][2]
    ages <- str_split(pairs_g[i], ",")[[1]][3]
    d1 <- subset(dinput, agecats == ages) ## reduce for each age
    d1 <- remove_empty(d1, which = c("cols"))
    
    # get zero-order correlations
    c <- cor.test(d1[, names(d1) == var1], d1[, names(d1) == var2],
                  use = "pairwise.complete.obs", method = "pearson"
    )$estimate
    p <- cor.test(d1[, names(d1) == var1], d1[, names(d1) == var2],
                  use = "pairwise.complete.obs", method = "pearson"
    )$p.value
    corr <- paste(var1, var2, ages, c, p, sep = ",")
    return(corr)
  }
  result <- lapply(1:length(pairs_g), compute_correlations_1)
  x <- vector()
  y <- vector()
  age <- vector()
  c <- vector()
  p <- vector()
  for (j in 1:length(result)) {
    r <- str_split(result[[j]], pattern = ",")[[1]]
    x <- append(x, r[1])
    y <- append(y, r[2])
    age <- append(age, r[3])
    c <- append(c, r[4])
    p <- append(p, r[5])
  }
  x <- as.character(x)
  y <- as.character(y)
  age <- as.numeric(age)
  c <- as.numeric(c)
  p <- as.numeric(p)
  r <- data.frame(x, y, age, c, p)
  r$j <- paste(r$y, "_", r$x, sep = "") ## group variables
  r$abs_c <- abs(r$c) ## absolute correlations
  modeldata <- r %>%
    subset(x != "agecats") %>%
    subset(y != "agecats")
  return(modeldata)
}

## function 2: bootstrapping samples
compute_correlations_bs1 <- function(dinput) {
  sub <- subset(df_all, df_all$agecats == dinput)
  sub <- remove_empty(sub, which = c("cols"))
  b <- bootstrap(sub, 1000)
  b_corrs <- list()

  for (j in 1:1000) {
    bs <- as.data.frame(b$strap[[j]])
    b_corrs[[j]] <- modeldata_all[
      modeldata_all$age == dinput,
      c("x", "y", "age", "j")
    ]
    b_corrs[[j]]$abs_c <- NA

    for (c in 1:nrow(b_corrs[[j]])) {
      var1 <- as.character(b_corrs[[j]]$x[c])
      var2 <- as.character(b_corrs[[j]]$y[c])
      b_corrs[[j]]$abs_c[c] <- abs(cor.test(bs[, names(bs) == var1],
        bs[, names(bs) == var2],
        use = "pairwise.complete.obs",
        method = "pearson"
      )$estimate)
    }
  }
  save(b_corrs, file = paste("./data/bootstrapped_corrs_", 
                             dinput, ".saved", sep = ""))
  return(b_corrs)
}

## function 3: gather correlations from bootstrapped samples
compute_correlations_bs2 <- function(dinput) {
  for (a in ages) {
    load(file = paste("./data/bootstrapped_corrs_", a, ".saved", sep = ""))
    b_corrs[[dinput]]$age <- a
    modeldata_bdf <- rbind(modeldata_bdf, b_corrs[[dinput]])
  }
  return(modeldata_bdf)
}

## function 4: return network graph objects with correlations higher than 10%
return_graph_object <- function(dinput) {
  group <- modeldata_all %>%
    group_by(age) %>%
    subset(age == dinput) %>%
    filter(abs_c >= 0.10) %>%
    filter(x != "agecats" & y != "agecats")
  graph <- graph_from_data_frame(
    data.frame(
      w1 = group$x,
      w2 = group$y,
      weight = group$abs_c
    ),
    directed = FALSE
  )
  return(graph)
}

## function 5: simulating models with fewer items
run_simulate_sample <- function(dinput, times) {
  newsample <- sample(varlist, times)
  modeldnew <- dinput %>%
    mutate(fi = x %in% newsample & y %in% newsample) %>%
    subset(fi == TRUE)
  fitted_model <- lmer(abs_c ~ age_r + I(age_r^2) + (1 + age_r | j),
    data = modeldnew,
    control = lmerControl(
      optimizer = "optimx",
      optCtrl = list(method = "nlminb")
    )
  )
  coef1 <- summary(fitted_model)$coefficients[2, 1]
  coef2 <- summary(fitted_model)$coefficients[3, 1]
  tval1 <- summary(fitted_model)$coefficients[2, 3]
  tval2 <- summary(fitted_model)$coefficients[3, 3]
  fitted_coefficients <- data.frame(coef1, coef2, tval1, tval2)
  return(fitted_coefficients)
}

# --- 02: correlations

## calculate corr
modeldata_all <- compute_correlations_all(df_all)

## fig 1
png(
  "./figures/FIG01.png",
  units = "in",
  width = 7.5,
  height = 5,
  res = 500
)
modeldata_all %>%
  ggplot(aes(x = abs_c)) +
  geom_histogram(
    aes(y = (..count..) / tapply(
      ..count..,
      ..PANEL.., sum
    )[..PANEL..]),
    bins = 8, color = "grey20"
  ) +
  xlab("Pairwise Correlations") +
  ylab("Percentage of Pairwise Correlations") +
  scale_x_continuous(breaks = seq(0, 1, 0.2)) +
  facet_wrap(~age) +
  theme_minimal() +
  theme(text = element_text(family = "Arial Narrow")) +
  theme(strip.text = element_text(hjust = 1))
dev.off()

## fig 2
set.seed(112)
png(
  "./figures/FIG02.png",
  units = "in",
  width = 10,
  height = 7.5,
  res = 500
)
ggraph(return_graph_object(13), layout = "fr") +
  geom_edge_link(aes(width = weight),
                 alpha = 0.75,
                 edge_color = "grey20") +
  geom_node_point(
    shape = 21,
    colour = "black",
    fill = "white",
    size = 15,
    show.legend = FALSE,
    stroke = 0.75
  ) +
  geom_node_text(
    aes(label = name),
    color = "black",
    show.legend = FALSE,
    family = "Arial Narrow",
    size = 3
  ) +
  scale_edge_width(
    breaks = c(0.1, 0.2, 0.3, 0.4),
    labels = c(
      "0.10 < |cor| \u2264 0.20",
      "0.20 < |cor| \u2264 0.30",
      "0.30 < |cor| \u2264 0.40",
      "0.40 < |cor|"
    ),
    name = "Tie Strengths",
    range = c(0.1, 3),
    limits = c(0, 1)
  ) +
  theme_graph(background = "white") +
  theme_graph() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12)
  )
dev.off()

## fig 3
set.seed(112)
png(
  "./figures/FIG03.png",
  units = "in",
  width = 10,
  height = 7.5,
  res = 500
)
ggraph(return_graph_object(27), layout = "fr") +
  geom_edge_link(aes(width = weight),
                 alpha = 0.75,
                 edge_color = "grey20") +
  geom_node_point(
    shape = 21,
    colour = "black",
    fill = "white",
    size = 15,
    show.legend = FALSE,
    stroke = 0.75
  ) +
  geom_node_text(
    aes(label = name),
    color = "black",
    show.legend = FALSE,
    family = "Arial Narrow",
    size = 3
  ) +
  scale_edge_width(
    breaks = c(0.1, 0.2, 0.3, 0.4),
    labels = c(
      "0.10 < |cor| \u2264 0.20",
      "0.20 < |cor| \u2264 0.30",
      "0.30 < |cor| \u2264 0.40",
      "0.40 < |cor|"
    ),
    name = "Tie Strengths",
    range = c(0.1, 3),
    limits = c(0, 1)
  ) +
  theme_graph(background = "white") +
  theme_graph() +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 12)
  )
dev.off()

## modeling
modeldata_all <- modeldata_all %>%
  mutate(age_r = age - 13)

## model 1
mixedmodel1 <- lmer(
  abs_c ~ (1 + age_r | j) + age_r,
  data = modeldata_all,
  control = lmerControl(optimizer = "Nelder_Mead")
)
tab_model(
  mixedmodel1,
  digits = 4,
  digits.p = 4,
  digits.re = 4,
  show.se = TRUE
)

## model 2
mixedmodel2 <- lmer(
  abs_c ~ (1 + age_r | j) + age_r + I(age_r ^ 2),
  data = modeldata_all,
  control = lmerControl(optimizer = "Nelder_Mead")
)
tab_model(
  mixedmodel2,
  digits = 4,
  digits.p = 4,
  digits.re = 4,
  show.se = TRUE
)

## model 3
mixedmodel3 <-
  lmer(
    abs_c ~ (1 + age_r | j) + age_r + I(age_r ^ 2) + I(age_r ^ 3),
    data = modeldata_all,
    control = lmerControl(optimizer = "Nelder_Mead")
  )
tab_model(
  mixedmodel3,
  digits = 4,
  digits.p = 4,
  digits.re = 4,
  show.se = TRUE
)

## comparison
AIC(mixedmodel1)
BIC(mixedmodel1)
AIC(mixedmodel2)
BIC(mixedmodel2)
AIC(mixedmodel3)
BIC(mixedmodel3) ## quadratic model is the best model

## model 4
mixedmodel4 <- lmer(
  abs_c ~ (1 + age_r | j) + factor(age_r),
  data = modeldata_all,
  control = lmerControl(optimizer = "Nelder_Mead")
)
tab_model(
  mixedmodel4,
  digits = 4,
  digits.p = 4,
  digits.re = 4,
  show.se = TRUE
)

## fig A5
png(
  "./figures/FIGA5.png",
  units = "in",
  width = 10,
  height = 5,
  res = 500
)
coefplot(
  mixedmodel4,
  intercept = FALSE,
  innerCI = 0,
  outerCI = 1.96,
  lwdOuter = 0.75,
  title = "",
  xlab = "Coefficients",
  ylab = "Age",
  horizontal = TRUE,
  color = "black",
  newNames = c(
    "factor(age_r)1" = "14",
    "factor(age_r)2" = "15",
    "factor(age_r)3" = "16",
    "factor(age_r)4" = "17",
    "factor(age_r)5" = "18",
    "factor(age_r)6" = "19",
    "factor(age_r)7" = "20",
    "factor(age_r)8" = "21",
    "factor(age_r)9" = "22",
    "factor(age_r)10" = "23",
    "factor(age_r)11" = "24",
    "factor(age_r)12" = "25",
    "factor(age_r)13" = "26",
    "factor(age_r)14" = "27",
    "factor(age_r)15" = "28"
  )
) +
  theme_minimal() + theme(legend.position = "none")
dev.off()

# --- 03: heterogeneity: subgroups

## preps
df_pop <- read.dta13("./data/NSYR_ALL.dta") %>% 
  subset(select = -c(ids, waves)) |> 
  mutate(gender = if_else(gender == 2, 0, 1))
thresh <- 25 ## min number of respondents for correlations to be gathered
library(plyr) ## let's load this again

## subgroups
category_lists <- c(
  "gender",
  "rwhites",
  "south",
  "noaffil",
  "peers",
  "lifetrauma",
  "evercollege",
  "hardships",
  "famfaith",
  "married", 
  "famcollege", 
  "income", 
  "attend", 
  "youthgr", 
  "reltraining", 
  "conversion"
)
category_label <- c(
  "Female", 
  "White", 
  "South", 
  "Non-Affiliated", 
  "Peers Networks", 
  "Trauma", 
  "College",
  "Financial Hardship", 
  "Parent Faith", 
  "Parent Married", 
  "Parent College", 
  "Parent Income", 
  "Attendance",
  "Youth Group", 
  "Religious Education", 
  "Conversion"
) ## new labels for the variables

## prepare and compute
modeldata_subpops <- data.frame()
for (cat in category_lists) {
  print(cat)
  cat <- paste(cat)
  group1 <- compute_correlations_all(
    df_pop %>% filter(!!as.symbol(cat) == 1) %>%
      subset(select = c(
        agecats, 
        faith, 
        prayansr, 
        miracle, 
        comitgod, 
        aftrlife, 
        angels, 
        demons, 
        miracles, 
        god, 
        godclose,
        judgeday, 
        godview, 
        spiritua, 
        okayconv, 
        viewrel, 
        congmust, 
        okaypick, 
        learnrel, 
        doubts, 
        onlyone
      ))) %>% 
    mutate(category = cat, group = 1)
  group0 <- compute_correlations_all(
    df_pop %>% filter(!!as.symbol(cat) == 0) %>%
      subset(select = c(
        agecats, 
        faith, 
        prayansr, 
        miracle, 
        comitgod, 
        aftrlife, 
        angels, 
        demons, 
        miracles, 
        god, 
        godclose,
        judgeday, 
        godview, 
        spiritua, 
        okayconv, 
        viewrel, 
        congmust, 
        okaypick, 
        learnrel, 
        doubts, 
        onlyone
      ))
  ) %>% mutate(category = cat, group = 0)
  modeldata_subpops <- rbind(modeldata_subpops, group1)
  modeldata_subpops <- rbind(modeldata_subpops, group0)
  rm(group1, group0)
}
rm(cat) ## some clean-up again

## group and summarize the correlations
detach(package:plyr) ## for dplyr to work properly
modeldata_subpops_grouped <- modeldata_subpops %>%
  mutate(category = as.factor(category)) %>%
  group_by(age, group, category) %>%
  summarize(
    mcor = mean(abs_c, na.rm = TRUE),
    mse = sd(abs_c) / sqrt(sum(!is.na(abs_c)))
  ) %>%
  mutate(source = factor(category,
    levels = category_lists,
    labels = category_label
  )) ## summary of alignment trajectories across groups

## fig 5
png("./figures/FIG05.png",
  units = "in",
  width = 10,
  height = 12.5,
  res = 500
)
modeldata_subpops_grouped %>%
  ggplot(aes(x = age, y = mcor, group = factor(group))) +
  geom_smooth(aes(y = mcor, col = factor(group)),
    method = "lm", formula = y ~ splines::bs(x, 3),
    size = 1.5, se = FALSE
  ) +
  scale_color_manual(
    values = c("gray50", "gray15"),
    labels = c("Group = 0", "Group = 1")
  ) +
  ylim(0, 0.5) +
  xlab("Age") +
  ylab("Pairwise Correlations") +
  scale_x_continuous(breaks = round(seq(min(modeldata_subpops$age),
    max(modeldata_subpops$age),
    by = 3
  ), 3)) +
  facet_wrap(~source, nrow = 4) +
  theme_bw() +
  theme(text = element_text(family = "Arial Narrow")) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank()
  )
dev.off()

## fit multilevel models for each subgroup and compare for model fits
modeldata_subpops <- modeldata_subpops %>%
  mutate(age_r = age - 13)
modeldata_subpops_fitted_l <-
  lapply(
    split(
      modeldata_subpops,
      modeldata_subpops$category
    ),
    lmer,
    formula = abs_c ~ age_r * group +
      (1 + age_r | j),
    control = lmerControl(optimizer = "Nelder_Mead")
  )
modeldata_subpops_fitted_q <-
  lapply(
    split(
      modeldata_subpops,
      modeldata_subpops$category
    ),
    lmer,
    formula = abs_c ~ age_r * group + I(age_r^2) * group +
      (1 + age_r | j),
    control = lmerControl(optimizer = "Nelder_Mead")
  )
modeldata_subpops_fitted_c <-
  lapply(
    split(
      modeldata_subpops,
      modeldata_subpops$category
    ),
    lmer,
    formula = abs_c ~ age_r * group + I(age_r^2) * group + I(age_r^3) * group +
      (1 + age_r | j),
    control = lmerControl(optimizer = "Nelder_Mead")
  )
modeldata_subpops_bic <- data.frame()
for (i in 1:16) {
  modeldata_subpops_bic[i, 1] <- 
    BIC(modeldata_subpops_fitted_l[[i]])
  modeldata_subpops_bic[i, 2] <- 
    BIC(modeldata_subpops_fitted_q[[i]])
  modeldata_subpops_bic[i, 3] <- 
    BIC(modeldata_subpops_fitted_c[[i]])
  modeldata_subpops_bic[i, 4] <- 
    names(modeldata_subpops_fitted_c[i])
}
rm(i)
modeldata_subpops_bic$min <- max.col(-modeldata_subpops_bic[, 1:3])

## signs differ?
modeldata_subpops_gr1 <- modeldata_subpops %>% filter(group == 1)
modeldata_subpops_gr0 <- modeldata_subpops %>% filter(group == 0)
modeldata_logics <- inner_join(
  modeldata_subpops_gr1,
  modeldata_subpops_gr0,
  by = c("age", "category", "j"),
  suffix = c(".H", ".L")
) %>%
  mutate(pos.H = (c.H > 0), pos.L = (c.L > 0)) %>%
  mutate(similar = pos.H == pos.L) %>%
  filter(p.H < 0.05 | p.L < 0.05) %>%
  group_by(age, category) %>%
  dplyr::summarize(totalsimilar = sum(similar), n = n()) %>%
  mutate(logics = totalsimilar / n)
modeldata_logics_summary <- modeldata_logics %>%
  group_by(category) %>%
  dplyr::summarise(
    logicsM = mean(logics, na.rm = TRUE), logicSD = sd(logics, na.rm = TRUE)
  ) %>%
  mutate(category = factor(category,
    levels = category_lists,
    labels = category_label
  ))
attach(modeldata_logics_summary)
modeldata_logics_summary <- modeldata_logics_summary[order(logicsM), ]
detach(modeldata_logics_summary)

# --- heterogeneity 04: invariance

## re-scale the variables
df_cca1 <- read.dta13("./data/NSYR_ALL.dta") %>%
  subset(select = c(
    ids,
    agecats, 
    waves,
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels, 
    demons, 
    miracles, 
    god, 
    godclose, 
    judgeday,
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone
  ))
df_cca2 <- read.dta13("./data/NSYR_ALL.dta") %>%
  subset(select = c(
    ids, 
    agecats, 
    waves,
    faith,
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels,
    demons, 
    miracles,
    god, 
    godclose, 
    judgeday,
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone)) %>% 
  mutate(
    prayansr = recode(prayansr, "0" = 1, "1" = 5),
    miracle = recode(miracle, "0" = 1, "1" = 5),
    comitgod = recode(comitgod, "0" = 1, "1" = 5),
    aftrlife = recode(aftrlife, "1" = 1, "2" = 3, "3" = 5),
    angels = recode(angels, "1" = 1, "2" = 3, "3" = 5),
    demons = recode(demons, "1" = 1, "2" = 3, "3" = 5),
    miracles = recode(miracles, "1" = 1, "2" = 3, "3" = 5),
    god = recode(god, "1" = 1, "2" = 3, "3" = 5),
    godclose = ifelse(godclose > 5, 5, godclose),
    judgeday = recode(judgeday, "0" = 1, "1" = 5),
    godview = recode(godview, "0" = 1, "1" = 5),
    spiritua = recode(spiritua, "1" = 1, "2" = 3, "3" = 5),
    okayconv = recode(okayconv, "0" = 1, "1" = 5),
    viewrel = recode(viewrel, "1" = 1, "2" = 3, "3" = 5),
    congmust = recode(congmust, "0" = 1, "1" = 5),
    okaypick = recode(okaypick, "0" = 1, "1" = 5),
    learnrel = recode(learnrel, "1" = 1, "2" = 1, "3" = 3, "4" = 5),
    doubts = recode(doubts, "1" = 1, "2" = 3, "3" = 5, "4" = 5),
    onlyone = recode(onlyone, "0" = 1, "1" = 5)
  ) %>% filter(waves == 1) %>% ## variables are recoded to range between 1 and 5
  subset(select = -c(agecats, waves)) %>% 
  na.omit()

## correlational class analyses
cca <- df_cca2 %>%
  subset(select = -c(ids)) %>%
  cca(filter.value = 0.05, zero.action = "ownclass")

## merge and drop
df_cca2$member <- cca$membership
df_cca2 <- df_cca2 %>%
  group_by(member) %>%
  dplyr::mutate(counts = n()) %>%
  ungroup() %>%
  filter(counts != 1) %>%
  subset(select = -c(counts))

## invariance
cfa_model <- "rel =~ faith +
                     prayansr +
                     miracle +
                     comitgod +
                     aftrlife + 
                     angels + 
                     demons + 
                     miracles + 
                     god + 
                     godclose +
                     judgeday + 
                     godview + 
                     okayconv + 
                     viewrel + 
                     congmust + 
                     okaypick + 
                     learnrel + 
                     spiritua + 
                     doubts"
fit_cfa1 <- cfa(cfa_model, 
                data = df_cca2, 
                group = "member", 
                group.equal = c("lv.variances", "lv.covariances"))
fit_cfa2 <- cfa(cfa_model, 
                data = df_cca2, 
                group = "member")
anova(fit_cfa1, fit_cfa2) # schemas significantly differ

## merge with the master file
df_cca2 <- df_cca2 %>% subset(select = c(ids, member))
df_cca1 <- df_cca1 %>% left_join(df_cca2, by = "ids")

## plot schematic classes
cca_plot1 <- qgraph::qgraph(cca$modules[[1]]$cormat,
  layout = "spring", theme = "gray", title = "Group 1",
  labels = colnames(cca$modules[[1]]$cormat), esize = 7.5 * exp(-18 / 90) + 1,
  DoNotPlot = TRUE
)
cca_plot2 <- qgraph::qgraph(cca$modules[[3]]$cormat,
  layout = "spring", theme = "gray", title = "Group 2",
  labels = colnames(cca$modules[[2]]$cormat), esize = 7.5 * exp(-18 / 90) + 1,
  DoNotPlot = TRUE
)
cca_plot3 <- qgraph::qgraph(cca$modules[[4]]$cormat,
  layout = "spring", theme = "gray", title = "Group 3",
  labels = colnames(cca$modules[[3]]$cormat), esize = 7.5 * exp(-18 / 90) + 1,
  DoNotPlot = TRUE
)
cca_plot4 <- qgraph::qgraph(cca$modules[[5]]$cormat,
  layout = "spring", theme = "gray", title = "Group 4",
  labels = colnames(cca$modules[[4]]$cormat), esize = 7.5 * exp(-18 / 90) + 1,
  DoNotPlot = TRUE
)

## fig a6
png("./figures/FIGA6.png", 
    units = "in", 
    width = 10, 
    height = 10, 
    res = 500)
par(mfrow = c(2, 2))
plot(cca_plot1)
plot(cca_plot2)
plot(cca_plot3)
plot(cca_plot4)
dev.off()

## correlations for each group
modeldata_cca <- data.frame()
df_cca1 <- df_cca1[is.na(df_cca1$member) == FALSE, ]
thresh <- 20
library(plyr)
for (m in unique(df_cca1$member)) { # this for loop calculates correlations for each class
  print(m)
  group <- compute_correlations_all(
    df_cca1 %>% filter(member == m) %>%
      subset(select = c(
        agecats, 
        faith, 
        prayansr, 
        miracle, 
        comitgod, 
        aftrlife, 
        angels, 
        demons, 
        miracles, 
        god, 
        godclose,
        judgeday, 
        godview, 
        spiritua, 
        okayconv, 
        viewrel, 
        congmust, 
        okaypick, 
        learnrel, 
        doubts, 
        onlyone
      ))
  ) %>% mutate(category = m)
  modeldata_cca <- rbind(modeldata_cca, group)
}
rm(group, m) ## some clean-up again

## fig 6
detach(package:plyr)
png("./figures/FIG06.png",
  units = "in",
  width = 10,
  height = 7.5,
  res = 500
)
modeldata_cca |>
  dplyr::group_by(age, category) %>%
  summarize(
    mean_abs = mean(abs_c, na.rm = TRUE)
  ) %>%
  ggplot(aes(
    x = age,
    y = mean_abs,
    group = category,
    linetype = factor(category)
  )) +
  geom_smooth(
    col = "black", size = 0.5,
    method = "lm", formula = y ~ splines::bs(x, 3), se = FALSE
  ) +
  ylim(0.10, 0.45) +
  xlab("Age") +
  ylab("Pairwise Correlations") +
  scale_x_continuous(breaks = round(seq(min(modeldata_cca$age),
    max(modeldata_cca$age),
    by = 3
  ), 3)) +
  theme_bw() +
  theme(text = element_text(family = "Arial Narrow")) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  scale_linetype_manual(
    values = c(1, 3, 4, 5),
    labels = c("Group 1", "Group 2", "Group 3", "Group 4")
  )
dev.off()

# --- 05: item selection

## varlist
varlist <- c(
  "faith", 
  "prayansr", 
  "miracle", 
  "comitgod", 
  "aftrlife", 
  "angels", 
  "demons",
  "miracles", 
  "god", 
  "godclose", 
  "judgeday", 
  "godview", 
  "spiritua", 
  "okayconv", 
  "viewrel",
  "congmust", 
  "okaypick", 
  "learnrel", 
  "doubts", 
  "onlyone"
)

## simulate
set.seed(211) ## simulations for item heterogeneity
modeldata_sim_items <- (replicate(
  5000,
  run_simulate_sample(modeldata_all, 10)
))
modeldata_sim_coefs <- as.data.frame(t(matrix(unlist(modeldata_sim_items),
  nrow = 4
)))
colnames(modeldata_sim_coefs)[1] <- "a1coef"
colnames(modeldata_sim_coefs)[2] <- "a2coef"
colnames(modeldata_sim_coefs)[3] <- "a1tval"
colnames(modeldata_sim_coefs)[4] <- "a2tval"
modeldata_sim_coefs <- modeldata_sim_coefs %>%
  mutate(
    a1sig = as.numeric(a1tval >= 1.96 | a1tval <= -1.96),
    a2sig = as.numeric(a2tval >= 1.96 | a2tval <= -1.96)
  )
print(describe(modeldata_sim_coefs), digits = 5)

## fig 7
s1 <- ggplot(modeldata_sim_coefs, aes(x = a1coef)) +
  geom_histogram(fill = "grey66", color = "grey20", bins = 25, alpha = 0.75) +
  xlab("Coefficients") +
  ylab("Models") +
  scale_x_continuous(breaks = c(0.0125, 0.0200, 0.0275, 0.0350)) +
  theme_minimal() +
  ggtitle("Age") +
  theme(text=element_text(family = "Arial Narrow"))
s2 <- ggplot(modeldata_sim_coefs, aes(x = a2coef)) +
  geom_histogram(fill = "grey66", color = "grey20", bins = 25, alpha = 0.75) +
  xlab("Coefficients") +
  ylab("Models") +
  scale_x_continuous(breaks = c(-0.0016, -0.0012, -0.0008, -0.0004)) +
  theme_minimal() +
  ggtitle("Age Squared") +
  theme(text=element_text(family = "Arial Narrow"))
png("./figures/FIG07.png", 
    units="in", 
    width=15, 
    height=5, 
    res=500)
grid.arrange(s1, s2, ncol = 2)
dev.off()

# --- 06: appendices

## preps
df_pop <- read.dta13("./data/NSYR_ALL.dta")
df_chg <- read.dta13("./data/NSYR_varchange.dta")
thresh <- 25

## fig A1
change_model <- glm(totalchanges ~ agecats + factor(waves),
  family = "poisson", data = df_chg
)
png("./figures/FIGA1.png", 
    units = "in", 
    width = 10,
    height = 5, 
    res = 500)
plot_model(change_model, type = "pred", terms = "agecats", robust = TRUE) +
  xlab("Age") +
  ylab("The Number of Belief Changes") +
  ggtitle(element_blank()) +
  scale_x_continuous(breaks = round(seq(min(df_chg$agecats),
    max(df_chg$agecats),
    by = 1
  ), 1)) +
  scale_y_continuous(breaks = c(4, 5, 6, 7, 8), limits = c(4, 8)) +
  theme_minimal() +
  theme(text = element_text(family = "Arial Narrow"))
dev.off()

## panel attrition: drop-outs & all-ins
df_pop <- df_pop %>%
  dplyr::group_by(ids) %>%
  dplyr::mutate(
    counts = n(),
    now3 = as.numeric(waves %in% c(1, 2)),
    now4 = as.numeric(waves %in% c(1, 2, 3))
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(drop = as.numeric(counts < 4))
library(plyr)

## 1
df_drops0 <- df_pop %>% # present in all waves
  filter(drop == 0) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels, 
    demons, 
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone
  )) %>%
  as.data.frame() %>%
  compute_correlations_all()
df_drops0$drop <- 0

## 2
df_drops1 <- df_pop %>% # drop in just one of the waves
  filter(drop == 1) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels, 
    demons, 
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone)) %>%
  as.data.frame() %>%
  compute_correlations_all()
df_drops1$drop <- 1

## 3
df_drops2 <- df_pop %>% # not present after wave 2
  filter(now3 == 1) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels, 
    demons, 
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone)) %>%
  as.data.frame() %>%
  compute_correlations_all()
df_drops2$drop <- 2

## 4
df_drops3 <- df_pop %>% # not present after wave 3
  filter(now4 == 1) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife, 
    angels, 
    demons, 
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel, 
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone)) %>%
  as.data.frame() %>%
  compute_correlations_all()
df_drops3$drop <- 3
modeldata_drops <- rbind(df_drops0, df_drops1, df_drops2, df_drops3)

## fig a4
png("./figures/FIGA4.png", 
    units = "in", 
    width = 10, 
    height = 7.5, 
    res = 500)
modeldata_drops %>%
  ggplot(aes(x = age, y = abs_c, group = drop, linetype = factor(drop))) +
  geom_smooth(
    col = "black", size = 0.5,
    method = "lm", formula = y ~ splines::bs(x, 3), se = F
  ) +
  xlab("Age") +
  ylab("Pairwise Correlations") +
  scale_x_continuous(breaks = round(seq(min(modeldata_drops$age),
    max(modeldata_drops$age),
    by = 3
  ), 3)) +
  theme_bw() +
  theme(text = element_text(family = "Arial Narrow")) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank()
  ) +
  scale_linetype_manual(
    values = c(1, 2, 3, 4),
    labels = c(
      "No Attrition",
      "Present in All But One Wave",
      "Not Present After W = 2",
      "Not Present After W = 3"
    )
  )
dev.off()

## attrition: different groups
df_counts <- df_pop %>%
  mutate(gender = if_else(gender == 2, 0, gender)) |> 
  group_by(agecats) %>% # percentage for groups
  summarise_all(mean, na.rm = TRUE) %>%
  melt(id.vars = "agecats") %>%
  mutate(variable = factor(variable,
    levels = category_lists,
    labels = category_label
  )) %>%
  na.omit()
hor_lines <- df_pop %>%
  group_by(waves) %>% # percentage for groups at wave = 1
  summarise_all(mean, na.rm = TRUE) %>%
  melt(id.vars = "waves") %>%
  filter(waves == 1) %>%
  mutate(variable = factor(variable,
    levels = category_lists,
    labels = category_label
  )) %>%
  na.omit()
df_counts <- left_join(df_counts, hor_lines, by = "variable")

## fig a2
png("./figures/FIGA2.png", 
    units = "in", 
    width = 10, 
    height = 10, 
    res = 500)
ggplot(df_counts, aes(x = agecats, y = value.x)) +
  geom_line(size = 0.75) +
  geom_hline(aes(yintercept = value.y), 
             linetype = "dashed", 
             size = 0.75, 
             col = "gray") +
  geom_ribbon(aes(ymin = value.x, 
                  ymax = value.y), 
              fill = "gray", alpha = 0.5) +
  facet_wrap(~variable, nrow = 4) +
  theme_bw() +
  ylim(0, 1) +
  theme(text = element_text(family = "Arial Narrow")) +
  scale_x_continuous(breaks = round(seq(min(df_counts$agecats),
    max(df_counts$agecats),
    by = 3
  ), 3)) +
  labs(x = "Age", y = "Percentage")
dev.off()

## attrition effects
df_lesspeople <- read.dta13("./data/NSYR_ALL.dta") %>% # this is for belief-only data
  filter(evercollege == 0 & rwhites == 0 & income == 0) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife,
    angels, 
    demons,
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel,
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone
  ))
df_morepeople <- read.dta13("./data/NSYR_ALL.dta") %>% # this is for belief-only data
  filter(evercollege == 1 & rwhites == 1 & income == 1) %>%
  subset(select = c(
    agecats, 
    faith, 
    prayansr, 
    miracle, 
    comitgod, 
    aftrlife,
    angels, 
    demons,
    miracles, 
    god, 
    godclose,
    judgeday, 
    godview, 
    spiritua, 
    okayconv, 
    viewrel,
    congmust, 
    okaypick, 
    learnrel, 
    doubts, 
    onlyone
  ))
thresh <- 10
modeldata_lesspeople <- 
  compute_correlations_all(df_lesspeople) %>% 
  mutate(category = "Low Attrition")
modeldata_morepeople <- 
  compute_correlations_all(df_morepeople) %>% 
  mutate(category = "High Attrition")
modeldata_summary <- rbind(modeldata_lesspeople, modeldata_morepeople)

detach(package:plyr)

## fig A3
png("./figures/FIGA3.png", 
    units = "in",
    width = 5, 
    height = 5, 
    res = 500)
modeldata_summary %>%
  group_by(age, category) %>%
  dplyr::summarise(mean = mean(abs_c, na.rm = TRUE)) %>%
  ggplot(aes(x = age, y = mean, group = category)) +
  geom_smooth(aes(x = age, y = mean, col = category),
    method = "lm", formula = y ~ splines::bs(x, 3), size = 1.5, se = FALSE
  ) +
  scale_color_manual(
    values = c("gray50", "gray15"),
    labels = c("Group = 0", "Group = 1")
  ) +
  xlab("Age") +
  ylab("Pairwise Correlations") +
  ylim(0, 0.5) +
  scale_x_continuous(breaks = round(seq(min(modeldata_lesspeople$age),
    max(modeldata_lesspeople$age),
    by = 3
  ), 3)) +
  theme_bw() +
  theme(text = element_text(family = "Arial Narrow")) +
  theme(
    legend.position = "bottom",
    legend.title = element_blank()
  )
dev.off()

# --- 07: robustness test: sampling

modeldata_bdf <- data.frame() ## start

## parallel computing for bootstrapping
library(parallel) ## for parallel computing in Windows
copies_of_r_cluster <- makeCluster(8) ## number of clusters
clusterExport(
  copies_of_r_cluster,
  c(
    "df_all", "modeldata_all", "ages", "thresh", "modeldata_bdf",
    "compute_correlations_bs1", "compute_correlations_bs2"
  )
)
clusterEvalQ(
  copies_of_r_cluster,
  c(
    "df_all", "modeldata_all", "ages", "thresh", "modeldata_bdf",
    "compute_correlations_bs1", "compute_correlations_bs2"
  )
)
clusterEvalQ(copies_of_r_cluster, {
  library(psych)
  library(plyr)
  library(janitor)
  library(stringr)
  library(ggpubr)
  library(sjstats)
})
modeldata_bls <- parLapply(copies_of_r_cluster, ages,
                           fun = compute_correlations_bs1
) ## bootstrap 1,000 files for each age
save(modeldata_bls, file = "./data/modeldata_bootstrapped1.saved")
modeldata_bdf <- parLapply(copies_of_r_cluster, 1:1000,
                           fun = compute_correlations_bs2
) ## create data-frames for bootstrapped files
save(modeldata_bdf, file = "./data/modeldata_bootstrapped2.saved")
stopCluster(copies_of_r_cluster)

## bootstraps & changes in the structure of correlations
nt_cor <- matrix(NA, nrow = length(ages),
                 ncol = 1001) ## empty matrix
nt_cor[,1] = sort(ages)
nt_cen <- matrix(NA, nrow = length(ages), 
                 ncol = 1001) ## empty matrix
nt_cen[,1] = sort(ages)
for (i in 1:1000) {
  print(i)
  e <- modeldata_bdf[[i]]
  e$x <- modeldata_all$x[match(e$j, modeldata_all$j)]
  e$y <- modeldata_all$y[match(e$j, modeldata_all$j)]
  e$weight <- e$abs_c
  e$weight[e$weight < 0] <- 0
  e$weight[e$weight > 1] <- 1
  matrix_initial <- 1
  for (a in ages) {
    sub <- e[e$age == a, ]
    g <- graph_from_data_frame(sub[, c("x", 
                                       "y", 
                                       "weight")], directed = FALSE)
    nt_cor[matrix_initial, i + 1] <- 
      2 * sum((E(g)$weight)) / ((vcount(g) * (vcount(g) - 1)))
    nt_cen[matrix_initial, i + 1] <- centralize(
      eigen_centrality(
        g,
        weights = E(g)$weigth
      )$vector,
      theoretical.max = 20, normalized = TRUE
    )
    matrix_initial <- matrix_initial + 1
  }
}
rm(matrix_initial, e, sub, i, g, a) ## clean-up
detach(package:plyr) ## for dplyr to work properly
nt_cen_grouped <- data.frame(ages)
nt_cen_grouped$mean <- NA
nt_cor_grouped <- data.frame(ages)
nt_cor_grouped$mean <- NA
for (a in 1:length(ages)) {
  nt_cen_grouped$mean[a] <- mean(nt_cen[a, 2:1001], na.rm = TRUE)
  nt_cor_grouped$mean[a] <- mean(nt_cor[a, 2:1001], na.rm = TRUE)
  nt_cen_grouped$sd[a] <- sd(nt_cen[a, 2:1001], na.rm = TRUE)
  nt_cor_grouped$sd[a] <- sd(nt_cor[a, 2:1001], na.rm = TRUE)
}
rm(a) ## clean-up again!

## visualizing centralization and constraint
viz_central <- ggplot(nt_cen_grouped, aes(x = ages, y = mean)) +
  geom_smooth(
    se = F, col = "black", size = 1, method = "lm",
    formula = y ~ splines::bs(x, 3)
  ) +
  geom_smooth(aes(x = ages, y = mean + 1.96 * sd),
              se = F, col = "gray50", size = 0.5, method = "lm",
              formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  geom_smooth(aes(x = ages, y = mean - 1.96 * sd),
              se = F, col = "gray50", size = 0.5, method = "lm",
              formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  ggtitle("Centralization") +
  xlab("Age") +
  ylab(element_blank()) +
  ylim(0.15, 0.45) +
  theme_minimal() +
  theme(text = element_text(family = "Arial Narrow")) +
  scale_x_continuous(breaks = round(seq(min(modeldata_all$age), 
                                        max(modeldata_all$age), by = 1), 1))
viz_correlations <- ggplot(nt_cor_grouped, aes(x = ages, y = mean)) +
  geom_smooth(
    se = F, col = "black", size = 1, method = "lm",
    formula = y ~ splines::bs(x, 3)
  ) +
  geom_smooth(aes(x = ages, y = mean + 1.96 * sd),
              se = F, col = "gray50", size = 0.5, method = "lm",
              formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  geom_smooth(aes(x = ages, y = mean - 1.96 * sd),
              se = F, col = "gray50", size = 0.5, method = "lm",
              formula = y ~ splines::bs(x, 3), linetype = "dashed"
  ) +
  ggtitle("Constraint") +
  xlab("Age") +
  ylab(element_blank()) +
  ylim(0.15, 0.45) +
  theme_minimal() +
  theme(text = element_text(family = "Arial Narrow")) +
  scale_x_continuous(breaks = round(seq(min(modeldata_all$age), 
                                        max(modeldata_all$age), by = 1), 1))

## fig 4
png("./figures/FIG04.png", 
    units="in", 
    width=10, 
    height=5, 
    res=500)
grid.arrange(viz_correlations, viz_central, nrow = 1)
dev.off()

## linear regressions for collapsed data frames
nt_cen_grouped <- nt_cen_grouped %>%
  mutate(ages_r = ages - 13)
nt_cor_grouped <- nt_cor_grouped %>%
  mutate(ages_r = ages - 13)
summary(lm(mean ~ ages_r + I(ages_r^2), nt_cen_grouped))
summary(lm(mean ~ ages_r + I(ages_r^2), nt_cor_grouped))

## --- fini
