#### libraries ####
library(tidyverse)
library(ggplot2)

#### read data ####
NR7 <- read.csv2("C:/R projects github/coop4cbd_7NR_analysis/data/NR7_FAIR_assessment.csv",
                 dec=",")

#### data handling ####
NR7$F <- as.numeric(NR7$F)
NR7$A <- as.numeric(NR7$A)
NR7$I <- as.numeric(NR7$I)
NR7$R <- as.numeric(NR7$R)
NR7 <- NR7 %>% mutate(FAIR = rowMeans(pick(F:R), na.rm = TRUE))
NR7$indicator_code <- as.factor(NR7$indicator_code)
NR7$indicator_code <- factor(NR7$indicator_code,
                             levels= c("A.1","A.2","A.3","A.4","B.1","C.1","C.2","D.1","D.2","D.3",
                                       "1.1","2.1","3.1","5.1","6.1","7.1","7.2","9.1","9.2",
                                       "10.1","10.2","12.1","15.1","18.1","18.2","21.1","22.1") 
                             )
NR7$party <- as.factor(NR7$party)


#### FAIR by indicator ####

df_box <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code)
  ) %>%
  filter(
    !is.na(FAIR),
    !is.na(indicator_code),
    FAIR >= 0,
    FAIR <= 100
  )

n_labels <- df_box %>%
  count(indicator_code, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = indicator_code, y = FAIR)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
#  geom_hline(
#    yintercept = 0,
#    linewidth = 0.3
#  ) +
  geom_text(
    data = n_labels,
    aes(
      x = indicator_code,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Indicator",
    y = "FAIR"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )

#### F by indicator ####

df_box <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code)
  ) %>%
  filter(
    !is.na(F),
    !is.na(indicator_code),
    F >= 0,
    F <= 100
  )

n_labels <- df_box %>%
  count(indicator_code, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = indicator_code, y = F)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
#  geom_hline(
#    yintercept = 0,
#    linewidth = 0.3
#  ) +
  geom_text(
    data = n_labels,
    aes(
      x = indicator_code,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Indicator",
    y = "Findable"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )


#### A by indicator ####

df_box <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code)
  ) %>%
  filter(
    !is.na(A),
    !is.na(indicator_code),
    A >= 0,
    A <= 100
  )

n_labels <- df_box %>%
  count(indicator_code, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = indicator_code, y = A)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
#  geom_hline(
#    yintercept = 0,
#    linewidth = 0.3
#  ) +
  geom_text(
    data = n_labels,
    aes(
      x = indicator_code,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Indicator",
    y = "Accessible"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )


#### I by indicator ####

df_box <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code)
  ) %>%
  filter(
    !is.na(I),
    !is.na(indicator_code),
    I >= 0,
    I <= 100
  )

n_labels <- df_box %>%
  count(indicator_code, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = indicator_code, y = I)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
#  geom_hline(
#    yintercept = 0,
#    linewidth = 0.3
#  ) +
  geom_text(
    data = n_labels,
    aes(
      x = indicator_code,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Indicator",
    y = "Interoperable"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )

#### R by indicator ####

df_box <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code)
  ) %>%
  filter(
    !is.na(R),
    !is.na(indicator_code),
    R >= 0,
    R <= 100
  )

n_labels <- df_box %>%
  count(indicator_code, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = indicator_code, y = R)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
#  geom_hline(
#    yintercept = 0,
#    linewidth = 0.3
#  ) +
  geom_text(
    data = n_labels,
    aes(
      x = indicator_code,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Indicator",
    y = "Reusable"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )

#### FAIR by party ####

df_box <- NR7 %>%
  mutate(
    iso3c = as.factor(iso3c)
  ) %>%
  filter(
    !is.na(FAIR),
    !is.na(iso3c),
    FAIR >= 0,
    FAIR <= 100
  )

n_labels <- df_box %>%
  count(iso3c, name = "n") %>%
  mutate(
    label = n, #paste0("n = ", n)
    label_y = -5
  )

ggplot(df_box, aes(x = iso3c, y = FAIR)) +
  geom_boxplot(
    width = 0.55,
    outlier.shape = 16,
    outlier.size = 1.5,
    outlier.alpha = 0.6
  ) +
  #  geom_hline(
  #    yintercept = 0,
  #    linewidth = 0.3
  #  ) +
  geom_text(
    data = n_labels,
    aes(
      x = iso3c,
      y = label_y,
      label = label
    ),
    inherit.aes = FALSE,
    size = 3
  ) +
  scale_y_continuous(
    breaks = seq(0, 100, 20),
    expand = c(0, 0)
  ) +
  coord_cartesian(
    ylim = c(-10, 100)
  ) +
  labs(
    x = "Party",
    y = "FAIR"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1
    ),
    panel.grid.minor = element_blank()
  )


#### FAIR by party and indicator ####
df_bar <- NR7 %>%
  mutate(
    indicator_code = as.factor(indicator_code),
    party = as.factor(party)
  ) %>%
  filter(
    !is.na(FAIR),
    !is.na(indicator_code),
    !is.na(party),
    FAIR >= 0,
    FAIR <= 100
  ) %>%
  group_by(party, indicator_code) %>%
  summarise(
    mean_FAIR = mean(FAIR, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

plot_one_party <- function(party_name) {
  ggplot(filter(df_bar, party == party_name),
         aes(x = indicator_code, y = mean_FAIR)) +
    geom_col(width = 0.7) +
    #    geom_text(
    #      aes(label = paste0("n = ", n)),
    #      vjust = -0.3,
    #      size = 3
    #    ) +
    scale_y_continuous(
      breaks = seq(0, 100, 20),
      expand = expansion(mult = c(0, 0.08))
    ) +
    coord_cartesian(
      ylim = c(0, 100),
      clip = "off"
    ) +
    labs(
      title = paste("Party:", party_name),
      x = "Indicator code",
      y = "Mean FAIR"
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      panel.grid.minor = element_blank()
    )
}

party_plots <- setNames(
  lapply(levels(df_bar$party), plot_one_party),
  levels(df_bar$party)
)

party_plots[["United Kingdom of Great Britain and Northern Ireland"]]
party_plots[["Finland"]]
party_plots[["Norway"]]
party_plots[["Malta"]]
party_plots[["Austria"]]
party_plots[["Germany"]]
party_plots[["European Union"]]
party_plots[["Albania"]]
party_plots[["Estonia"]]
party_plots[["Belgium"]]
party_plots[["Hungary"]]
party_plots[["Israel"]]
party_plots[["Netherlands (Kingdom of the)"]]
