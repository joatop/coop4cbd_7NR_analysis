library(tidyverse)
library(ggplot2)
NR7 <- read.csv2("C:/R projects github/coop4cbd_7NR_analysis/data/NR7_FAIR_assessment.csv",
                 dec=",")

NR7 <- NR7 %>% mutate(FAIR = rowMeans(pick(F:R), na.rm = TRUE))
NR7$indicator_code <- as.factor(NR7$indicator_code)
NR7$indicator_code <- factor(NR7$indicator_code,
                             levels= c("A_1","A_2","A_3","A_4","B_1","C_1","C_2","D_1","D_2","D_3",
                                       "1_1","2_1","3_1","5_1","6_1","7_1","7_2","9_1","9_2",
                                       "10_1","10_2","12_1","15_1","18_1","18_2","21_1","22_1") 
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
party_plots[["Malta"]]
party_plots[["Austria"]]
party_plots[["Germany"]]
party_plots[["European Union"]]
party_plots[["Albania"]]
party_plots[["Estonia"]]
party_plots[["Belgium"]]
party_plots[["Hungary"]]
