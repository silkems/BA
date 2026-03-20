#### Libraries ####
library(tidyverse)
library(scales)

########################################################

#### Data exploration ####

#### 1 plot - Anullerede og gennemførte ordre plot ####
plot_data <- cleaned %>%
  mutate(Udfald = factor(Cancelled,
                         levels = c(0,1),
                         labels = c("Gennemført","Annulleret"))) %>%
  count(Udfald) %>%
  mutate(
    pct = n / sum(n)
  )

ggplot(plot_data, aes(x = Udfald, y = pct, fill = Udfald)) +
  
  geom_col(width = 0.6, show.legend = FALSE) +
  
  geom_text(
    aes(label = percent(pct, accuracy = 0.1)),
    vjust = -0.3,
    size = 5
  ) +
  
  scale_fill_manual(values = c("#19285f", "#D7263D")) +
  
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0,1),
    expand = expansion(mult = c(0,0.08))
  ) +
  
  labs(
    title = "Næsten hver sjette fiberordre annulleres",
    subtitle = "Andel gennemførte og annullerede ordrer",
    x = "Ordreudfald",
    y = "Andel af ordrer",
    caption = "Kilde: TDC NET"
  ) +
  
  theme_minimal(base_size = 14) +
  
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 13),
    axis.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    plot.caption = element_text(hjust = 0, size = 10, colour = "grey40")
  )


#### 2 plot - Annulleringsrate pr. Service Provider (SP) ####

overall_rate <- mean(cleaned$Cancelled)

sp_plot_data <- cleaned %>%
  group_by(SP_grouped) %>%
  summarise(
    n = n(),
    cancel_rate = mean(Cancelled),
    .groups = "drop"
  ) %>%
  arrange(desc(cancel_rate)) %>%
  mutate(SP_grouped = factor(SP_grouped, levels = SP_grouped))

ggplot(sp_plot_data, aes(x = SP_grouped, y = cancel_rate)) +
  geom_col(width = 0.65, fill = "#19285f") +
  geom_hline(yintercept = overall_rate, linetype = "dashed", color = "#D7263D", linewidth = 1) +
  geom_text(
    aes(label = percent(cancel_rate, accuracy = 0.1)),
    vjust = -0.35,
    size = 4.6,
    fontface = "bold",
    color = "grey15"
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, max(sp_plot_data$cancel_rate) * 1.12),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Annulleringsraten varierer på tværs af service providers",
    subtitle = "Den stiplede linje viser den samlede annulleringsrate",
    x = "Service provider (SP)",
    y = "Annulleringsrate",
    caption = "Kilde: TDC NET"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", size = 18),
    plot.subtitle = element_text(size = 12.5, colour = "grey35"),
    axis.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 25, hjust = 1),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    plot.caption = element_text(hjust = 0, size = 10, colour = "grey40")
  )


#### 3 plot - Leveringstid og annullering ####

plot_logistic_binned <- function(df, x, bin_width = 5, min_n = 30,
                                 line_color = "#0a3c66",
                                 title = "Sammenhæng mellem leveringstid og annulleringsrisiko",
                                 subtitle = "Observerede bin-gennemsnit og estimeret logistisk sammenhæng",
                                 xlab = "Lead time (dage)") {
  
  x_sym <- rlang::ensym(x)
  x_name <- rlang::as_string(x_sym)
  
  x_min <- floor(min(dplyr::pull(df, !!x_sym), na.rm = TRUE))
  x_max <- ceiling(max(dplyr::pull(df, !!x_sym), na.rm = TRUE))
  
  bins <- df %>%
    mutate(
      bin = cut(
        !!x_sym,
        breaks = seq(x_min, x_max + bin_width, by = bin_width),
        include.lowest = TRUE
      )
    ) %>%
    group_by(bin) %>%
    summarise(
      mid = mean(!!x_sym, na.rm = TRUE),
      rate = mean(Cancelled, na.rm = TRUE),
      n = n(),
      .groups = "drop"
    ) %>%
    filter(n >= min_n, mid <= 250)
  
  f <- stats::as.formula(paste("Cancelled ~", x_name))
  m <- glm(f, data = df, family = binomial(link = "logit"))
  
  curve <- data.frame(xv = seq(x_min, 250, by = 1))
  names(curve) <- x_name
  curve$pred <- predict(m, newdata = curve, type = "response")
  
  ggplot() +
    geom_point(
      data = bins,
      aes(x = mid, y = rate),
      size = 2.8,
      shape = 21,
      fill = "black",
      color = "white",
      stroke = 0.3
    ) +
    geom_line(
      data = curve,
      aes_string(x = x_name, y = "pred"),
      linewidth = 1.6,
      color = line_color
    ) +
    scale_y_continuous(
      limits = c(0, 1),
      labels = scales::percent_format(accuracy = 1)
    ) +
    coord_cartesian(xlim = c(0, 250)) +
    labs(
      title = title,
      subtitle = subtitle,
      x = xlab,
      y = "Sandsynlighed for annullering",
      caption = "Kilde: TDC NET"
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(face = "bold", size = 18, hjust = 0.5),
      plot.subtitle = element_text(size = 13, hjust = 0.5, color = "gray40"),
      axis.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      plot.caption = element_text(hjust = 1, size = 10, colour = "grey40")
    )
}

# Plot
plot_logistic_binned(
  cleaned,
  LeadTime,
  bin_width = 5,
  min_n = 30,
  title = "Annulleringsrisikoen stiger med længere leveringstid",
  subtitle = "Observerede bin-gennemsnit og estimeret logistisk sammenhæng",
  xlab = "Lead time (dage)"
)

#### 4 plot - annulleringsraten for teknikerbesøg ####

tech_plot <- cleaned %>% 
  group_by(Technician_needed) %>%
  summarise(
    cancellation_rate = mean(Cancelled),
    n = n(),
    .groups = "drop"
  ) %>%
  mutate(
    Technician_label = case_when(
      Technician_needed == "No" ~ "Intet teknikerbesøg nødvendigt",
      Technician_needed == "Yes" ~ "Teknikerbesøg nødvendigt",
      Technician_needed == "Unknown" ~ "Ikke registreret"
    )
  )

ggplot(tech_plot, aes(x = Technician_label, y = cancellation_rate)) +
  geom_col(fill = "#0a3c66", width = 0.65) +
  geom_text(
    aes(label = percent(cancellation_rate, accuracy = 0.1)),
    vjust = -0.35,
    fontface = "bold",
    size = 5
  ) +
  geom_text(
    aes(label = paste0("Antal ordrer: ", comma(n))),
    vjust = 1.8,
    color = "white",
    fontface = "bold",
    size = 4
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  labs(
    title = "Annulleringsraten er markant højere for ordrer, der kræver teknikerbesøg",
    x = NULL,
    y = "Annulleringsrate",
    caption = "Kilde: TDC NET"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text = element_text(face = "bold")
  )


#### 5 plot - Heatmap for leveringstid og teknikerbehov ####

heatmap_plot <- cleaned %>%
  filter(!is.na(LeadTime)) %>%
  mutate(
    LeadTime_group = cut(
      LeadTime,
      breaks = c(0, 7, 14, 30, 60, 90, 180, 365),
      include.lowest = TRUE,
      right = FALSE,
      labels = c("0-6 dage", "7-13 dage", "14-29 dage", "30-59 dage",
                 "60-89 dage", "90-179 dage", "180+ dage")
    ),
    Technician_label = case_when(
      Technician_needed == "No" ~ "Intet teknikerbesøg nødvendigt",
      Technician_needed == "Yes" ~ "Teknikerbesøg nødvendigt",
      Technician_needed == "Unknown" ~ "Ikke registreret i systemet"
    )
  ) %>%
  group_by(LeadTime_group, Technician_label) %>%
  summarise(
    cancellation_rate = mean(as.numeric(as.character(Cancelled))),
    n = n(),
    .groups = "drop"
  )

ggplot(heatmap_plot, aes(x = LeadTime_group, y = Technician_label, fill = cancellation_rate)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(
    aes(label = percent(cancellation_rate, accuracy = 1)),
    fontface = "bold",
    size = 4
  ) +
  scale_fill_gradient(
    low = "#DCEAF7",
    high = "#0A3C66",
    labels = percent_format(accuracy = 1)
  ) +
  labs(
    title = "Annulleringsraten stiger ved længere leveringstid og teknikerbehov",
    x = "Lead time",
    y = NULL,
    fill = "Annulleringsrate",
    caption = "Kilde: TDC NET"
  ) +
  theme_classic(base_size = 14) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    axis.text.x = element_text(angle = 30, hjust = 1, face = "bold"),
    axis.text.y = element_text(face = "bold"),
    legend.position = "right"
  )

