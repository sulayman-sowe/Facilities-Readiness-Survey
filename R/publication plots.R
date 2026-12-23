######script


# Plot 1: respondent roles

library(dplyr)
library(ggplot2)

role_data <- profile_summary %>%
  filter(
    variable == "What is your role in this facility?",
    response != "<missing>"
  ) %>%
  mutate(
    response = reorder(response, percentage),
    label = paste0(n, " (", round(percentage, 1), "%)")
  )

# Create the plot
role_plot <- ggplot(
  role_data,
  aes(x = response, y = percentage)
) +
  geom_col(
    fill = "#287C83",
    width = 0.7
  ) +
  geom_text(
    aes(label = label),
    hjust = -0.15,
    size = 3.7,
    color = "#263238"
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(
    breaks = seq(0, 30, 5),
    limits = c(0, 30),
    expand = expansion(mult = c(0, 0.25)),
    labels = function(x) paste0(x, "%")
  ) +
  labs(
    title = "Respondents' Roles in Health Facilities",
    x = NULL,
    y = "Percentage of respondents"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 16, face = "bold",
      color = "#20343B"
    ),
    axis.text.y = element_text(
      size = 10.5, color = "#263238"
    ),
    axis.text.x = element_text(
      color = "grey35"
    ),
    axis.title.x = element_text(
      face = "bold"
    ),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(
      color = "#E5E9EC"
    ),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    plot.margin = margin(10, 35, 10, 10)
  )

# Display the plot
role_plot

# Save the figure
ggsave(
  "outputs/figures/respondent_roles.png",
  role_plot,
  width = 10,
  height = 6.5,
  dpi = 600
)


# Plot 2: facilities by Emirate

emirate_data <- profile_summary %>%
  filter(
    variable == "Emirate within which the Facility is located",
    response != "<missing>"
  ) %>%
  mutate(
    response = reorder(response, percentage),
    label = paste0(n, " (", round(percentage, 1), "%)")
  )

# Create the plot
emirate_plot <- ggplot(
  emirate_data,
  aes(x = response, y = percentage)
) +
  geom_col(
    fill = "#287C83",
    width = 0.7
  ) +
  geom_text(
    aes(label = label),
    hjust = -0.15,
    size = 3.8,
    color = "#263238"
  ) +
  coord_flip(clip = "off") +
  scale_y_continuous(
    breaks = scales::breaks_pretty(n = 5),
    labels = function(x) paste0(x, "%"),
    expand = expansion(mult = c(0, 0.22))
  ) +
  labs(
    title = "Distribution of Facilities by Emirate",
    x = NULL,
    y = "Percentage of facilities"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      size = 16, face = "bold", color = "#20343B"
    ),
    axis.text.y = element_text(
      size = 11, color = "#263238"
    ),
    axis.text.x = element_text(color = "grey35"),
    axis.title.x = element_text(face = "bold"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "#E5E9EC"),
    plot.title.position = "plot",
    plot.margin = margin(10, 35, 10, 10)
  )

# Display the plot
print(emirate_plot)

# Save the figure
ggsave(
  "outputs/figures/facilities_by_emirate.png",
  emirate_plot,
  width = 9,
  height = 5.5,
  dpi = 600
)