# Loader pakker

library(dplyr)
library(ggplot2)

#### DATA  ####

# Indlæser data

D <- read.csv("C:\\Users\\victo\\Documents\\r-filer\\valgbefolk.csv", dec = ".")

# Laver en til uden stemmeret

D <- D %>%
  mutate(valgbar_u = (valgbar-1)*-1)

# Indlæser data om fremmede

Fr <- read.csv("C:\\Users\\victo\\Documents\\r-filer\\fremmede.csv", sep = ";", dec = ",")

# Fletter ind i D

D <- left_join(D, Fr, by = "aar")

# Laver ny kollone med andel statsborgere

D <- D %>%
  mutate(stats = (udl - 1)*-1)

#### PLOTS ####

# Laver korrekte noter

D[7,3] <- "1) Uberygtede mænd over 30 år med egen husstand, som ikke har modtaget fattighjælp"

lovaendring_notes <- paste(
  D[!is.na(D$lovaendring) & D$lovaendring != "", "lovaendring"],
  collapse = ".\n"
)

lovaendring_notes <- paste0(lovaendring_notes, ".\n", "Kilder: Danmarks Statistik (2024), Velfærdsministeriet (2009), \"Valgretten gennem tiderne frem til 1978\"")

# Plot

plot_script <- function(data, x_var, y_var, title, caption, note_column, y_axis_title) {
  ggplot(data[data$aar %in% c(1866:2024) & !is.na(data[[y_var]]), ], aes_string(x_var, y_var)) +
    geom_point(na.rm = TRUE) +
    geom_path(na.rm = TRUE) +
    geom_vline(data = data[!is.na(data$lovaendring) & data$lovaendring != "", ],
               aes(xintercept = aar), color = "red", linetype = "dashed") +
    geom_text(data = data[!is.na(data$lovaendring) & data$lovaendring != "", ],
              aes(x = aar, y = 0.95, label = !!sym(note_column)), color = "red", hjust = -0.1) +
    ggtitle(title) +
    scale_y_continuous(labels = scales::percent, limits = c(0,1), breaks=seq(0,1,0.1), expand = c(0, 0)) +
    scale_x_continuous(
      breaks = unique(data[!is.na(data$valgbar_u), "aar"]),  # Dynamically set breaks
      expand = c(0, 3)
    ) +
    labs(
      caption = caption,
      x = "Folketingsvalg",
      y = y_axis_title
    ) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(angle = 90, vjust = 0.5),
      panel.grid.major.x = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.minor.y = element_blank(),
      plot.caption = element_text(hjust = 0, color = "black", size = 10)
    )
}

# Genererer et par versioner

plot <- plot_script(
  data = D,
  x_var = "aar",
  y_var = "avalgbar",
  title = "Andel bosiddende i Danmark med stemmeret til Folketinget",
  caption = lovaendring_notes,
  note_column = "note",
  y_axis_title = "Andel med stemmeret"
)


# Eksporterer ny csv

write.csv(D, "C:\\Users\\victo\\Documents\\r-filer\\valgbefolk2.csv")