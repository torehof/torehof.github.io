library(data.table)
library(ggplot2)
library(ggtext)
library(grid)

band <- data.table(
  member = c(
    "Jørgen Greiner", "Mattis Janitz", "Tore Hofstad",
    "Alexander Lindbäck", "Hans Fredheim", "Claes Terjesen",
    "Thomas Haugbro", "Roald Madland", "Per Erik Tørfoss",
    "Mats Monstad", "Bjørn Arne Johansen"
  ),
  instrument = c(
    "Bass/vocal", "Guitar", "Keyboards",
    "Drums", "Keyboards", "Drums",
    "Guitar", "Keyboards", "Drums",
    "Drums", "Guitar"
  ),
  start = as.Date(c(
    "1998-09-01", "1998-09-01", "1999-01-01",
    "2000-01-01", "2001-01-01", "2006-01-01",
    "2009-01-01", "2013-01-01", "2015-01-01",
    "2017-01-01", "2019-01-01"
  )),
  end = as.Date(c(
    "2022-01-01", "2022-01-01", "2022-01-01",
    "2006-01-01", "2009-01-01", "2015-01-01",
    "2016-01-01", "2022-01-01", "2016-01-01",
    "2022-01-01", "2022-01-01"
  ))
)

current_members <- c(
  "Jørgen Greiner", "Mattis Janitz", "Tore Hofstad",
  "Roald Madland", "Mats Monstad", "Bjørn Arne Johansen"
)

current_end <- Sys.Date()

band[member %in% current_members, end := current_end]

band[, member := factor(member, levels = rev(member))]
band[, instrument := factor(
  instrument,
  levels = c("Bass/vocal", "Guitar", "Keyboards", "Drums")
)]

# This is a visual indication of reduced involvement, not a departure date.
# Keep the approximate transition dates fixed when the figure is regenerated.
fading_member <- "Roald Madland"
fade_start <- as.Date("2024-12-01")
fade_end <- as.Date("2026-12-01")
fade_min_alpha <- 0.06
member_linewidth <- 5

album_breaks <- as.Date(c(
  "2000-01-01", "2005-01-01", "2008-01-01",
  "2012-01-01", "2020-01-01", "2025-01-01"
))

# Use the repository copies so figure generation does not need network access.
album_files <- file.path(
  "images",
  "album-covers",
  c(
    "its_a_picnic.jpg",
    "the_castle_massacre.jpg",
    "discotheque.jpg",
    "Hurricane.jpg",
    "ZigZag.jpg",
    "PING_Songs_From_The_Nebula.jpg"
  )
)

missing_covers <- album_files[!file.exists(album_files)]
if (length(missing_covers) > 0L) {
  stop(
    "Missing album cover files: ",
    paste(missing_covers, collapse = ", "),
    call. = FALSE
  )
}

album_labels <- sprintf(
  "<img src='%s' width='65' /><br>",
  normalizePath(album_files, winslash = "/", mustWork = TRUE)
)

cols <- c(
  "Bass/vocal" = "#b9721d",
  "Guitar"     = "#dcc27a",
  "Keyboards"  = "#86d0aa",
  "Drums"      = "#009a99"
)

# Draw one continuous gradient to avoid seams between translucent segments.
fading_band <- band[member == fading_member]
fade_dates <- sort(unique(c(
  fading_band$start,
  fading_band$end,
  seq(fade_start, fade_end, length.out = 101L)
)))
fade_dates <- fade_dates[
  fade_dates >= fading_band$start & fade_dates <= fading_band$end
]
progress <- pmin(1, pmax(0,
  as.numeric(fade_dates - fade_start) / as.numeric(fade_end - fade_start)
))
opacity <- 1 - (1 - fade_min_alpha) * (3 * progress^2 - 2 * progress^3)

# Match geom_segment's physical linewidth, including its rounded end caps.
line_height <- unit(member_linewidth * ggplot2::.pt / 96, "inches")
fade_grob <- roundrectGrob(
  width = unit(1, "npc") + line_height,
  height = line_height,
  r = line_height / 2,
  name = "roald-fade",
  gp = gpar(
    col = NA,
    fill = linearGradient(
      colours = scales::alpha(cols[as.character(fading_band$instrument)], opacity),
      stops = as.numeric(fade_dates - fading_band$start) /
        as.numeric(fading_band$end - fading_band$start),
      x1 = line_height / 2, y1 = 0.5,
      x2 = unit(1, "npc") - line_height / 2, y2 = 0.5,
      extend = "pad"
    )
  )
)

ping_dark_theme <- function(base_size = 18, base_family = "serif") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      plot.background = element_rect(fill = "#1b1b1d", colour = NA),
      panel.background = element_rect(fill = "#1b1b1d", colour = NA),
      panel.grid.major.x = element_line(colour = "#35353a", linewidth = 0.5),
      panel.grid.major.y = element_line(colour = "#313138", linewidth = 0.5),
      panel.grid.minor = element_blank(),
      axis.title = element_blank(),
      axis.text.y = element_text(colour = "grey92"),
      axis.text.x.bottom = ggtext::element_markdown(
        colour = "grey92",
        margin = margin(t = 4)
      ),
      axis.text.x.top = element_text(
        colour = "grey75",
        margin = margin(b = 10)
      ),
      axis.ticks = element_blank(),
      plot.title = element_text(colour = "white", face = "bold", size = rel(1.5)),
      plot.subtitle = element_text(colour = "grey90"),
      plot.caption = element_text(colour = "grey75", hjust = 1),
      legend.position = "top",
      legend.justification = "center",
      legend.background = element_rect(fill = "#1b1b1d", colour = NA),
      legend.key = element_rect(fill = "#1b1b1d", colour = NA),
      legend.text = element_text(colour = "grey90"),
      legend.title = element_blank(),
      legend.key.width = unit(1.1, "cm"),
      plot.margin = margin(16, 24, 42, 16)
    )
}

p <- ggplot(
  band,
  aes(
    x = start, xend = end,
    y = member, yend = member,
    colour = instrument
  )
) +
  geom_segment(
    data = band[member != fading_member],
    linewidth = member_linewidth,
    lineend = "round"
  ) +
  annotation_custom(
    fade_grob,
    xmin = as.numeric(fading_band$start), xmax = as.numeric(fading_band$end),
    ymin = as.numeric(fading_band$member) - 0.5,
    ymax = as.numeric(fading_band$member) + 0.5
  ) +
  scale_y_discrete(drop = FALSE) +
  labs(
    title = "Ping",
    subtitle = "Members & Albums",
    caption = "www.thepingpage.com"
  ) +
  scale_colour_manual(values = cols) +
  scale_x_date(
    breaks = album_breaks,
    labels = album_labels,
    sec.axis = sec_axis(
      ~ .,
      breaks = album_breaks,
      labels = format(album_breaks, "%Y")
    )
  ) +
  coord_cartesian(
    xlim = c(as.Date("1998-09-01"), current_end),
    clip = "off"
  ) +
  ping_dark_theme()

dir.create("images", showWarnings = FALSE)

ggsave(
  filename = "images/ping-members-albums.png",
  plot = p,
  device = grDevices::png,
  type = "cairo",
  width = 13,
  height = 6.2,
  dpi = 200,
  bg = "#1b1b1d"
)
