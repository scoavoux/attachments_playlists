# Colours of all the figures (2026-12-17). Rules:
# - one variable = one palette, the same in every figure; a colour is never reused for another variable;
# - muted mid-tones everywhere; no ggplot / brewer / viridis default palette;
# - colour only when it adds information or eases reading; otherwise greys (counts, single series, figures where the
#   axis or the panels already separate the groups).
# The six hues of context and family were chosen together: distinct from each other (OKLab distance >= 15), and
# distinct within each variable for colour-blind readers (>= 9 under simulated protanopia and deuteranopia).
# Use the vectors with scale_*_manual(values = ...): they are named by the labels shown in the figures.

# Context of play: organic / editorial / algorithmic
context_colours <- c("Organic" = "#1C6589", "Editorial" = "#D19853", "Algorithmic" = "#BA91D8",
                     "Algorithmic recommendation" = "#BA91D8", "All" = "grey15")

# Detailed source of play: the four organic sources are shades of the organic blue; editorial and algorithmic keep
# their context colour (labels of stream_source_labels)
source_colours <- c("Favourites (loved tracks)" = "#0B3550", "Own playlists" = "#1C6589",
                    "Library: album / artist pages, collection" = "#5B9BBD", "Search" = "#A3CBDF",
                    "Algorithmic" = "#BA91D8", "Editorial playlists" = "#D19853",
                    "Other / unknown" = "grey70", "All" = "grey15")

# Whose playlist: own playlists and editorial playlists as in source_colours, totals in grey (labels of
# played_sources and of plot_editorial_vs_users())
playlist_source_colours <- c("Own playlists" = "#1C6589", "Users" = "#1C6589", "Other users' playlists" = "#7FB2CC",
                             "Other playlist creators" = "#7FB2CC", "Other creators: users" = "#7FB2CC",
                             "Other creators: independent curators" = "#4F8FB0",
                             "Editorial playlists" = "#D19853", "Deezer editorial" = "#D19853",
                             "Deezer editorial (fans-weighted)" = "#EBD0AC",
                             "All played-from playlists" = "grey60", "All playlists" = "grey15")

# Family of playlist types
family_colours <- c("Music-centered" = "#43BBA7", "Context-centered" = "#7D6C22", "User-centered" = "#B76271")

# Playlist types: three shades of the colour of their family
category_colours <- c("Genre" = "#1F7F70", "Period" = "#43BBA7", "Artist" = "#A5DED4",
                      "Context" = "#4A3E0B", "Person" = "#7D6C22", "Event" = "#C4B67C",
                      "Mood" = "#8A3F4E", "Top" = "#B76271", "Moment" = "#DDAAB3")

# The two archive regimes (ternary plot): not used for any other variable
archive_colours <- c("One big playlist" = "#5A2A6E", "Distillation" = "#C9D13B")

# Liked or not: greys (two well-separated lines: no need for a hue)
liked_colours <- c("Liked at first play" = "grey15", "Never liked" = "grey60")

# Annotation strategies: the main one stands out, the others are greys
strategy_colours <- c("Main strategy" = "black", "First pipeline" = "grey45", "Robustness check" = "grey65")

# Counts and shares in heatmaps: greys, light = few
scale_fill_count <- function(...) scale_fill_gradient(low = "grey95", high = "grey25", ...)
# Signed values in heatmaps: slate (below 0) / white / brown (above 0)
scale_fill_signed <- function(...) scale_fill_gradient2(low = "#56616E", mid = "white", high = "#9C5A3C", midpoint = 0, ...)
