recode_playlists <- function(x, .what){
  if(.what == "large_cat"){
    res <- c(genre  = "Music-centered",
             period = "Music-centered",
             artist = "Music-centered",
             context = "Context-centered",
             person = "Context-centered",
             event = "Context-centered",
             mood = "User-centered",
             top = "User-centered",
             moment = "User-centered")[x]
    res <- factor(res, levels = c("Music-centered", "Context-centered", "User-centered"))
  } else if(.what == "category"){
    res <- factor(x, levels = c("genre", 
                                "period", 
                                "artist", 
                                "context", 
                                "person", 
                                "event", 
                                "mood", 
                                "top", 
                                "moment"),
                  labels =  c("Genre",
                              "Period",
                              "Artist",
                              "Context",
                              "Person",
                              "Event",
                              "Mood",
                              "Top",
                              "Moment"))
  }
  return(res)
}

plot_pl_annotations <- function(users_playlists){
  set_ggplot_options()
  #todo: ridges?
  d <- users_playlists %>% 
    select(hashed_id, starts_with("an_")) %>% 
    pivot_longer(-hashed_id) %>% 
    mutate(name = str_remove(name, "^an_"),
           cat = recode_playlists(name, .what = "large_cat"),
           name = recode_playlists(name, .what = "category")) %>% 
    group_by(hashed_id) %>% 
    mutate(f = value/sum(value)) %>% 
    group_by(name, cat) %>% 
    # m: every user counts the same; global: every label counts the same
    # (all users pooled, so users with many playlists weigh more)
    summarize(m = mean(f, na.rm=TRUE), 
              global = sum(value, na.rm=TRUE), .groups = "drop") %>% 
    mutate(global = global / sum(global)) %>% 
    # Same ordering as plot_type_prevalence(): families Music, User, Context;
    # within a family, largest bar on top (per-user share)
    mutate(cat = factor(cat, levels = c("Music-centered", "User-centered", "Context-centered"))) %>% 
    arrange(cat, m) %>% 
    mutate(name = fct_inorder(as.character(name))) %>% 
    pivot_longer(c(m, global), names_to = "panel", values_to = "share") %>% 
    mutate(panel = factor(panel, levels = c("m", "global"),
                          labels = c("Average per-user share", "Global share (all users pooled)")))
  gg <- d %>%  ggplot(aes(share, name, fill = cat)) +
     geom_col() +
     facet_grid(cat ~ panel, scales = "free_y", space = "free_y") +
     scale_x_continuous(labels = scales::percent) +
     labs(x = "Share of labels", y="") +
     scale_fill_manual(values = family_colours) +
     theme(legend.position = "none")
  
  filename <- str_glue(out_path("chk_types_per_user_uncorrected.png"))
  ggsave(filename, gg, width = 9, height = 6)
  return(filename)
}

plot_pl_annotations_bysocdem <- function(users_playlists){
  set_ggplot_options()
  d <- users_playlists %>% 
    select(hashed_id, gender, degree, age_cat, isei_quartile, starts_with("an_")) %>% 
    pivot_longer(starts_with("an_"), names_to = "category", values_to = "count") %>% 
    group_by(hashed_id) %>% 
    mutate(f = count / sum(count)) %>% 
    select(-count) %>% 
    pivot_longer(gender:isei_quartile, names_to = "socdem", values_to = "socdem_value") %>% 
    filter(!is.na(socdem_value)) %>% 
    mutate(category = str_remove(category, "^an_"),
           large_cat = recode_playlists(category, .what = "large_cat"),
           category = recode_playlists(category, .what = "category"),
           socdem = factor(socdem, 
                           levels = c("age_cat", "degree", "gender", "isei_quartile"),
                           labels = c("Age class", "Education", "Gender", "ISEI"))) %>% 
    group_by(socdem, socdem_value, large_cat, category) %>% 
    summarize(m = mean(f, na.rm=TRUE))

  gg <- d %>% 
    ggplot(aes(m, socdem_value, fill = category)) +
      geom_col() +
      facet_grid(socdem~large_cat, scale = "free_y", space = "free_y") +
      labs(x = "Average per-user share of labels", y = "", fill = "") +
      scale_fill_manual(values = category_colours)

  filename <- str_glue(out_path("playlist_annotations_by_socdem.png"))
  ggsave(filename, gg)
  return(filename)
  
}


plot_typeplaylists_poisson <- function(users_playlists, family = c("poisson", "negbin")){
  library(modelsummary)
  family <- match.arg(family)
  mod <- list()
  categories <- names(users_playlists)[str_detect(names(users_playlists), "^an_")]
  for(x in categories){
    mod[[x]] <- fit_count_model(x, users_playlists, family)
  }
  names(mod) <- names(mod) %>% 
    str_remove("an_") %>% 
    recode_playlists(.what = "category") %>% 
    as.character()
  # one panel per coefficient, types on the axis: no need for nine colours
  gg <- modelplot(mod, coef_omit = "(Intercept)", coef_map = coef_labels, facet = TRUE) +
    theme(strip.text.y = element_text(angle = 0, hjust = 0))
  suffix <- c(poisson = "poisson", negbin = "negbin")[family]
  filename <- str_glue(out_path("type_playlist_{suffix}_reg.png"))
  ggsave(filename, gg, width = 8, height = 11)
  return(filename)
}