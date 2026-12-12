## Decisions on the hand codes (Samuel, 2026-12-03; notes/annotation_plan.md §4g), as rules applied to every title.
## Single-title fixes (plain errors) come as a table `corrections` (title_norm, category, value, reason): the hand-written
## ones (input corrections_manual.csv) followed by the tracklist ones (tracklist_corrections() in R/annotation_gold.R).
## Used by build_annotation_dev_set() (R/annotation_gold.R).
## Expects title_norm and the 9 categories (0/1/NA); NA (not coded) is never changed.

month_rx <- paste0("(janv?(ier)?|january|f[ée]v(r(ier)?)?|february|mars|march|avr(il)?|april|mai|may|juin|june|juil(let)?|july|",
                   "ao[uû]t|august|sept(embre|ember)?|oct(obre|ober)?|nov(embre|ember)?|d[ée]c(embre|ember)?)")
d_rx <- "(0?[1-9]|[12][0-9]|3[01])"; m_rx <- "(0?[1-9]|1[0-2])"; dd <- "(0[1-9]|[12][0-9]|3[01])"; mm <- "(0[1-9]|1[0-2])"
# a full date (day + month), not a month or a year (2026-12-05: "06-juin" too, and "fête" no longer reads as "été"); "top 23 jan" is January 2023
exact_date_rx <- paste0("(?<![0-9/._-])(", d_rx, "[/._-]", m_rx, "[/._-](19|20)?[0-9]{2}|(19|20)[0-9]{2}[/._-]", mm, "[/._-]", dd,
                        "|20[0-9]{2}", mm, dd, "|", dd, mm, "20[0-9]{2}|(?<!top )(?<! a )", d_rx, "(er)?[ -]+", month_rx, "\\b)(?![0-9])")
period_word_rx <- "du moment|\\b[ée]t[ée]\\b|summer|hiver|winter|printemps|spring|automne|semaine|mois"

apply_decisions <- function(d, corrections){
  set1 <- function(x, cond, v) if_else(!is.na(x) & cond, as.integer(v), x)
  t <- d$title_norm
  # 12. plain errors, applied first (so that the artist / person guards of the rules see them; 2026-12-12) and
  #     again at the end (the most recent decision wins)
  fix <- function(d){ k <- corrections
    for(i in seq_len(nrow(k))) d[[k$category[i]]] <- set1(d[[k$category[i]]], t == k$title_norm[i], k$value[i])
    d }
  d <- fix(d)
  # 1. exact dates are events (one-off), not moments (a whole period)
  date <- str_detect(t, exact_date_rx) & !str_detect(t, "les plus populaires"); rest <- str_remove_all(t, exact_date_rx)
  only_date <- date & !str_detect(rest, "[\\p{L}\\p{N}]")
  from_date <- only_date | (date & d$moment %in% 1 & !str_detect(rest, period_word_rx))
  d$event <- set1(d$event, from_date, 1); d$moment <- set1(d$moment, from_date, 0)
  # 2. blind tests are a context; an event only if an occasion is named
  blind <- str_detect(t, "blind ?test")
  d$context <- set1(d$context, blind, 1)
  d$event <- set1(d$event, blind & !date & !str_detect(t, "anniv|mariage|no[eë]l|cse|soir[ée]e|f[eê]te|[0-9]+ ans"), 0)
  # 3. children as an audience: genre, not person (unless specific children are named)
  bare <- str_remove_all(t, "musi(que|c)s?|chansons?|songs?|playlist|pour|for|les?|des?|mes|my|\\b4\\b|[^\\p{L}]")
  kids <- str_detect(bare, "^(enfants?|kids?z?|comptines?)+$")
  d$genre <- set1(d$genre, kids, 1); d$person <- set1(d$person, kids, 0)
  # 4. love songs are a mood, not a genre
  love <- str_detect(str_remove_all(t, "[^\\p{L}]"), "^(les|mes|my)?(chansons?|musiques?|songs?|playlist)?(d|de)?(amour|love)(songs?)?$")
  d$mood <- set1(d$mood, love, 1); d$genre <- set1(d$genre, love, 0)
  # 5. emojis carry meaning: peach and aubergine (sex), biceps and weights (gym) are contexts. Weather and faces that
  #    state a feeling (sunflower, clouds) are moods, coded by hand (mood is being recoded for round 1).
  ctx_emoji <- !str_detect(t, "[\\p{L}\\p{N}]") & str_detect(t, "[\U0001F351\U0001F346\U0001F4AA\U0001F3CB]")
  d$context <- set1(d$context, ctx_emoji, 1)
  weather <- !str_detect(t, "[\\p{L}\\p{N}]") & str_detect(t, "[\u2601\U0001F325-\U0001F32B\U0001F33B]")
  d$mood <- set1(d$mood, weather, 1)
  # 6. (2026-12-04) a full date anywhere in the title is an event
  d$event <- set1(d$event, date, 1)
  # 7. occasion + year: event only, not a moment (unless a season or month is named)
  year <- str_detect(t, "(19|20)[0-9]{2}|(?<![0-9])2k[0-9]{2}\\b");   # (2026-12-12) "corse2k22" too
  season <- str_detect(t, paste0(period_word_rx, "|\\b", month_rx, "\\b"))
  occasion <- str_detect(t, "no[e\u00eb]l|christmas|nouvel an|new year|r[\u00e9e]veillon|(saint|st)[- ]?sylvestre|anniv|birthday|mariage|wedding|halloween|p[a\u00e2]ques|valentin|festival|hellfest|concert|bapt[e\u00ea]me|vacances|super ?bowl|coupe du monde|world cup|jeux olympiques|olympics|eurovision|\\bpride\\b|f[\u00eae]te de la musique")   # (2026-12-09) sports events, pride; (2026-12-12) fête de la musique
  d$moment <- set1(d$moment, occasion & year & !season & d$event %in% 1, 0)
  # 8. place + year: a trip, so an event; a place alone: nothing, unless the codes say it is the music's origin (genre)
  place <- "(martinique|guadeloupe|gwada|r[\u00e9e]union|corse|gerardmer|bayonne|biarritz|st\\.? martin|saint martin|pau|nice|paris|marseille|lyon|rome|ibiza|barcelone|madrid|lisbonne|porto|londres|london|berlin|amsterdam|new york|bali|tha[i\u00ef]lande|japon|gr[e\u00e8]ce|italie|espagne|portugal|maroc|croatie|vend[\u00e9e]e|bretagne)"
  bare_t <- str_squish(str_remove_all(t, "[^\\p{L}\\p{N} .]"))
  trip <- str_detect(bare_t, paste0("^", place, " ?((19|20)[0-9]{2}|2k[0-9]{2})( ?[0-9]{2})?$"))
  alone <- str_detect(bare_t, paste0("^", place, "$"))
  d$event <- set1(d$event, trip, 1); d$moment <- set1(d$moment, trip, 0)
  d$event <- set1(d$event, alone, 0); d$context <- set1(d$context, alone, 0)
  # 9. relaxing words alone are a mood, not a context
  t_letters <- str_squish(str_remove_all(t, "[^\\p{L} ]"))
  relaxing <- str_detect(t_letters, "^((d[\u00e9e]tente|relax|relaxation|relaxe|chill|out|ambiance|calme|zen|lounge|tranquille) ?)+$") & t_letters != "out"   # (2026-12-12) "out !", "out 2023" too
  d$mood <- set1(d$mood, relaxing, 1); d$context <- set1(d$context, relaxing, 0)
  # 10. old music is a period, not a moment
  oldies <- str_detect(t, "(ancien(ne)?s?|vieil+es?|vielles?|vieux|old) (musi(que|c)s?|sons?|chansons?|songs?|rap|rock|pop)|oldies|old ?school|vintage|\\br[\u00e9e]tro\\b|[a\u00e0] l.ancienne|musiques? anciennes?")
  d$period <- set1(d$period, oldies, 1); d$moment <- set1(d$moment, oldies & !year & !date, 0)
  # 11. two first names are a person, not a wedding
  pair <- str_detect(t, "^\\p{L}+ (et|&|and) \\p{L}+$") & d$person %in% 1
  d$event <- set1(d$event, pair, 0)
  # --- Samuel's answers of 2026-12-04 (notes/night_report.md, questions 1 to 6) ---
  # 13. a party or meal that is named (a person), dated or tied to an occasion is an event, never a context; "soir\u00e9e" or "ap\u00e9ro" alone is a context.
  #     Described parties ("soir\u00e9e \u00e9lectro") keep their codes.
  party <- str_detect(t, "\\b(soir[\u00e9e]es?|boums?|f[\u00eae]tes?|party|parties|teuf|ap[\u00e9e]ros?|repas|bbq|barbecue|brunch|d[\u00e9e]jeuners?|d[\u00eei]ners?|dinners?)\\b")   # (2026-12-09) brunch, meals
  other_ctx <- str_detect(t, "blind ?test|karaok|sport|danse|dance|voiture|travail")
  named_party <- party & (d$person %in% 1 | d$event %in% 1 | date | str_detect(t, "(?<![0-9/.-])[0-9]{1,2}[/.-][0-9]{1,2}(?![0-9/.-])") | str_detect(t, "anniv|birthday|mariage|[0-9]+ ?(ans|yo)\\b"))
  d$event <- set1(d$event, named_party, 1); d$context <- set1(d$context, named_party & !other_ctx, 0)
  # (2026-12-12) a meal alone ("brunch", "dîner", "repas") is a context too
  bare_party <- str_detect(t, "^[^\\p{L}\\p{N}]*(soir[\u00e9e]es?|ap[\u00e9e]ros?|repas|bbq|barbecue|brunch|d[\u00e9e]jeuners?|d[\u00eei]ners?|dinners?)[^\\p{L}\\p{N}]*$")
  d$context <- set1(d$context, bare_party, 1); d$event <- set1(d$event, bare_party, 0)
  # 14. an age alone is a birthday: event
  d$event <- set1(d$event, str_detect(t, "^\\P{L}*[0-9]{1,2} ?(ans|yo)\\P{L}*$"), 1)
  # 16. holidays and trips are events, not contexts
  trip2 <- str_detect(t, "\\b(vacances?|voyages?|vac [0-9]{2,4})\\b")
  d$event <- set1(d$event, trip2, 1); d$context <- set1(d$context, trip2 & !other_ctx, 0)
  # 17. la rentr\u00e9e is a moment
  d$moment <- set1(d$moment, str_detect(t, "\\brentr[\u00e9e]e\\b"), 1)
  # 19. the author alone ("moi", "me") is a person
  d$person <- set1(d$person, str_detect(t, "^\\P{L}*(moi|me|me,? myself (and|&) i)\\P{L}*$") & !(d$artist %in% 1), 1)
  # 20. "classics" can be top, period or genre: not scored on these three
  classics <- str_detect(t, "^\\P{L}*(les |mes )?(classics|classiques)\\P{L}*$")
  for(k in c("top", "period", "genre")) d[[k]][classics] <- NA_integer_
  # --- Samuel's answers of 2026-12-05 ---
  # 21. dancing, and calls to dance, are a context (the music style "dance" is a genre, not concerned)
  dancing <- str_detect(t, "\\b(danse[rs]?|dansants?|dansantes?|dansons|bouge[rsz]?|bougeons|dance ?floor|danceflooor|shake|twerk)\\b|\\bon danse\\b|\\bça bouge\\b")
  d$context <- set1(d$context, dancing & !(d$artist %in% 1), 1)
  # 22. "ambiance" is a mood; the rest of the title keeps its own codes ("ambiance copains": mood and context)
  d$mood <- set1(d$mood, str_detect(t, "\\bambiances?\\b"), 1)   # (2026-12-09) even with an artist ("hotel costes musique d'ambiance")
  # 23. a car is a context, even alone
  car <- str_detect(t, "\\b(voitures?|autos?|automobiles?|bagnoles?|caisses?|carplay|road ?trips?|bmw|audi|mercedes|peugeot|renault|clio|twingo|tesla|porsche|type r)\\b|^\\P{L}*cars?\\P{L}*$") |
    (!str_detect(t, "[\\p{L}\\p{N}]") & str_detect(t, "[\U0001F697\U0001F3CE\U0001F699]"))
  d$context <- set1(d$context, car & !(d$artist %in% 1), 1)
  # --- Group A (2026-12-05): codes that contradicted rules already decided (notes/inconsistent_codes.md) ---
  # 24. a language, a country flag or an instrument is a genre
  lang <- "\\b(anglais(es?)?|english|englisch|espa[ñn]ol(es?)?|espagnol(es?)?|spanish|italien(ne)?s?|italian|allemand(es?)?|german|deutsch|portugais(es?)?|portuguese|brasil|br[ée]sil|arabes?|arabic|russes?|russian|japonais(es?)?|japanese|cor[ée]en(ne)?s?|korean|k-?pop|chinois(es?)?|turc|turques?|grec|grecques?|greek|fran[\u00e7c]ais(es?)?|french)\\b"   # (2026-12-12) feminine forms   # (2026-12-09) French too
  instr <- "\\b(violons?|violin|piano|guitares?|guitars?|ukul[ée]l[ée]|accord[ée]on|saxo(phone)?|batterie|drums?|fl[ûu]tes?|harpe|harp|cello|violoncelle|trompette|trumpet|acc?oustique|acc?oustic)\\b"
  d$genre <- set1(d$genre, str_detect(t, lang) | (str_detect(t, instr) & !str_detect(t, "guitar hero")) | str_detect(t, "[\U0001F1E6-\U0001F1FF]{2}") |
                      str_detect(t, "[\U0001F3B7-\U0001F3BB\U0001F941\U0001FA95\U0001FA97]"), 1)   # (2026-12-09) instrument emojis
  # 25. favourite words are top
  d$top <- set1(d$top, str_detect(t, "favorit[aoe]s?|\\bfavou?rites?\\b|\\bfavoris?\\b|\\bfavs?\\b|essen[ct]i[ae]ls?|\\bs[ée]l[ée]c(tion|ton|t)?s?\\b"), 1)
  # (2026-12-09) "banger(s)" is a top word
  d$top <- set1(d$top, str_detect(t, "\\bbangers?\\b") & !(d$artist %in% 1), 1)
  # (2026-12-09) "légende(s)", "legends" are top words (not in a named work: "League of Legends")
  d$top <- set1(d$top, str_detect(t, "l[ée]gend") & !str_detect(t, "league of legends") & !(d$artist %in% 1), 1)
  # 26. a heart or a face alone is a mood (a black or white heart alone is nothing); "cool" is a mood
  heart_face <- str_detect(t, "<3|[❤♥♡\U0001F493-\U0001F49F\U0001F9E1\U0001FA75-\U0001FA77\U0001F90E]|[\U0001F600-\U0001F64F\U0001F910-\U0001F92F\U0001F970-\U0001F97A\U0001F31A-\U0001F31E]")   # (2026-12-09) moon and sun faces
  d$mood <- set1(d$mood, heart_face & (!str_detect(t, "[\\p{L}\\p{N}]") | str_detect(t, "^\\P{L}*<3\\P{L}*$")), 1)
  d$mood <- set1(d$mood, str_detect(t, "\\bcool(?!\\p{L})") & !str_detect(t, "salut c.est cool") & !(d$artist %in% 1), 1)
  # 27. a year alone: up to 2006 a period, from 2007 a moment. Decades, and old music, are periods
  # (2026-12-12) no other digit: "1980 - 2010" is not the year 2010
  yr <- suppressWarnings(as.integer(str_match(t, "^[^\\p{L}\\p{N}]*(?:ann[ée]e )?((?:19|20)[0-9]{2})[^\\p{L}\\p{N}]*$")[, 2]))
  yr[date] <- NA_integer_   # (2026-12-07) a full date ("01/02/2019") is not a year alone
  d$period <- set1(d$period, !is.na(yr) & yr <= 2006, 1); d$moment <- set1(d$moment, !is.na(yr) & yr <= 2006, 0)
  d$moment <- set1(d$moment, !is.na(yr) & yr >= 2007, 1); d$period <- set1(d$period, !is.na(yr) & yr >= 2007, 0)
  decade <- str_detect(t, "(?<![0-9])(19|20)?[0-9]0 ?'? ?s\\b|ann[ée]es (19|20)?[0-9]0\\b|\\b(sixties|seventies|eighties|nineties)\\b")
  old <- str_detect(t, "\\b(old|oldies|ancienn?e?s?|vieux|vieilles?)\\b") & (d$genre %in% 1 | str_detect(t, "musi|chanson|song|\\bsons?\\b"))
  d$period <- set1(d$period, decade | old, 1)
  # 18. (moved after rules 24 and 27 on 2026-12-12, so that their genre and period codes count) hits or tubes with a year, a decade or a genre are not top (unless another word says so)
  #     (2026-12-09) a season or month ("hits de l'été") does not count, nor a period coded for "classiques" alone
  dec_word <- str_detect(t, "(?<![0-9])(19|20)?[0-9]0 ?'? ?s\\b|ann[ée]es (19|20)?[0-9]0\\b|\\b(sixties|seventies|eighties|nineties)\\b|(?<![0-9])[0-9]0(?![0-9])")
  hits <- str_detect(t, "\\b(hits?|tubes?)\\b") & (d$genre %in% 1 | (d$period %in% 1 & (!str_detect(t, "classi") | dec_word)) |
                                                    (d$moment %in% 1 & !season) | year)
  d$top <- set1(d$top, hits & !str_detect(t, "\\btop\\b|best|meilleur|favori|pr[\u00e9e]f|essenti|coup de c"), 0)
  # 28. children as an audience, anywhere in the title, are a genre
  d$genre <- set1(d$genre, (str_detect(t, "\\b(enfants?|kids?|kidz|comptines?)\\b") |
                          # (2026-12-09) bébé as an audience, not a nickname or an artist ("ELINOR BÉBÉ", "Bebe Rexha", "bebe" alone)
                          (str_detect(t, "\\bb[\u00e9e]b[\u00e9e]s?\\b") & !str_detect(t, "^\\P{L}*b[\u00e9e]b[\u00e9e]s?\\P{L}*$") & !(d$person %in% 1) & !(d$artist %in% 1))) &
                         !str_detect(t, "kid cudi|stray kids|kids see ghosts"), 1)
  # 29. the author ("moi", "me") inside a title is a person
  d$person <- set1(d$person, (str_detect(t, "\\bmoi\\b") | str_detect(t, "\\b(me|myself)\\P{L}*$")) & !(d$artist %in% 1), 1)
  # --- Group B (Samuel, 2026-12-05) ---
  # 30. style words with no musical sense are a mood; "musique de boîte" is a genre and a context
  d$mood <- set1(d$mood, str_detect(t, "\\b(funky|groov(e|y)?|lounge|lounging|doux|douces?|douceur)\\b") & !(d$artist %in% 1), 1)
  # 37. (2026-12-09) a weather word used for its feeling is a mood, like the weather emojis (rule 5): rainy, sunny,
  #     sunshine, pluvieux, grisaille, ensoleillé. Literal or named uses ("soleil apéro", "blanche neige") are not listed.
  d$mood <- set1(d$mood, str_detect(t, "\\b(rainy|sunny|sunshine|pluvieu(x|se|ses)|grisailles?|ensoleill[ée]e?s?)\\b") & !(d$artist %in% 1), 1)
  boite <- str_detect(t, "musiques? de bo[iî]te|bo[iî]te de nuit")
  d$genre <- set1(d$genre, boite, 1); d$context <- set1(d$context, boite, 1)
  # 31. a party, aperitif or meal with any other word ("repas chocolat", "apéro kizouba") is a one-off: event, not context,
  #     unless the word only describes the music or the mood ("soirée électro" stays context and genre)
  party2 <- party | str_detect(t, "\\b(boom|bamboche|fiesta|sauterie)\\b")
  #     A party word with only filler words ("musique soirée", "début de soirée", "BOUM", "teuf teuf") or a call to party
  #     ("let's party") is still a bare party: context. So is a party described by top words or a year range ("soirée 2000 - 2019").
  pw <- "soir[ée]es?|boums?|booms?|f[êe]tes?|party|parties|teuf|ap[ée]ros?|bbq|barbecue|fiesta|repas|brunch|d[ée]jeuners?|d[îi]ners?|dinners?"   # (2026-12-12) meals
  filler <- "\\b(musi(que|c)s?|chansons?|songs?|sons?|playlist|new|nouvelles?|ma|mes|my|la|le|les|de|du|des|d|pour|for|en|un|une|d[ée]but|fin|grosses?|gros|petites?|bonnes?|r[ée]ussies?|bangers?|vieux|vieilles?|old)\\b"
  t_fill <- str_squish(str_replace_all(str_replace_all(t, filler, " "), "[^\\p{L}\\p{N}]+", " "))
  fdlm <- str_detect(t, "f[êe]te de la musique")   # (2026-12-12) an occasion (event), not a bare party
  bare_party2 <- (str_detect(t_fill, paste0("^((", pw, ") ?)+$")) | (str_detect(t, "let.?s party|on fait la f[êe]te") & !named_party)) & !fdlm
  d$context <- set1(d$context, bare_party2, 1); d$event <- set1(d$event, bare_party2 & !(d$person %in% 1), 0)
  described <- d$top %in% 1 | d$period %in% 1 | str_detect(t, "(19|20)[0-9]{2} ?- ?(19|20)[0-9]{2}|[ée]lectri|electro")
  party_any <- party2 & !bare_party & !bare_party2 & !described & !(d$genre %in% 1) & !(d$mood %in% 1) & !other_ctx
  d$event <- set1(d$event, party_any, 1); d$context <- set1(d$context, party_any, 0)
  d$event <- set1(d$event, fdlm, 1)
  # 32. (2026-12-07: "trip hop" is no trip; Saint-Sylvestre is an occasion, rule 7) a trip or stay with a year is an event
  #     and a moment (for holidays this overrides rule 7: the later rule wins)
  stay <- str_detect(t, "\\b(vacances?|voyages?|vac|croisi[èe]res?|cruise|stage|s[ée]jour|trip(?! ?-?hop)|club ?med|colo)\\b")
  trip_year <- year & (trip | stay)   # (2026-12-09) no longer any event + year: festivals, concerts, dates are not trips
  d$moment <- set1(d$moment, trip_year, 1); d$event <- set1(d$event, trip_year & (trip | stay), 1)
  # 33. month/year in figures ("04/22") is a moment, not an event, even next to an activity
  my <- str_detect(t, "(?<![0-9/.-])(0?[1-9]|1[0-2])[/.-](20[0-9]{2}|1[3-9]|[2-9][0-9])(?![0-9/.-])") & !date & !party2   # (2026-12-12) 04/2010 too
  d$moment <- set1(d$moment, my, 1); d$event <- set1(d$event, my & !occasion, 0)
  # 34. the year of a named concert, live or album is not a period ("Olympia 1973")
  d$period <- set1(d$period, d$artist %in% 1 & str_detect(t, "(19|20)[0-9]{2}") & !decade & !old, 0)
  # 35. Christmas is always an event and a context
  xmas <- str_detect(t, "\\bno[eë]ls?\\b|chri?stma+s|xmas")   # not "Noelia"
  d$event <- set1(d$event, xmas, 1); d$context <- set1(d$context, xmas, 1)
  # 36. "my music" is top; listening queues ("à réécouter", the former buffer category) are not
  d$top <- set1(d$top, str_detect(t, "^\\P{L}*((tout|toute|tous|toutes) )?(my|ma|mes|mon) (music|musique|musiques|sons|songs|sound)\\P{L}*$"), 1)
  d$top <- set1(d$top, str_detect(t, "r[ée]-? ?[ée]cout|\\b[aà] [ée]couter|to listen|listen later"), 0)
  # (2026-12-09) TV shows are not artists ("The Voice", "N'oubliez pas les paroles"); religious recitation is a context
  d$artist <- set1(d$artist, str_detect(t, "\\bth[eé] voice\\b|oubliez pas les paroles|\\bnoplp\\b"), 0)
  d$context <- set1(d$context, str_detect(t, "\\b(coran|quran|sourates?|surahs?)\\b"), 1)
  # 12. plain errors, again (see the top)
  d <- fix(d)
  # 15. a sport is a context (after the corrections: the most recent decision wins)
  sport <- str_detect(t, "^[^\\p{L}]*(sports?|boxe|boxing|foot(ball)?|basket(ball)?|hand(ball)?|tennis|rugby|yoga|pilates|fitness|muscu(lation)?|gym|running|run|footing|jogging|tabata|crossfit|cardio|v[\u00e9e]lo|natation|escalade|match)[^\\p{L}]*$") |
    (!str_detect(t, "[\\p{L}\\p{N}]") & str_detect(t, "[\U0001F94A\U0001F3C3\U0001F6B4\u26BD\U0001F3C0]"))
  d$context <- set1(d$context, sport & !(d$artist %in% 1), 1)
  d
}

## Samuel's recode of round 1 on top and mood (recode_codes.csv; blank = "?" or not coded). Titles he did not recode keep their old
## top code and their old mood zeros: in the random audit of 200, no title went from 0 to 1 and 5 of 8 old moods went to 0, so old
## mood positives are dropped (NA). Titles also in the gold take the gold's code.
merge_recode <- function(d, recode){
  k <- recode |> distinct(title_norm, .keep_all = TRUE) |> rename(r_top = top, r_mood = mood) |> mutate(recoded = TRUE)
  in_gold <- d$title_norm[d$wave == "gold_all9"]
  d |> left_join(k, by = "title_norm") |>
    mutate(r1 = source == "round1", recoded = coalesce(recoded, FALSE), drop = r1 & title_norm %in% in_gold,
           top  = case_when(!r1 ~ top,  drop ~ NA_integer_, recoded ~ r_top,  TRUE ~ top),
           mood = case_when(!r1 ~ mood, drop ~ NA_integer_, recoded ~ r_mood, mood == 1 ~ NA_integer_, TRUE ~ mood)) |>
    select(-r_top, -r_mood, -recoded, -r1, -drop)
}

## Codes that contradict the explicit-word rules ("chill out" = 0 but "chill" = 1): left out of the scoring (NA); the list
## (contested_codes()) is for Samuel. Artists and people whose name holds such a word are not concerned.
contested_masks <- function(d){
  t <- d$title_norm; named <- d$artist %in% 1 | d$person %in% 1
  list(mood = d$mood %in% 0 & !named & str_detect(t, "chill|\\bcool\\b|\\bcoule\\b|calme|d[\u00e9e]tente|relax|tranquil|\\bmotiv|\\bsad\\b|triste|d[\u00e9e]prim|bonne humeur|\\blove\\b|amour|ambiance|lounge"),
       top  = d$top %in% 0 & !named & str_detect(t, "\\bfavo(ris?|rites?)?\\b|meilleure?s?|\\btop\\b(?! gun)|\\bpr[\u00e9e]fs?\\b"))
}
contested_codes <- function(d){
  m <- contested_masks(d)
  bind_rows(d[m$mood, c("title", "title_norm")] |> mutate(category = "mood"), d[m$top, c("title", "title_norm")] |> mutate(category = "top")) |>
    distinct() |> mutate(code_now = 0L, your_code = NA)
}
set_contested <- function(d){
  m <- contested_masks(d)
  d$mood[m$mood] <- NA_integer_; d$top[m$top] <- NA_integer_
  d
}
