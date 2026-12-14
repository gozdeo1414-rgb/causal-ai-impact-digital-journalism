# Windows yerleşik curl aracıyla Wikimedia Resmi API'sinden sıfır hatayla veri çekme
sunucu <- paste0("https://wikimedia", ".org/api/rest_v1/metrics/pageviews/per-article/en.wikipedia/all-access/user/")

sayfalar <- list(
  "Python_(programming_language)" = "AI_Substitutable",
  "JavaScript"                    = "AI_Substitutable",
  "Photosynthesis"                = "AI_Substitutable",
  "World_War_II"                  = "AI_Substitutable",
  "Inflation"                     = "AI_Substitutable",
  "Premier_League"                = "Live_News_Culture",
  "UEFA_Champions_League"         = "Live_News_Culture",
  "BBC_News"                      = "Live_News_Culture",
  "Taylor_Swift"                  = "Live_News_Culture",
  "Weather"                       = "Live_News_Culture"
)

veri_listesi <- lapply(names(sayfalar), function(sayfa) {
  Sys.sleep(0.5)
  tam_url <- paste0(sunucu, sayfa, "/monthly/2020010100/2025113000")
  
  # Windows curl ile resmi User-Agent göndererek JSON yanıtını al
  ham_json <- paste(system2("curl", args = c("-s", "-A", "AcademicDataJournalismResearch/1.0 (https://github.com)", tam_url), stdout = TRUE), collapse = "")
  
  tarihler <- regmatches(ham_json, gregexpr('"timestamp":"[0-9]+"', ham_json))[[1]]
  tarihler <- gsub('"timestamp":"|"', "", tarihler)
  tarihler <- as.Date(paste0(substr(tarihler, 1, 4), "-", substr(tarihler, 5, 6), "-01"))
  
  goruntulenme <- regmatches(ham_json, gregexpr('"views":[0-9]+', ham_json))[[1]]
  goruntulenme <- as.numeric(gsub('"views":', "", goruntulenme))
  
  print(paste("Indirildi:", sayfa, "-", length(goruntulenme), "ay"))
  
  data.frame(
    sayfa = sayfa,
    grup = sayfalar[[sayfa]],
    tarih = tarihler,
    goruntulenme = goruntulenme,
    stringsAsFactors = FALSE
  )
})

panel_df <- do.call(rbind, veri_listesi)
write.csv(panel_df, "data/processed/wikimedia_ai_panel.csv", row.names = FALSE)

print(dim(panel_df))
print(table(panel_df$sayfa))
 