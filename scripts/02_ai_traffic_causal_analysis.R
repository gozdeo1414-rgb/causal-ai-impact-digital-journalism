# İngilizce tarih formatı
Sys.setlocale("LC_TIME", "C")

df <- read.csv("data/processed/wikimedia_ai_panel.csv", stringsAsFactors = FALSE)
df$tarih <- as.Date(df$tarih)
df$log_views <- log(df$goruntulenme)

# Şok Tarihi: ChatGPT Lansmanı (Kasım 2022 sonu -> Aralık 2022 itibarıyla tam etki)
sok_tarihi <- as.Date("2022-12-01")

df$ai_etkilenen <- ifelse(df$grup == "AI_Substitutable", 1, 0)
df$ai_sonrasi <- ifelse(df$tarih >= sok_tarihi, 1, 0)
df$did_etkisi <- df$ai_etkilenen * df$ai_sonrasi

# 1. İKİ YÖNLÜ SABİT ETKİLİ LOG-DiD REGRESYONU
did_model <- lm(log_views ~ did_etkisi + factor(sayfa) + factor(tarih), data = df)
katsayi <- summary(did_model)$coefficients["did_etkisi", ]
yuzde_etki <- (exp(katsayi["Estimate"]) - 1) * 100

print("--- LOG-DiD NEDENSEL ETKİ SONUCU (ChatGPT Sonrası Trafik Değişimi) ---")
print(katsayi)
print(paste("Yuzdesel Net Trafik Etkisi (%):", round(yuzde_etki, 2)))

# 2. PLASEBO TESTİ (Sahte AI Lansman Tarihi: Haziran 2021 - Sadece ChatGPT öncesi dönem)
df_plasebo <- subset(df, tarih < sok_tarihi)
df_plasebo$sahte_sonrasi <- ifelse(df_plasebo$tarih >= as.Date("2021-06-01"), 1, 0)
df_plasebo$plasebo_did <- df_plasebo$ai_etkilenen * df_plasebo$sahte_sonrasi

plasebo_model <- lm(log_views ~ plasebo_did + factor(sayfa) + factor(tarih), data = df_plasebo)
print("--- PLASEBO TESTİ SONUCU (Haziran 2021 Sahte Tarih) ---")
print(summary(plasebo_model)$coefficients["plasebo_did", ])

# 3. ENDESKLENMİŞ TRAFİK KARŞILAŞTIRMASI (2022 Ortalaması = 100 Bazlı)
baz_ort <- aggregate(goruntulenme ~ sayfa, data = subset(df, tarih >= as.Date("2022-01-01") & tarih <= as.Date("2022-11-01")), FUN = mean)
colnames(baz_ort)[2] <- "baz_2022"
df <- merge(df, baz_ort, by = "sayfa")
df$endeks <- (df$goruntulenme / df$baz_2022) * 100

grup_trend <- aggregate(endeks ~ tarih + grup, data = df, FUN = mean)
ai_grup <- subset(grup_trend, grup == "AI_Substitutable")
canli_grup <- subset(grup_trend, grup == "Live_News_Culture")

# --- GRAFİK 1: ANA TRAFİK AYRIŞMASI (2020–2025) ---
png("visuals/01_ai_wikipedia_traffic_main.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

plot(ai_grup$tarih, ai_grup$endeks, type = "n", ylim = c(40, 175), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(40, 160, by = 20), col = "#E6DFD9", lwd = 1)
abline(h = 100, col = "#8C827A", lty = 2, lwd = 1)
rect(sok_tarihi, 40, max(ai_grup$tarih), 175, col = rgb(0.85, 0.2, 0.2, 0.05), border = NA)

lines(canli_grup$tarih, canli_grup$endeks, col = "#4A6FE3", lwd = 2.8, lty = 2)
lines(ai_grup$tarih, ai_grup$endeks, col = "#D33F49", lwd = 3.5, lty = 1)

axis.Date(1, at = seq(min(ai_grup$tarih), max(ai_grup$tarih), by = "6 months"), format = "%b %Y", col = "#8C827A", col.axis = "#333333", cex.axis = 0.9)
axis(2, at = seq(40, 160, by = 20), las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Normalized Pageviews Index (Pre-ChatGPT 2022 Avg = 100)", side = 2, line = 3, col = "#333333", cex = 0.9)

abline(v = sok_tarihi, col = "#B22222", lty = 3, lwd = 2)
text(sok_tarihi, 162, labels = "  ChatGPT Launched\n  (Nov 30, 2022)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

mtext("Generative AI Eroded Traffic to Reference Knowledge Pages, Not Live News", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Monthly English Wikipedia pageviews: AI-substitutable topics vs. live news & culture (2020–2025)", side = 3, line = 2.1, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Wikimedia REST API (710 article-months) | Two-Way Fixed Effects Log-DiD specification.", side = 1, line = 3.6, adj = 0, cex = 0.78, col = "#666666")

legend("bottomleft", legend = c("AI-Substitutable Knowledge (Python, JS, Inflation, etc.)", "Live News & Culture (BBC News, Premier League, Weather, etc.)"),
       col = c("#D33F49", "#4A6FE3"), lty = c(1, 2), lwd = c(3.5, 2.8), bty = "n", cex = 0.9)
dev.off()

# --- GRAFİK 2: OLAY ÇALIŞMASI (EVENT STUDY - Çeyreklik / 3 Aylık Dinamik Etki) ---
df$ceyrek_farki <- floor(as.numeric(difftime(df$tarih, sok_tarihi, units = "days")) / 91.25)
df$ceyrek_faktor <- relevel(factor(df$ceyrek_farki), ref = "-1")

es_model <- lm(log_views ~ ai_etkilenen:ceyrek_faktor + factor(sayfa) + factor(tarih), data = df)
katsayilar <- summary(es_model)$coefficients
es_satirlar <- katsayilar[grep("ai_etkilenen:ceyrek_faktor", rownames(katsayilar)), ]

ceyrekler <- as.numeric(gsub("ai_etkilenen:ceyrek_faktor", "", rownames(es_satirlar)))
sirali <- order(ceyrekler)
ceyrekler <- ceyrekler[sirali]
tahmin <- es_satirlar[sirali, "Estimate"]
hata <- es_satirlar[sirali, "Std. Error"]

png("visuals/02_ai_event_study_quarters.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 4.5, 5.5, 2.5), family = "sans")

y_min <- min(tahmin - 2*hata) - 0.1
y_max <- max(tahmin + 2*hata) + 0.15

plot(ceyrekler, tahmin, type = "n", ylim = c(y_min, y_max), axes = FALSE, xlab = "", ylab = "")
abline(h = seq(-0.8, 0.6, by = 0.2), col = "#E6DFD9", lwd = 1)
abline(h = 0, col = "#333333", lwd = 1.2)

arrows(ceyrekler, tahmin - 1.96*hata, ceyrekler, tahmin + 1.96*hata, length = 0.04, angle = 90, code = 3, col = "#2A9D8F", lwd = 1.8)
lines(ceyrekler, tahmin, col = "#264653", lwd = 2.5)
points(ceyrekler, tahmin, pch = 19, col = "#264653", cex = 1.1)

abline(v = -0.5, col = "#B22222", lty = 3, lwd = 2)
text(-0.3, y_max - 0.08, labels = "Post-ChatGPT Era (Q0+)", adj = 0, col = "#B22222", font = 2, cex = 0.9)

axis(1, at = seq(min(ceyrekler), max(ceyrekler), by = 2), col = "#8C827A", col.axis = "#333333", cex.axis = 0.95)
axis(2, las = 1, col = NA, col.axis = "#333333", cex.axis = 0.95)
mtext("Quarters Relative to ChatGPT Release (Ref = Q-1 / Autumn 2022)", side = 1, line = 2.7, col = "#333333", cex = 0.95)
mtext("Log Pageview Difference (Approx. % Change)", side = 2, line = 3, col = "#333333", cex = 0.95)

mtext("Event Study: Gradual Structural Erosion in Reference Knowledge Traffic", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.2, col = "#1A1A1A")
mtext("Quarterly Log-DiD coefficients with 95% confidence intervals (2020–2025)", side = 3, line = 2.1, adj = 0, cex = 0.95, col = "#555555")
mtext("Source: Author's Event Study model using Wikimedia REST API monthly pageviews.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

# --- GRAFİK 3: SAYFA BAZLI DEĞİŞİM KARŞILAŞTIRMASI (2022 ÖNCESİ VS 2024-2025) ---
oncesi_ort <- aggregate(goruntulenme ~ sayfa + grup, data = subset(df, tarih < sok_tarihi), FUN = mean)
sonrasi_ort <- aggregate(goruntulenme ~ sayfa, data = subset(df, tarih >= as.Date("2024-01-01")), FUN = mean)
karsilastirma <- merge(oncesi_ort, sonrasi_ort, by = "sayfa", suffixes = c("_oncesi", "_sonrasi"))
karsilastirma$yuzde_degisim <- ((karsilastirma$goruntulenme_sonrasi - karsilastirma$goruntulenme_oncesi) / karsilastirma$goruntulenme_oncesi) * 100
karsilastirma <- karsilastirma[order(karsilastirma$yuzde_degisim), ]
karsilastirma$temiz_ad <- gsub("_", " ", karsilastirma$sayfa)

png("visuals/03_article_level_traffic_shift.png", width = 1350, height = 750, res = 150)
par(bg = "#FFF9F5", mar = c(5.2, 11.5, 5.5, 2.5), family = "sans")

bar_renk <- ifelse(karsilastirma$grup == "AI_Substitutable", "#D33F49", "#4A6FE3")
bp <- barplot(karsilastirma$yuzde_degisim, names.arg = karsilastirma$temiz_ad, horiz = TRUE, las = 1,
              col = bar_renk, border = NA, xlim = c(-65, 85), axes = FALSE, cex.names = 0.88)

abline(v = seq(-60, 80, by = 20), col = "#E6DFD9", lwd = 1)
abline(v = 0, col = "#333333", lwd = 1.2)
axis(1, at = seq(-60, 80, by = 20), col = "#8C827A", cex.axis = 0.9)
mtext("Change in Average Monthly Pageviews: 2024–2025 vs. Pre-ChatGPT Era (%)", side = 1, line = 2.8, col = "#333333", cex = 0.92)

etiket_x <- ifelse(karsilastirma$yuzde_degisim >= 0, karsilastirma$yuzde_degisim + 2, karsilastirma$yuzde_degisim - 2)
etiket_adj <- ifelse(karsilastirma$yuzde_degisim >= 0, 0, 1)
text(etiket_x, bp, labels = paste0(round(karsilastirma$yuzde_degisim, 1), "%"), adj = etiket_adj, cex = 0.8, font = 2, col = "#333333")

mtext("Coding & Reference Articles Lost Traffic While Live News & Culture Grew", side = 3, line = 3.5, adj = 0, font = 2, cex = 1.22, col = "#1A1A1A")
mtext("Percentage change in monthly views (Red: AI-substitutable topics | Blue: Live news & culture)", side = 3, line = 2.1, adj = 0, cex = 0.93, col = "#555555")
mtext("Source: Wikimedia REST API (2020–2025) | Comparing 2024–2025 average against pre-November 2022 baseline.", side = 1, line = 3.9, adj = 0, cex = 0.78, col = "#666666")
dev.off()

print("5. Proje analiz ve 3 editoryel grafik basariyla olusturuldu!")
 