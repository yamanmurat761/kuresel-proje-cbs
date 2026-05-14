# Kuresel Sistem Projesi

Interaktif kuresel CBS (Cografi Bilgi Sistemleri) dashboard'u. R + Leaflet + Shiny kullanir; dunyanin onde gelen 126 sehrinin demografik, ekonomik, cevresel ve insani gelisim verilerini ulke bazinda coropleth harita uzerinde analiz edip gorsellestirir.

## Ozellikler

- **Veri:** 126 sehir x 15+ degisken + 4 yillik (2010-2024) zaman serisi
- **Ulke seviyesi:** Dunya genelinde ~250 ulke icin yikim seviyesi metrikler (HDI, CO2, PM2.5, internet erisim, yenilenebilir enerji, yesil alan, nufus)
- **Risk modeli:** Karbon, hava kirliligi, iklim sapmasi, HDI, yesil alan ve yenilenebilirin agirlikli birlesimi
- **Interaktif harita:** 8 metrik secimi, ulke tiklayinca detayli scorecard, Turkiye il sinirlari toggle, sehir popup'larinda sparkline trendler
- **Shiny dashboard:** 3 sekme (Harita, Veri Tablosu, Hakkinda) + modern bslib temasi

## Klasor Yapisi

```
murat/
|-- app.R                                # Shiny dashboard (ana uygulama)
|-- README.md
|-- .gitignore
`-- data/
    |-- global_veri_analiz.csv           # Sehir-seviyesi analiz verisi
    |-- global_veri_zaman_serisi.csv     # 2010-2024 zaman serisi
    |-- coropleth_data.rds               # Ulke poligonlari + metrikleri
    `-- admin1_data.rds                  # Turkiye il sinirlari
```

## Kurulum ve Calistirma

### 1. R ve RStudio kur
R: https://cran.r-project.org/
RStudio Desktop: https://posit.co/download/rstudio-desktop/

### 2. Gerekli R paketlerini yukle
RStudio'da `app.R` dosyasini ac. `app.R` ilk acilista eksik paketleri otomatik yukler. Manuel olarak yuklemek istersen:

```r
install.packages(c(
  "shiny", "bslib", "bsicons", "shinyWidgets",
  "leaflet", "leaflet.extras",
  "DT", "plotly", "ggplot2", "dplyr", "tidyr",
  "sf", "rnaturalearth",
  "scales", "corrplot"
))
```

### 3. Uygulamayi calistir
RStudio'nun sag ustundeki "Run App" butonuna bas; ya da konsola:

```r
shiny::runApp(".", launch.browser = TRUE)
```

Tarayicida dashboard acilir.

## Sekmeler

| Sekme | Aciklama |
|-------|----------|
| **Harita** | Interaktif Leaflet haritasi. Sol panelden 8 metrikten birini sec, ulkeler renklenir. Bir ulkeye tikla -> detayli scorecard. Turkiye il sinirlarini ac/kapa. |
| **Veri Tablosu** | 126 sehrin tum ham verilerine filtreli ve siralanabilir erisim. |
| **Hakkinda** | Proje amaci, sekme rehberi, veri kaynaklari ve teknoloji yigini. |

## Risk Skoru Formulu

| Bilesen                | Yon | Agirlik |
|------------------------|-----|---------|
| Karbon Yogunlugu       |  +  | 0.20    |
| PM2.5 Hava Kirliligi   |  +  | 0.20    |
| Iklim Sapmasi          |  +  | 0.10    |
| HDI                    |  -  | 0.20    |
| Yenilenebilir Enerji   |  -  | 0.10    |
| Yesil Alan             |  -  | 0.10    |
| Internet Erisim        |  -  | 0.10    |

Tum bilesenler 0-1 olcegine normalize edilir, agirlikli toplam alinir, quartile esikleri ile 4 kategoriye (Dusuk / Orta / Yuksek / Kritik) ayrilir.

## Veri Kaynaklari

- Dunya Bankasi gostergeleri
- BM Insani Gelisme Endeksi (HDI)
- WHO hava kalitesi veritabani
- OurWorldInData cevre verileri
