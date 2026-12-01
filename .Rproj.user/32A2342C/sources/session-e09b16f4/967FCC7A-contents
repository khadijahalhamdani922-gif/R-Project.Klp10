library(shiny)
library(shinydashboard)
library(ggplot2)
library(dplyr)
library(readxl)
library(httr)

# 1. Dataset Utama untuk Simulasi & Analisis
data_artikel10 <- data.frame(
  Kategori = c(
    "Group Discussion",
    "Interpersonal",
    "Public Speaking",
    "Meetings",
    "Acquaintance",
    "Friend",
    "Stranger"
  ),
  Tipe_ID = c(
    "Konteks WTC", "Konteks WTC", "Konteks WTC", "Konteks WTC",
    "Mitra Bicara", "Mitra Bicara", "Mitra Bicara"
  ),
  Tipe_EN = c(
    "WTC Context", "WTC Context", "WTC Context", "WTC Context",
    "Interlocutor", "Interlocutor", "Interlocutor"
  ),
  Mean_WTC_Asli = c(68.78, 65.00, 56.26, 54.52, 66.83, 64.53, 52.11),
  Rentang_Rata2_WTC = c("57–89", "64–94", "33–78", "39–80", "57–92", "71–99", "18–63"),
  Mean_Speaking_Asli = c(47.94, 47.94, 47.94, 46.57, 47.39, 49.04, NA),
  SD_Speaking_Asli = c(21.27, 20.74, 21.79, 20.29, 20.95, 20.55, NA),
  stringsAsFactors = FALSE
)

# Dataset Distribusi Kategori Skor WTC Mitra Friend (N = 73)
distribusi_friend <- data.frame(
  Level_ID = factor(
    c("Tinggi (High)", "Sedang (Average)", "Rendah (Low)"),
    levels = c("Tinggi (High)", "Sedang (Average)", "Rendah (Low)")
  ),
  Level_EN = factor(
    c("High", "Average", "Low"),
    levels = c("High", "Average", "Low")
  ),
  Jumlah = c(3, 27, 43),
  Persentase = c(4.11, 36.99, 58.90)
)

# Data Profil Anggota Kelompok
anggota_kelompok <- data.frame(
  Nama = c(
    "Khadijah al-hamdani",
    "Nurdiana",
    "Dian siska ramadani"
  ),
  NIM = c(
    "250907502032",
    "250907502033",
    "250907502031"
  ),
  Peran_ID = c(
    "Pengembang Dashboard & Analisis Statistik",
    "Kajian Literatur & Pengolahan Data",
    "Penyusunan Materi & Presentasi"
  ),
  Peran_EN = c(
    "Dashboard Developer & Statistical Analysis",
    "Literature Review & Data Processing",
    "Content & Presentation Lead"
  ),
  Kontribusi_ID = c(
    "Membangun aplikasi R Shiny interaktif, integrasi dataset, simulasi WTC, regresi/ANOVA, dan alur presentasi.",
    "Menelaah artikel rujukan JoTIS #112, menyusun rekap data lingkungan bahasa, dan melengkapi katalog artikel.",
    "Menyiapkan narasi pembahasan, keterkaitan sektor pariwisata & peluang bisnis, serta alur penyampaian."
  ),
  Kontribusi_EN = c(
    "Built the interactive R Shiny app, dataset integration, WTC simulation, regression/ANOVA, and presentation flow.",
    "Reviewed the JoTIS #112 reference article, compiled language environment data, and curated the article catalog.",
    "Prepared discussion points, tourism sector & business opportunity framing, and presentation delivery."
  ),
  Warna_Kartu = c("#ede9fe", "#dbeafe", "#fef9c3"),
  stringsAsFactors = FALSE
)

# Konfigurasi File di Folder Google Drive
gdrive_specs <- list(
  drive_jotis = list(
    label_id = "Drive: JoTIS 112 (MLU & Metadata)",
    label_en = "Drive: JoTIS 112 (MLU & Metadata)",
    url = "https://drive.google.com/uc?export=download&id=10ygUl6Cp8fhZ2RA9W-s62-EwS6odpxc_",
    sheets = c("Metadata_Artikel", "MLU_Template", "Rekap_Lingkungan")
  ),
  drive_master = list(
    label_id = "Drive: Master 10 Artikel & WTC",
    label_en = "Drive: Master 10 Articles & WTC",
    url = "https://drive.google.com/uc?export=download&id=14PHMrZzo8jvTvqjrXC4ZLsyI-NGhn8PN",
    sheets = c("1_Master_10_Artikel", "2_Data_WTC_Bergil_2016", "3_Data_PLS_SEM_Yusoff_2020", "4_Distribusi_dan_ANOVA")
  )
)

unduh_excel_gdrive <- function(url_unduh) {
  tmp_path <- tempfile(fileext = ".xlsx")
  tryCatch({
    resp <- httr::GET(
      url_unduh,
      httr::write_disk(tmp_path, overwrite = TRUE),
      httr::timeout(15)
    )
    if (httr::status_code(resp) == 200 && file.exists(tmp_path) && file.info(tmp_path)$size > 1000) {
      sig <- readBin(tmp_path, what = "raw", n = 2)
      if (identical(sig, as.raw(c(0x50, 0x4b)))) {
        return(tmp_path)
      }
    }
    NULL
  }, error = function(e) NULL)
}

# 2. Katalog Lengkap 30 Artikel
katalog_30 <- data.frame(
  No_Artikel = paste0("Artikel ", 1:30),
  No_Artikel_EN = paste0("Article ", 1:30),
  Judul = c(
    "Pengembangan Bahan Ajar Bahasa Indonesia Bagi Penutur Asing (BIPA) Bertema Pariwisata Air Terjun Sipiso-Piso",
    "Kebutuhan Pembelajaran Bahasa Indonesia Dalam Konteks Multimodal: Analisis Pada Siswa SMKN Pariwisata di Kabupaten Buleleng",
    "Pembelajaran Bahasa Pada Hakikatnya: Peran Konteks Budaya dan Lingkungan dalam Pembentukan Kemampuan Bahasa",
    "Peranan Lingkungan terhadap Perkembangan Bahasa Anak Usia Dini",
    "Pemerolehan Bahasa Kedua pada Anak Usia Dini: Tinjauan Sistematis tentang Pengaruh Lingkungan Keluarga dan Komunitas",
    "Children’s Language Improvement Possibilities",
    "Quantifying Factors Affecting Willingness to Communicate in English: Understanding Young Learners at Perhentian Island",
    "EFL Students’ Voices of Willingness to Communicate in Learning Interaction at the University Level",
    "The Effect of Learners’ Attitude, Motivation, and Beliefs toward Willingness to Communicate in EFL Classroom",
    "The Influence of Willingness to Communicate on Overall Speaking Skills among EFL Learners",
    "Breaking through language barriers: the importance of foreign language learning in an era of globalisation",
    "The Importance of Foreign Language Mastery in the Tourism Sector",
    "Social structure, agency and second language learning: A study of the impact of contextual conditions on the desire to invest in language learning amongst undergraduate students in Cancun",
    "Factors Influencing the Success of Toilet Training in Preschool-Aged Children",
    "Supporting dyadic learning of English for tourism purposes with scenery-based virtual reality",
    "Peningkatan Kualitas Pembelajaran Melalui Kompetensi Literasi Digital dan Continuing Professional Development (CPD) (Analisis Sequential Explanatory Pada Guru MTs. Negeri 5 Tangerang)",
    "Perkembangan Pembelajaran Bahasa Inggris SD Sejak COVID-19 Hingga Pascapandemi dan Implikasinya Terhadap Kebijakan Bahasa Inggris Wajib SD 2027",
    "English For Community: Meningkatkan Kemampuan Bahasa Inggris Melalui Pembelajaran Berbasis Komunitas di Kampung Inggris Zbond Desa Olean Situbondo",
    "Dampak Pemerolehan Bahasa Anak Dalam Berbicara Terhadap Peran Lingkungan",
    "Manajemen program bahasa asing dalam peningkatan soft skill bilingual siswa di Lembaga Pengembangan Bahasa Asing (LPBA) Pondok Pesantren Nurul Islam Sumenep",
    "Pengembangan Bahan Ajar Bahasa Indonesia Bagi Penutur Asing (BIPA) Bertema Pariwisata Air Terjun Sipiso-Piso",
    "Kebutuhan Pembelajaran Bahasa Indonesia Dalam Konteks Multimodal: Analisis Pada Siswa SMKN Pariwisata di Kabupaten Buleleng",
    "Pembelajaran Bahasa Pada Hakikatnya: Peran Konteks Budaya dan Lingkungan dalam Pembentukan Kemampuan Bahasa",
    "Peranan Lingkungan terhadap Perkembangan Bahasa Anak Usia Dini",
    "Pemerolehan Bahasa Kedua pada Anak Usia Dini: Tinjauan Sistematis tentang Pengaruh Lingkungan Keluarga dan Komunitas",
    "Children’s Language Improvement Possibilities",
    "Quantifying Factors Affecting Willingness to Communicate in English: Understanding Young Learners at Perhentian Island",
    "EFL Students’ Voices of Willingness to Communicate in Learning Interaction at the University Level",
    "The Effect of Learners’ Attitude, Motivation, and Beliefs toward Willingness to Communicate in EFL Classroom",
    "The Influence of Willingness to Communicate on Overall Speaking Skills among EFL Learners"
  ),
  Judul_EN = c(
    "Development of Indonesian for Foreign Speakers (BIPA) Teaching Materials Themed on Sipiso-Piso Waterfall Tourism",
    "Indonesian Language Learning Needs in a Multimodal Context: An Analysis of Tourism Vocational High School (SMKN) Students in Buleleng Regency",
    "The Nature of Language Learning: The Role of Cultural and Environmental Contexts in Forming Language Ability",
    "The Role of Environment in Early Childhood Language Development",
    "Second Language Acquisition in Early Childhood: A Systematic Review of Family and Community Environment Influences",
    "Children’s Language Improvement Possibilities",
    "Quantifying Factors Affecting Willingness to Communicate in English: Understanding Young Learners at Perhentian Island",
    "EFL Students’ Voices of Willingness to Communicate in Learning Interaction at the University Level",
    "The Effect of Learners’ Attitude, Motivation, and Beliefs toward Willingness to Communicate in EFL Classroom",
    "The Influence of Willingness to Communicate on Overall Speaking Skills among EFL Learners",
    "Breaking through language barriers: the importance of foreign language learning in an era of globalisation",
    "The Importance of Foreign Language Mastery in the Tourism Sector",
    "Social structure, agency and second language learning: A study of the impact of contextual conditions on the desire to invest in language learning amongst undergraduate students in Cancun",
    "Factors Influencing the Success of Toilet Training in Preschool-Aged Children",
    "Supporting dyadic learning of English for tourism purposes with scenery-based virtual reality",
    "Improving Learning Quality Through Digital Literacy Competence and Continuing Professional Development (CPD) (A Sequential Explanatory Analysis of Teachers at MTs. Negeri 5 Tangerang)",
    "The Development of Elementary School English Learning from COVID-19 to Post-Pandemic and Its Implications for the 2027 Mandatory Elementary English Policy",
    "English For Community: Improving English Proficiency Through Community-Based Learning at Kampung Inggris Zbond, Olean Village, Situbondo",
    "The Impact of Children's Language Acquisition in Speaking on the Role of the Environment",
    "Foreign Language Program Management in Enhancing Students' Bilingual Soft Skills at the Foreign Language Development Institute (LPBA), Nurul Islam Islamic Boarding School, Sumenep",
    "Development of Indonesian for Foreign Speakers (BIPA) Teaching Materials Themed on Sipiso-Piso Waterfall Tourism",
    "Indonesian Language Learning Needs in a Multimodal Context: An Analysis of Tourism Vocational High School (SMKN) Students in Buleleng Regency",
    "The Nature of Language Learning: The Role of Cultural and Environmental Contexts in Forming Language Ability",
    "The Role of Environment in Early Childhood Language Development",
    "Second Language Acquisition in Early Childhood: A Systematic Review of Family and Community Environment Influences",
    "Children’s Language Improvement Possibilities",
    "Quantifying Factors Affecting Willingness to Communicate in English: Understanding Young Learners at Perhentian Island",
    "EFL Students’ Voices of Willingness to Communicate in Learning Interaction at the University Level",
    "The Effect of Learners’ Attitude, Motivation, and Beliefs toward Willingness to Communicate in EFL Classroom",
    "The Influence of Willingness to Communicate on Overall Speaking Skills among EFL Learners"
  ),
  Tahun_Publikasi = c(
    "2025", "2025", "2026", "2025", "2025", "2011", "2020", "2024", "Prosiding CELTI", "2016",
    "2024", "2024", "2019", "2024", "2023 / 2021", "2024", "2025 / 2026", "2026", "2022", "2025",
    "2025", "2025", "2026", "2025", "2025", "2011", "2020", "2024", "Prosiding CELTI", "2016"
  ),
  Tahun_EN = c(
    "2025", "2025", "2026", "2025", "2025", "2011", "2020", "2024", "CELTI Proceedings", "2016",
    "2024", "2024", "2019", "2024", "2023 / 2021", "2024", "2025 / 2026", "2026", "2022", "2025",
    "2025", "2025", "2026", "2025", "2025", "2011", "2020", "2024", "CELTI Proceedings", "2016"
  ),
  Metode_Jenis = c(
    "Research and Development (R&D)",
    "Analisis Kebutuhan Kualitatif-Deskriptif",
    "Kajian Konseptual / Studi Literatur",
    "Literature Review (6 artikel, 2021–2024)",
    "Systematic Literature Review (15 studi, 10 tahun)",
    "Esai Teoretis / Linguistik Pedagogis",
    "Kuantitatif (PLS-SEM & SPSS v22.0, usia 4–5 thn, 4 hipotesis)",
    "Studi Kasus Kualitatif (n = 4 mahasiswa)",
    "Kuantitatif (Regresi: 3 IV -> 1 DV)",
    "Kuantitatif / Korelasional & Komparatif (N = 73, ANOVA)",
    "Studi Literatur (Literature Review)",
    "Prosiding Konferensi (ICOTTS 2023 / Springer)",
    "Disertasi Doktoral (353 hlm, Cancún)",
    "Kuantitatif Kesehatan/Anak Prasekolah",
    "Eksperimen / Teknologi VR (Dyadic Learning)",
    "Mixed Methods Sequential Explanatory (n = 35 guru, Regresi)",
    "Sintesis Literatur / Kebijakan Pendidikan",
    "Pembelajaran Berbasis Komunitas",
    "Kajian Peran Lingkungan & Pemerolehan Bahasa Anak",
    "Skripsi / Manajemen Program Bahasa Asing",
    "Research and Development (R&D)",
    "Kualitatif-Deskriptif (Need Analysis)",
    "Kajian Konseptual / Studi Literatur",
    "Literature Review (6 artikel, 2021–2024)",
    "Systematic Literature Review (SLR, 15 studi)",
    "Esai Teoretis / Kajian Linguistik Pedagogis",
    "Kuantitatif (PLS-SEM & SPSS v22.0)",
    "Studi Kasus Kualitatif (4 mahasiswa)",
    "Kuantitatif (Analisis Regresi: 3 IV -> 1 DV)",
    "Kuantitatif / Korelasional & Komparatif (N = 73)"
  ),
  Metode_EN = c(
    "Research and Development (R&D)",
    "Qualitative-Descriptive Needs Analysis",
    "Conceptual Study / Literature Review",
    "Literature Review (6 articles, 2021–2024)",
    "Systematic Literature Review (15 studies, 10 years)",
    "Theoretical Essay / Pedagogical Linguistics",
    "Quantitative (PLS-SEM & SPSS v22.0, ages 4–5, 4 hypotheses)",
    "Qualitative Case Study (n = 4 university students)",
    "Quantitative (Regression: 3 IVs -> 1 DV)",
    "Quantitative / Correlational & Comparative (N = 73, ANOVA)",
    "Literature Review",
    "Conference Proceedings (ICOTTS 2023 / Springer)",
    "Doctoral Dissertation (353 pp., Cancún)",
    "Quantitative Preschool Health/Child Study",
    "Experimental / VR Technology (Dyadic Learning)",
    "Mixed Methods Sequential Explanatory (n = 35 teachers, Regression)",
    "Literature Synthesis / Education Policy",
    "Community-Based Learning",
    "Study on Environmental Role & Child Language Acquisition",
    "Undergraduate Thesis / Foreign Language Program Management",
    "Research and Development (R&D)",
    "Qualitative-Descriptive (Needs Analysis)",
    "Conceptual Study / Literature Review",
    "Literature Review (6 articles, 2021–2024)",
    "Systematic Literature Review (SLR, 15 studies)",
    "Theoretical Essay / Pedagogical Linguistics Study",
    "Quantitative (PLS-SEM & SPSS v22.0)",
    "Qualitative Case Study (4 students)",
    "Quantitative (Regression Analysis: 3 IVs -> 1 DV)",
    "Quantitative / Correlational & Comparative (N = 73)"
  ),
  Tipe_Data = c(
    "Kualitatif & Kajian", "Kualitatif & Kajian", "Kualitatif & Kajian", "Kualitatif & Kajian",
    "Kualitatif & Kajian", "Kualitatif & Kajian", "Kuantitatif & Empiris", "Kualitatif & Kajian",
    "Kuantitatif & Empiris", "Kuantitatif & Empiris",
    "Kualitatif & Kajian", "Kualitatif & Kajian", "Kualitatif & Kajian", "Kuantitatif & Empiris",
    "Kuantitatif & Empiris", "Kuantitatif & Empiris", "Kualitatif & Kajian", "Kualitatif & Kajian",
    "Kualitatif & Kajian", "Kualitatif & Kajian",
    "Kualitatif & Kajian", "Kualitatif & Kajian", "Kualitatif & Kajian", "Kualitatif & Kajian",
    "Kualitatif & Kajian", "Kualitatif & Kajian", "Kuantitatif & Empiris", "Kualitatif & Kajian",
    "Kuantitatif & Empiris", "Kuantitatif & Empiris"
  ),
  Ringkasan_Angka_Temuan = c(
    "4 keterampilan bahasa, 1 unit modul Air Terjun Sipiso-Piso; Jurnal Ilmiah Aquinas 8(2), 165–172 (8 hlm).",
    "SMKN Pariwisata Kab. Buleleng; multimoda (visual, audio, teks); Prosiding IKAPROBSI (SII) 2025.",
    "Non-statistik; Menulis: Jurnal Penelitian Nusantara 2(1), Jan 2026.",
    "6 artikel (2021–2024); Jubah Raja 4(2), 40–46 (7 hlm), Nov 2025.",
    "15 studi empiris (10 thn terakhir); JSPAUD 1(2), 61–69 (9 hlm), Jul 2025.",
    "Adverba Vol. 3 No. 1 (2011); DOI: 10.2478/v10196-011-0026-x.",
    "H1 diterima, H2–H4 ditolak; korelasi/validitas diskriminan: 0,685; 0,649; 0,278; 0,240; 0,183; 0,142; 0,086; 0,085 (ERIC EJ1270415).",
    "4 partisipan; JET Adi Buana 9(2), 159–169 (11 hlm), Okt 2024.",
    "3 IV (Attitude, Motivation, Beliefs) -> 1 DV (WTC); CELTI #527.",
    "N=73; ANOVA Konteks F(3,216)=17,51 (p=0,000), Mitra F(2,144)=32,77 (p=0,000); Stranger=52,11.",
    "INJOE Vol. 4 No. 2, hlm. 545–554 (2024); komunikasi lintas budaya & teknologi interaktif.",
    "ICOTTS 2023 / Springer, hlm. 59–69 (2024); DOI: 10.1007/978-981-99-9765-7_6.",
    "Disertasi (2019, 353 hlm); investasi belajar bahasa di Cancún.",
    "Genius Journal Vol. 5 No. 1 (2024); DOI: 10.56359/gj.v5i1.343.",
    "Computer Assisted Language Learning Vol. 36 No. 5–6, hlm. 906–942 (2023/2021); DOI: 10.1080/09588221.2021.1954663.",
    "n=35 guru; Y = -2,998 + 0,327X1 + 0,706X2 (2024).",
    "Jurnal Kependidikan Vol. 10 No. 2, hlm. 33–41 (2025/2026); kebijakan bahasa Inggris SD 2027 & pilot pariwisata.",
    "CERMIN Vol. 10 No. 1, hlm. 182–196 (2026); pembelajaran berbasis komunitas.",
    "Educatif Vol. 4 No. 1, hlm. 87–96 (2022); DOI: 10.36654/educatif.v4i1.202.",
    "Manajemen program bahasa asing & soft skill bilingual (2025).",
    "R&D; 4 keterampilan bahasa, 1 unit/modul wisata lokal; Vol. 8 No. 2, hlm. 165–172 (8 hlm).",
    "Kualitatif-deskriptif; SMKN Pariwisata Kab. Buleleng; teks, visual, audio, spasial; Prosiding IKAPROBSI.",
    "Konseptual/literatur; Menulis Vol. 2 No. 1 (Jan 2026).",
    "Literature review; 6 artikel (2021–2024); Jubah Raja Vol. 4 No. 2, hlm. 40–46 (7 hlm, Nov 2025).",
    "SLR; 15 studi empiris (10 thn); JSPAUD Vol. 1 No. 2, hlm. 61–69 (9 hlm, Jul 2025).",
    "Esai teoretis; Adverba Vol. 3 No. 1 (2011); DOI: 10.2478/v10196-011-0026-x.",
    "PLS-SEM & SPSS v22.0; usia 4–5 thn; H1 diterima, H2–H4 ditolak; 8 nilai: 0,685; 0,649; 0,278; 0,240; 0,183; 0,142; 0,086; 0,085.",
    "Studi kasus kualitatif; 4 partisipan; JET Adi Buana Vol. 9 No. 2, hlm. 159–169 (Okt 2024).",
    "Regresi kuantitatif; 3 IV (Attitude, Motivation, Beliefs) -> 1 DV (WTC); Proceedings of CELTI.",
    "N=73; Group Discussion 68,78, Interpersonal 65,00, Public Speaking 56,26, Meetings 54,52; Stranger 52,11; Friend (4,11%, 36,99%, 58,90%); ANOVA F(3,216)=17,51 & F(2,144)=32,77."
  ),
  Ringkasan_EN = c(
    "4 language skills, 1 module unit on Sipiso-Piso Waterfall; Jurnal Ilmiah Aquinas 8(2), 165–172 (8 pp.).",
    "Buleleng Tourism Vocational High School; multimodal (visual, audio, text); IKAPROBSI (SII) Proceedings 2025.",
    "Non-statistical; Menulis: Jurnal Penelitian Nusantara 2(1), Jan 2026.",
    "6 articles (2021–2024); Jubah Raja 4(2), 40–46 (7 pp.), Nov 2025.",
    "15 empirical studies (last 10 yrs); JSPAUD 1(2), 61–69 (9 pp.), Jul 2025.",
    "Adverba Vol. 3 No. 1 (2011); DOI: 10.2478/v10196-011-0026-x.",
    "H1 supported, H2–H4 rejected; correlations/discriminant validity: 0.685; 0.649; 0.278; 0.240; 0.183; 0.142; 0.086; 0.085 (ERIC EJ1270415).",
    "4 participants; JET Adi Buana 9(2), 159–169 (11 pp.), Oct 2024.",
    "3 IVs (Attitude, Motivation, Beliefs) -> 1 DV (WTC); CELTI #527.",
    "N=73; Context ANOVA F(3,216)=17.51 (p=0.000), Interlocutor ANOVA F(2,144)=32.77 (p=0.000); Stranger=52.11.",
    "INJOE Vol. 4 No. 2, pp. 545–554 (2024); cross-cultural communication & interactive technology.",
    "ICOTTS 2023 / Springer, pp. 59–69 (2024); DOI: 10.1007/978-981-99-9765-7_6.",
    "Dissertation (2019, 353 pp.); language learning investment in Cancún.",
    "Genius Journal Vol. 5 No. 1 (2024); DOI: 10.56359/gj.v5i1.343.",
    "Computer Assisted Language Learning Vol. 36 No. 5–6, pp. 906–942 (2023/2021); DOI: 10.1080/09588221.2021.1954663.",
    "n=35 teachers; Y = -2.998 + 0.327X1 + 0.706X2 (2024).",
    "Jurnal Kependidikan Vol. 10 No. 2, pp. 33–41 (2025/2026); 2027 mandatory elementary English policy & tourism pilot.",
    "CERMIN Vol. 10 No. 1, pp. 182–196 (2026); community-based learning.",
    "Educatif Vol. 4 No. 1, pp. 87–96 (2022); DOI: 10.36654/educatif.v4i1.202.",
    "Foreign language program management & bilingual soft skills (2025).",
    "R&D; 4 language skills, 1 local tourism module/unit; Vol. 8 No. 2, pp. 165–172 (8 pp.).",
    "Qualitative-descriptive; Buleleng Tourism Vocational High School; text, visual, audio, spatial; IKAPROBSI Proceedings.",
    "Conceptual/literature; Menulis Vol. 2 No. 1 (Jan 2026).",
    "Literature review; 6 articles (2021–2024); Jubah Raja Vol. 4 No. 2, pp. 40–46 (7 pp., Nov 2025).",
    "SLR; 15 empirical studies (10 yrs); JSPAUD Vol. 1 No. 2, pp. 61–69 (9 pp., Jul 2025).",
    "Theoretical essay; Adverba Vol. 3 No. 1 (2011); DOI: 10.2478/v10196-011-0026-x.",
    "PLS-SEM & SPSS v22.0; ages 4–5; H1 supported, H2–H4 rejected; 8 values: 0.685; 0.649; 0.278; 0.240; 0.183; 0.142; 0.086; 0.085.",
    "Qualitative case study; 4 participants; JET Adi Buana Vol. 9 No. 2, pp. 159–169 (Oct 2024).",
    "Quantitative regression; 3 IVs (Attitude, Motivation, Beliefs) -> 1 DV (WTC); Proceedings of CELTI.",
    "N=73; Group Discussion 68.78, Interpersonal 65.00, Public Speaking 56.26, Meetings 54.52; Stranger 52.11; Friend (4.11%, 36.99%, 58.90%); ANOVA F(3,216)=17.51 & F(2,144)=32.77."
  ),
  URL_Sumber = c(
    "https://scholar.google.com/scholar?q=Pengembangan+Bahan+Ajar+Bahasa+Indonesia+Bagi+Penutur+Asing+BIPA+Bertema+Pariwisata+Air+Terjun+Sipiso-Piso",
    "https://scholar.google.com/scholar?q=Kebutuhan+Pembelajaran+Bahasa+Indonesia+Dalam+Konteks+Multimodal+SMKN+Pariwisata+Buleleng",
    "https://scholar.google.com/scholar?q=Pembelajaran+Bahasa+Pada+Hakikatnya+Peran+Konteks+Budaya+dan+Lingkungan+Menulis",
    "https://scholar.google.com/scholar?q=Peranan+Lingkungan+terhadap+Perkembangan+Bahasa+Anak+Usia+Dini+Jubah+Raja",
    "https://scholar.google.com/scholar?q=Pemerolehan+Bahasa+Kedua+pada+Anak+Usia+Dini+JSPAUD",
    "https://doi.org/10.2478/v10196-011-0026-x",
    "https://eric.ed.gov/?id=EJ1270415",
    "https://scholar.google.com/scholar?q=EFL+Students+Voices+of+Willingness+to+Communicate+JET+Adi+Buana",
    "https://scholar.google.com/scholar?q=The+Effect+of+Learners+Attitude+Motivation+and+Beliefs+toward+Willingness+to+Communicate+CELTI",
    "https://doi.org/10.1016/j.sbspro.2016.10.043",
    "https://scholar.google.com/scholar?q=Breaking+through+language+barriers+the+importance+of+foreign+language+learning+INJOE",
    "https://doi.org/10.1007/978-981-99-9765-7_6",
    "https://eprints.soton.ac.uk/",
    "https://doi.org/10.56359/gj.v5i1.343",
    "https://doi.org/10.1080/09588221.2021.1954663",
    "https://scholar.google.com/scholar?q=Peningkatan+Kualitas+Pembelajaran+Melalui+Kompetensi+Literasi+Digital+MTs+Negeri+5+Tangerang",
    "https://scholar.google.com/scholar?q=Perkembangan+Pembelajaran+Bahasa+Inggris+SD+Sejak+COVID-19+Jurnal+Kependidikan",
    "https://scholar.google.com/scholar?q=English+For+Community+Meningkatkan+Kemampuan+Bahasa+Inggris+CERMIN",
    "https://doi.org/10.36654/educatif.v4i1.202",
    "https://etheses.uin-malang.ac.id/",
    "https://scholar.google.com/scholar?q=Pengembangan+Bahan+Ajar+Bahasa+Indonesia+Bagi+Penutur+Asing+BIPA+Bertema+Pariwisata+Air+Terjun+Sipiso-Piso",
    "https://scholar.google.com/scholar?q=Kebutuhan+Pembelajaran+Bahasa+Indonesia+Dalam+Konteks+Multimodal+SMKN+Pariwisata+Buleleng",
    "https://scholar.google.com/scholar?q=Pembelajaran+Bahasa+Pada+Hakikatnya+Peran+Konteks+Budaya+dan+Lingkungan+Menulis",
    "https://scholar.google.com/scholar?q=Peranan+Lingkungan+terhadap+Perkembangan+Bahasa+Anak+Usia+Dini+Jubah+Raja",
    "https://scholar.google.com/scholar?q=Pemerolehan+Bahasa+Kedua+pada+Anak+Usia+Dini+JSPAUD",
    "https://doi.org/10.2478/v10196-011-0026-x",
    "https://eric.ed.gov/?id=EJ1270415",
    "https://scholar.google.com/scholar?q=EFL+Students+Voices+of+Willingness+to+Communicate+JET+Adi+Buana",
    "https://scholar.google.com/scholar?q=The+Effect+of+Learners+Attitude+Motivation+and+Beliefs+toward+Willingness+to+Communicate+CELTI",
    "https://doi.org/10.1016/j.sbspro.2016.10.043"
  ),
  stringsAsFactors = FALSE
)

# 3. Kamus Multi-Bahasa (ID & EN)
i18n <- list(
  id = list(
    app_title = "Pemerolehan Bahasa di Sektor Pariwisata",
    menu_dash = "Dashboard Analisis",
    menu_data = "Data Asli & Sumber",
    menu_katalog = "Katalog 30 Artikel & Link",
    menu_reg = "Regresi & ANOVA",
    menu_biz = "Peluang Bisnis Pariwisata",
    menu_profil = "Profil Kelompok",
    sim_header = "PARAMETER SIMULASI SAMPEL",
    n_label = "Ukuran Sampel (N):",
    cat_label = "Pilih Konteks / Mitra:",
    basis_label = "Basis Parameter Simulasi:",
    basis_wtc = "Skor WTC (Mean WTC Asli)",
    basis_spk = "Speaking Skills (Mean & SD Asli)",
    adj_mean = "Penyesuaian Mean (μ):",
    adj_sd = "Penyesuaian Standar Deviasi (SD):",
    btn_gen = "Generate Sampel Baru",
    src_header = "SUMBER DATASET & GOOGLE DRIVE",
    src_label = "Sumber Dataset:",
    src_internal = "Dataset Bawaan (Internal)",
    sheet_label = "Pilih Sheet (.xlsx):",
    btn_sync = "Muat / Sinkronkan Drive",
    upload_label_txt = "Atau Unggah .xlsx Lokal:",
    btn_folder_drive = "Buka Folder Google Drive",
    badge_prob = "FOKUS KAJIAN & RUMUSAN MASALAH",
    banner_title = "Peran Lingkungan Terhadap Pemerolehan dan Penguasaan Bahasa Pada Anak Sebagai Kontribusi dalam Sektor Pariwisata",
    banner_desc = "Lingkungan keluarga, komunitas, dan konteks sosial membentuk kesiapan berkomunikasi (Willingness to Communicate/WTC). Skor WTC terendah muncul saat menghadapi orang asing (Stranger = 52,11) serta situasi formal—tantangan penting bagi SDM pariwisata dan layanan lintas budaya.",
    prob_sum_title = "Ringkasan Permasalahan Kajian (JoTIS — Artikel #112)",
    prob_sum_p1 = "Pokok Masalah: Pemerolehan dan penguasaan bahasa anak sangat bergantung pada peran lingkungan sekitar (keluarga, komunitas, dan konteks sosial). Lingkungan yang kurang menyediakan stimulasi serta ruang praktik komunikasi dapat membatasi perkembangan bahasa anak (termasuk metrik seperti MLU) dan kesiapan berinteraksi.",
    prob_sum_p2 = "Kontribusi ke Sektor Pariwisata: Kesiapan berbahasa dan berkomunikasi sejak dini mendukung kualitas interaksi serta layanan wisata lintas budaya. Pada parameter simulasi WTC, hambatan paling menonjol terlihat saat berinteraksi dengan orang asing (Stranger = 52,11) dan situasi formal—menunjukkan pentingnya pembiasaan bahasa dan lingkungan komunikatif.",
    prob_sum_link_txt = "Baca Artikel Sumber di JoTIS",
    sub_n = "Jumlah Sampel (Asli N = 73)",
    sub_mean = "Mean Simulasi (Acuan: %s)",
    sub_sd = "SD Simulasi (Acuan: %s)",
    sub_pval = "P-Value Shapiro (Normal jika > 0.05)",
    box_dens = "Distribusi Frekuensi & Kurva Kerapatan (Density)",
    chk_curve = "Tampilkan Kurva Teoretis Normal",
    bins_label = "Jumlah Batang (Bins):",
    box_disp = "Boxplot & Dispersi Skor",
    box_disp_note = "Boxplot menampilkan kuartil (Q1, Median/Q2, Q3) serta sebaran data simulasi berdasarkan parameter asli artikel.",
    box_comp = "Komparasi Berdampingan: Data Asli Artikel Acuan vs Hasil Simulasi",
    box_bar_all = "Grafik Skor Rata-Rata WTC Asli Seluruh Kategori (Termasuk Stranger = 52,11)",
    box_source_link = "Akses Langsung ke Sumber Asli Artikel Utama",
    src_main_lead = "Anggreni & Rai (2025).",
    src_main_title = " Peran Lingkungan Terhadap Pemerolehan dan Penguasaan Bahasa Pada Anak Sebagai Kontribusi dalam Sektor Pariwisata. ",
    src_main_venue = "Journal of Tourism and Interdisciplinary Studies (JoTIS), 5(2), 513–526. DOI: 10.51713/jotis.2025.52112",
    btn_jotis = "Buka Artikel Asli (JoTIS)",
    btn_doi_jotis = "Buka Tautan DOI (10.51713/jotis.2025.52112)",
    box_raw_table = "Tabel Dataset Aktif (Internal / Google Drive / Unggahan)",
    kat_filter_title = "Filter Daftar Artikel (30 Entri)",
    kat_flt_tipe = "Jenis Data / Kajian:",
    kat_flt_cari = "Cari Judul / Tahun / Topik:",
    kat_flt_ph = "Contoh: BIPA, VR, Stranger, Regresi, 2025...",
    kat_link_title = "Tautan Langsung ke Sumber Artikel Terpilih",
    kat_tbl_title = "Tabel Lengkap Data & Parameter Artikel",
    flt_all = "Semua",
    flt_quant = "Kuantitatif & Empiris",
    flt_qual = "Kualitatif & Kajian",
    box_reg_model = "Model Regresi Linier: Pengaruh WTC terhadap Speaking / Kesiapan Bicara",
    box_reg_plot = "Plot Regresi Linier & Pita Kepercayaan (95% CI)",
    box_anova_ctx = "Uji One-Way ANOVA: Konteks WTC",
    box_anova_int = "Uji One-Way ANOVA: Tipe Mitra Bicara",
    reg_extra_title = "Referensi Regresi & PLS-SEM Tambahan",
    reg_extra_1 = "Studi Regresi Guru (2024, n = 35): Y = -2,998 + 0,327X1 (Literasi Digital) + 0,706X2 (CPD).",
    reg_extra_2 = "Studi PLS-SEM (2020): H1 diterima; H2–H4 ditolak; nilai konstruk tertinggi 0,685 & 0,649.",
    reg_extra_3 = "Studi Regresi EFL (CELTI #527): 3 IV (Attitude, Motivation, Beliefs) -> WTC.",
    box_friend = "Distribusi Kategori Skor WTC Mitra Friend (N = 73)",
    biz_title = "Peluang Bisnis Pariwisata Berbasis WTC & Pemerolehan Bahasa",
    biz_desc = "Mengubah temuan WTC (terutama hambatan saat berinteraksi dengan Stranger = 52,11 dan konteks formal) menjadi model usaha kreatif & edukasi pariwisata.",
    biz_c1_t = "1. Micro-Class Percakapan Wisatawan Asing ('Stranger Icebreaker')",
    biz_c1_d = "Mengatasi skor WTC terendah pada kategori Stranger (52,11) serta hambatan bahasa asing di sektor wisata melalui simulasi percakapan tamu nyata.",
    biz_c2_t = "2. Edu-Tour Bahasa & Budaya Anak (BIPA & Bahasa Lokal)",
    biz_c2_d = "Memanfaatkan peran keluarga, komunitas, dan lingkungan awal dalam pemerolehan bahasa melalui wisata belajar anak & modul BIPA.",
    biz_c3_t = "3. Pemandu & Host Komunitas Berbasis VR & Cerita",
    biz_c3_d = "Menggabungkan pembelajaran bahasa wisata berbasis VR/multimoda dan pendekatan komunitas lokal.",
    biz_c4_t = "4. Kit Panduan Saku & Suvenir Interaktif Wisata",
    biz_c4_d = "Kartu frasa dwibahasa, audio sapaan lokal, dan modul wisata tematik untuk membantu interaksi ramah wisatawan di destinasi.",
    profil_title = "Profil Anggota Kelompok & Pembagian Peran",
    profil_desc = "Tim penyusun dashboard analisis pemerolehan bahasa, kesiapan komunikasi (WTC), dan kontribusinya pada sektor pariwisata.",
    profil_role_lbl = "Peran / Fokus:",
    profil_contrib_lbl = "Kontribusi Utama:",
    source_missing = "Tidak dilaporkan",
    drive_err = "File dari Google Drive belum dapat dimuat langsung. Pastikan file di folder Drive memiliki izin 'Anyone with the link can view', klik Muat / Sinkronkan Drive, atau unggah file .xlsx lokal."
  ),
  en = list(
    app_title = "Language Acquisition in Tourism",
    menu_dash = "Analysis Dashboard",
    menu_data = "Raw Data & Source",
    menu_katalog = "30-Article Catalog & Links",
    menu_reg = "Regression & ANOVA",
    menu_biz = "Tourism Business Ideas",
    menu_profil = "Group Profile",
    sim_header = "SAMPLE SIMULATION PARAMETERS",
    n_label = "Sample Size (N):",
    cat_label = "Select Context / Interlocutor:",
    basis_label = "Simulation Parameter Basis:",
    basis_wtc = "WTC Score (Original Mean WTC)",
    basis_spk = "Speaking Skills (Original Mean & SD)",
    adj_mean = "Mean Adjustment (μ):",
    adj_sd = "Standard Deviation Adjustment (SD):",
    btn_gen = "Generate New Sample",
    src_header = "DATASET SOURCE & GOOGLE DRIVE",
    src_label = "Dataset Source:",
    src_internal = "Built-in Dataset (Internal)",
    sheet_label = "Select Sheet (.xlsx):",
    btn_sync = "Load / Sync from Drive",
    upload_label_txt = "Or Upload Local .xlsx:",
    btn_folder_drive = "Open Google Drive Folder",
    badge_prob = "RESEARCH FOCUS & PROBLEM STATEMENT",
    banner_title = "The Role of Environment in Children's Language Acquisition and Mastery as a Contribution to the Tourism Sector",
    banner_desc = "Family, community, and social contexts shape Willingness to Communicate (WTC). The lowest WTC appears with strangers (52.11) and formal settings—a key challenge for tourism talent and cross-cultural hospitality.",
    prob_sum_title = "Problem Summary of Reference Study (JoTIS — Article #112)",
    prob_sum_p1 = "Core Problem: Children's language acquisition and mastery depend heavily on surrounding environments (family, community, and social contexts). Limited linguistic stimulation and communication practice can constrain language development (including metrics such as MLU) and interaction readiness.",
    prob_sum_p2 = "Contribution to Tourism: Early language and communication readiness supports cross-cultural hospitality and tourism engagement. In the WTC simulation parameters, the lowest readiness appears with Strangers (52.11) and formal settings—highlighting the value of supportive language environments and practice.",
    prob_sum_link_txt = "Read Source Article on JoTIS",
    sub_n = "Sample Size (Original N = 73)",
    sub_mean = "Simulated Mean (Target: %s)",
    sub_sd = "Simulated SD (Target: %s)",
    sub_pval = "Shapiro P-Value (Normal if > 0.05)",
    box_dens = "Frequency Distribution & Density Curve",
    chk_curve = "Show Theoretical Normal Curve",
    bins_label = "Number of Bins:",
    box_disp = "Boxplot & Score Dispersion",
    box_disp_note = "Boxplot shows quartiles (Q1, Median/Q2, Q3) and simulated dispersion from the study parameters.",
    box_comp = "Side-by-Side Comparison: Reference Article Raw Data vs. Simulation",
    box_bar_all = "Original Mean WTC Across All Categories (Including Stranger = 52.11)",
    box_source_link = "Direct Access to Primary Source Article",
    src_main_lead = "Anggreni & Rai (2025).",
    src_main_title = " The Role of Environment in Children's Language Acquisition and Mastery as a Contribution to the Tourism Sector. ",
    src_main_venue = "Journal of Tourism and Interdisciplinary Studies (JoTIS), 5(2), 513–526. DOI: 10.51713/jotis.2025.52112",
    btn_jotis = "Open Original Article (JoTIS)",
    btn_doi_jotis = "Open DOI Link (10.51713/jotis.2025.52112)",
    box_raw_table = "Active Dataset Table (Internal / Google Drive / Uploaded)",
    kat_filter_title = "Article List Filter (30 Entries)",
    kat_flt_tipe = "Data / Study Type:",
    kat_flt_cari = "Search Title / Year / Topic:",
    kat_flt_ph = "Example: BIPA, VR, Stranger, Regression, 2025...",
    kat_link_title = "Direct Links to Selected Article Sources",
    kat_tbl_title = "Complete Article Data & Parameters Table",
    flt_all = "All",
    flt_quant = "Quantitative & Empirical",
    flt_qual = "Qualitative & Conceptual",
    box_reg_model = "Linear Regression Model: WTC Effect on Speaking / Communication Readiness",
    box_reg_plot = "Linear Regression Plot & 95% Confidence Band",
    box_anova_ctx = "One-Way ANOVA: WTC Contexts",
    box_anova_int = "One-Way ANOVA: Interlocutor Types",
    reg_extra_title = "Additional Regression & PLS-SEM References",
    reg_extra_1 = "Teacher Regression Study (2024, n = 35): Y = -2.998 + 0.327X1 (Digital Literacy) + 0.706X2 (CPD).",
    reg_extra_2 = "PLS-SEM Study (2020): H1 supported; H2–H4 rejected; highest construct values 0.685 & 0.649.",
    reg_extra_3 = "EFL Regression Study (CELTI #527): 3 IVs (Attitude, Motivation, Beliefs) -> WTC.",
    box_friend = "Friend Interlocutor WTC Score Distribution (N = 73)",
    biz_title = "Tourism Business Opportunities Driven by WTC & Language Acquisition",
    biz_desc = "Turning empirical WTC findings—especially low readiness with Strangers (52.11) and formal speaking—into tourism ventures.",
    biz_c1_t = "1. Foreign Tourist Conversation Micro-Class ('Stranger Icebreaker')",
    biz_c1_d = "Addressing the lowest WTC score in the Stranger category (52.11) and foreign language barriers in tourism through real-guest conversation simulations.",
    biz_c2_t = "2. Children's Language & Culture Edu-Tour (BIPA & Local Language)",
    biz_c2_d = "Leveraging family, community, and early environment roles in language acquisition through kids' learning tours & BIPA modules.",
    biz_c3_t = "3. VR & Story-Driven Community Guides & Hosts",
    biz_c3_d = "Combining VR/multimodal tourism language learning with local community approaches.",
    biz_c4_t = "4. Pocket Phrase Kits & Interactive Tourism Souvenirs",
    biz_c4_d = "Bilingual phrase cards, local greeting audio, and thematic travel modules to support friendly guest interactions at destinations.",
    profil_title = "Group Members & Role Breakdown",
    profil_desc = "Team behind the interactive dashboard on language acquisition, Willingness to Communicate (WTC), and tourism sector applications.",
    profil_role_lbl = "Role / Focus:",
    profil_contrib_lbl = "Key Contributions:",
    source_missing = "Not reported",
    drive_err = "Could not download the file directly from Google Drive. Make sure the file in the Drive folder is set to 'Anyone with the link can view', click Load / Sync from Drive, or upload a local .xlsx file."
  )
)

# 4. User Interface (UI)
ui <- dashboardPage(
  title = "Pemerolehan Bahasa di Sektor Pariwisata",
  dashboardHeader(
    title = span(id = "header_title_span", "Pemerolehan Bahasa di Sektor Pariwisata"),
    titleWidth = 360
  ),
  dashboardSidebar(
    div(
      style = "padding: 10px 15px 4px 15px;",
      radioButtons(
        "lang",
        label = "Pilih Bahasa / Language:",
        choices = c("Indonesia" = "id", "English" = "en"),
        selected = "id",
        inline = FALSE
      )
    ),
    hr(),
    sidebarMenu(
      id = "tabs",
      menuItem(span(id = "menu_dash_span", "Dashboard Analisis"), tabName = "dashboard", icon = icon("chart-line")),
      menuItem(span(id = "menu_data_span", "Data Asli & Sumber"), tabName = "eksplorasi", icon = icon("table")),
      menuItem(span(id = "menu_katalog_span", "Katalog 30 Artikel & Link"), tabName = "katalog_30", icon = icon("book-open")),
      menuItem(span(id = "menu_reg_span", "Regresi & ANOVA"), tabName = "regresi_anova", icon = icon("project-diagram")),
      menuItem(span(id = "menu_biz_span", "Peluang Bisnis Pariwisata"), tabName = "pariwisata", icon = icon("suitcase-rolling")),
      menuItem(span(id = "menu_profil_span", "Profil Kelompok"), tabName = "profil_kelompok", icon = icon("users"))
    ),
    hr(),
    div(
      style = "padding: 0 15px; color: #fef9c3; font-size: 12px; font-weight: bold;",
      span(id = "txt_src_header_span", "SUMBER DATASET & GOOGLE DRIVE")
    ),
    div(
      style = "padding: 0 15px;",
      selectInput(
        "sumber_data",
        label = "Sumber Dataset:",
        choices = c(
          "Dataset Bawaan (Internal)" = "internal",
          "Drive: JoTIS 112 (MLU & Metadata)" = "drive_jotis",
          "Drive: Master 10 Artikel & WTC" = "drive_master"
        ),
        selected = "internal"
      )
    ),
    div(
      style = "padding: 0 15px;",
      selectInput(
        "pilih_sheet",
        label = "Pilih Sheet (.xlsx):",
        choices = c("Metadata_Artikel", "MLU_Template", "Rekap_Lingkungan"),
        selected = "Rekap_Lingkungan"
      )
    ),
    div(
      style = "padding: 4px 15px 6px 15px;",
      actionButton(
        "btn_sync_drive",
        "Muat / Sinkronkan Drive",
        icon = icon("cloud-download-alt"),
        style = "width: 100%; background-color: #bae6fd; color: #3b2820; border: 1px solid #8d6e63; font-weight: bold;"
      )
    ),
    div(
      style = "padding: 0 15px;",
      fileInput("file_xlsx", label = "Atau Unggah .xlsx Lokal:", accept = ".xlsx")
    ),
    div(
      style = "padding: 0 15px 10px 15px;",
      tags$a(
        href = "https://drive.google.com/drive/folders/1A_gvHzRsn6aOK29dLX7Hm5f5WzXIOOfT?usp=sharing",
        target = "_blank",
        rel = "noopener noreferrer",
        style = "display: block; text-align: center; padding: 7px 10px; border-radius: 7px; background-color: #fef08a; color: #3b2820; font-weight: bold; text-decoration: none; border: 1px solid #8d6e63; font-size: 12px;",
        icon("folder-open"), " ", span(id = "txt_btn_folder_span", "Buka Folder Google Drive")
      )
    ),
    hr(),
    div(
      style = "padding: 0 15px; color: #fef9c3; font-size: 12px; font-weight: bold;",
      span(id = "txt_sim_header_span", "PARAMETER SIMULASI SAMPEL")
    ),
    div(
      style = "padding: 0 15px;",
      sliderInput("n_sampel", "Ukuran Sampel (N):", min = 30, max = 300, value = 73, step = 1)
    ),
    div(
      style = "padding: 0 15px;",
      selectInput("pilih_kategori", "Pilih Konteks / Mitra:", choices = data_artikel10$Kategori, selected = "Friend")
    ),
    div(
      style = "padding: 0 15px;",
      radioButtons(
        "basis_param",
        label = "Basis Parameter Simulasi:",
        choices = c(
          "Skor WTC (Mean WTC Asli)" = "wtc",
          "Speaking Skills (Mean & SD Asli)" = "speaking"
        ),
        selected = "wtc"
      )
    ),
    div(
      style = "padding: 0 15px;",
      sliderInput("adj_mean", "Penyesuaian Mean (μ):", min = -15, max = 15, value = 0, step = 0.5)
    ),
    div(
      style = "padding: 0 15px;",
      sliderInput("adj_sd", "Penyesuaian Standar Deviasi (SD):", min = -10, max = 10, value = 0, step = 0.5)
    ),
    div(
      style = "padding: 10px 15px;",
      actionButton(
        "btn_generate",
        "Generate Sampel Baru",
        icon = icon("sync"),
        style = "width: 100%; background-color: #c4b5fd; color: #3b2820; border: 1px solid #8d6e63; font-weight: bold;"
      )
    )
  ),
  dashboardBody(
    tags$head(
      tags$script(HTML("
        Shiny.addCustomMessageHandler('updateSpanText', function(msg) {
          var el = document.getElementById(msg.id);
          if (el) { el.textContent = msg.text; }
        });
        Shiny.addCustomMessageHandler('updatePlaceholder', function(msg) {
          var el = document.getElementById(msg.id);
          if (el) { el.placeholder = msg.placeholder; }
          var lbl = document.querySelector('label[for=\"' + msg.id + '\"]');
          if (lbl && msg.label) { lbl.textContent = msg.label; }
        });
        Shiny.addCustomMessageHandler('updateInputLabel', function(msg) {
          var lbl = document.querySelector('label[for=\"' + msg.id + '\"]');
          if (lbl && msg.label) { lbl.textContent = msg.label; }
        });
      ")),
      tags$style(HTML("
        .skin-blue .main-header .logo {
          background-color: #6d4c3d;
          color: #fef9c3;
          font-weight: bold;
          font-size: 15px;
        }
        .skin-blue .main-header .logo:hover {
          background-color: #5c4033;
        }
        .skin-blue .main-header .navbar {
          background: linear-gradient(90deg, #8d6e63 0%, #c4b5fd 55%, #bae6fd 100%);
        }
        .skin-blue .main-header .navbar .sidebar-toggle {
          color: #3b2820;
        }
        .skin-blue .main-header .navbar .sidebar-toggle:hover {
          background-color: rgba(254, 249, 195, 0.45);
          color: #3b2820;
        }
        .skin-blue .main-sidebar {
          background-color: #5c4033;
        }
        .skin-blue .main-sidebar .sidebar a,
        .skin-blue .main-sidebar .sidebar label,
        .skin-blue .main-sidebar .sidebar .control-label {
          color: #fdfaf3;
        }
        .skin-blue .main-sidebar .sidebar .form-control,
        .skin-blue .main-sidebar .sidebar .selectize-input {
          color: #3b2820;
        }
        .skin-blue .sidebar-menu > li > a:hover {
          background-color: #795548;
          color: #fef9c3;
        }
        .skin-blue .sidebar-menu > li.active > a {
          border-left-color: #fde047;
          background-color: #7c6992;
          color: #fef9c3;
          font-weight: bold;
        }
        .content-wrapper, .right-side {
          background-color: #fdfaf3;
          color: #4a3525;
        }
        .box {
          background-color: #fffdf7;
          border-radius: 12px;
          box-shadow: 0 4px 14px rgba(92, 64, 51, 0.08);
          border-top: 4px solid #c4b5fd;
        }
        .box-header {
          color: #4a3525;
          font-weight: bold;
        }
        .box.box-solid.box-primary > .box-header {
          background: linear-gradient(90deg, #ddd6fe 0%, #dbeafe 65%, #fef9c3 100%);
          color: #4a3525;
          border-bottom: 1px solid #d7ccc8;
        }
        .box.box-solid.box-primary {
          border: 1px solid #d8b4fe;
        }
        .small-box {
          border-radius: 12px;
          box-shadow: 0 4px 12px rgba(92, 64, 51, 0.08);
          border: 1px solid #e6ddd3;
        }
        .small-box.bg-blue {
          background-color: #dbeafe !important;
          color: #3b2820 !important;
        }
        .small-box.bg-purple {
          background-color: #ede9fe !important;
          color: #3b2820 !important;
        }
        .small-box.bg-maroon {
          background-color: #fef9c3 !important;
          color: #3b2820 !important;
        }
        .small-box.bg-navy {
          background-color: #e0f2fe !important;
          color: #3b2820 !important;
        }
        .small-box .icon {
          color: rgba(92, 64, 51, 0.22) !important;
        }
        .problem-banner {
          background: linear-gradient(125deg, #ede9fe 0%, #dbeafe 42%, #fef9c3 80%, #f5ebe0 100%);
          color: #3b2820;
          padding: 20px 24px;
          border-radius: 14px;
          margin-bottom: 18px;
          border: 1.5px solid #d8b4fe;
          box-shadow: 0 5px 15px rgba(92, 64, 51, 0.08);
        }
        .problem-banner h3 {
          margin-top: 8px;
          margin-bottom: 10px;
          font-weight: bold;
          font-size: 19px;
          line-height: 1.35;
          color: #4a3525;
        }
        .problem-banner p {
          margin-bottom: 0;
          font-size: 13.5px;
          line-height: 1.6;
          color: #5c4033;
        }
        .source-btn {
          display: inline-block;
          margin: 6px 8px 6px 0;
          padding: 10px 16px;
          border-radius: 9px;
          font-weight: bold;
          text-decoration: none !important;
          color: #3b2820 !important;
          background-color: #ddd6fe;
          border: 1px solid #c4b5fd;
        }
        .source-btn:hover {
          background-color: #fef08a;
          border-color: #8d6e63;
        }
      "))
    ),
    tabItems(
      tabItem(
        tabName = "dashboard",
        fluidRow(
          column(
            12,
            div(
              class = "problem-banner",
              span(
                style = "background-color: #fef08a; color: #4a3525; border: 1px solid #d7ccc8; padding: 3px 11px; border-radius: 20px; font-size: 11px; font-weight: bold;",
                textOutput("badge_prob", inline = TRUE)
              ),
              h3(textOutput("banner_title")),
              p(textOutput("banner_desc"))
            )
          )
        ),
        fluidRow(
          valueBoxOutput("box_n", width = 3),
          valueBoxOutput("box_mean", width = 3),
          valueBoxOutput("box_sd", width = 3),
          valueBoxOutput("box_pval", width = 3)
        ),
        fluidRow(
          box(
            title = tagList(icon("lightbulb"), " ", span(id = "title_prob_sum_span", i18n$id$prob_sum_title)),
            width = 12, status = "primary", solidHeader = TRUE,
            p(textOutput("txt_prob_sum_p1")),
            p(textOutput("txt_prob_sum_p2")),
            tags$a(
              class = "source-btn",
              style = "background-color: #bae6fd; border-color: #93c5fd; margin-top: 4px;",
              href = "https://jotis.untrimbali.ac.id/index.php/JOTIS/article/view/112",
              target = "_blank",
              rel = "noopener noreferrer",
              icon("external-link-alt"), " ",
              textOutput("txt_prob_sum_link", inline = TRUE)
            )
          )
        ),
        fluidRow(
          box(
            title = span(id = "title_dens_span", i18n$id$box_dens),
            width = 8, status = "primary",
            fluidRow(
              column(5, checkboxInput("show_curve", "Tampilkan Kurva Teoretis Normal", value = TRUE)),
              column(7, sliderInput("bins_slider", "Jumlah Batang (Bins):", min = 10, max = 45, value = 25, width = "100%"))
            ),
            plotOutput("densityPlot", height = "340px")
          ),
          box(
            title = span(id = "title_disp_span", i18n$id$box_disp),
            width = 4, status = "primary",
            plotOutput("boxPlot", height = "360px"),
            p(
              style = "font-size: 12px; color: #6d4c3d; margin-top: 8px;",
              icon("info-circle"), " ", textOutput("txt_disp_note", inline = TRUE)
            )
          )
        ),
        fluidRow(
          box(
            title = span(id = "title_comp_span", i18n$id$box_comp),
            width = 12,
            tableOutput("tabelKomparasi")
          )
        )
      ),
      tabItem(
        tabName = "eksplorasi",
        fluidRow(
          box(
            title = span(id = "title_source_link_span", i18n$id$box_source_link),
            width = 12, status = "primary", solidHeader = TRUE,
            p(
              strong(textOutput("src_main_lead", inline = TRUE)),
              textOutput("src_main_title", inline = TRUE),
              em(textOutput("src_main_venue", inline = TRUE))
            ),
            tags$a(
              class = "source-btn",
              style = "background-color: #bae6fd; border-color: #93c5fd;",
              href = "https://jotis.untrimbali.ac.id/index.php/JOTIS/article/view/112",
              target = "_blank", rel = "noopener noreferrer",
              icon("external-link-alt"), " ", textOutput("txt_btn_jotis", inline = TRUE)
            ),
            tags$a(
              class = "source-btn",
              style = "background-color: #fef08a; border-color: #fde047;",
              href = "https://doi.org/10.51713/jotis.2025.52112",
              target = "_blank", rel = "noopener noreferrer",
              icon("file-alt"), " ", textOutput("txt_btn_doi_jotis", inline = TRUE)
            )
          )
        ),
        fluidRow(
          box(
            title = span(id = "title_bar_all_span", i18n$id$box_bar_all),
            width = 12,
            plotOutput("barComparison", height = "340px")
          )
        ),
        fluidRow(
          box(
            title = span(id = "title_raw_table_span", i18n$id$box_raw_table),
            width = 12,
            uiOutput("info_dataset_aktif"),
            tableOutput("tabelAsliLengkap")
          )
        )
      ),
      tabItem(
        tabName = "katalog_30",
        fluidRow(
          box(
            title = tagList(icon("filter"), " ", span(id = "kat_filter_title_span", i18n$id$kat_filter_title)),
            width = 12, status = "primary", solidHeader = TRUE,
            fluidRow(
              column(
                5,
                selectInput(
                  "flt_tipe",
                  "Jenis Data / Kajian:",
                  choices = c(
                    "Semua" = "Semua",
                    "Kuantitatif & Empiris" = "Kuantitatif & Empiris",
                    "Kualitatif & Kajian" = "Kualitatif & Kajian"
                  ),
                  selected = "Semua"
                )
              ),
              column(
                7,
                textInput(
                  "flt_cari",
                  "Cari Judul / Tahun / Topik:",
                  value = "",
                  placeholder = "Contoh: BIPA, VR, Stranger, Regresi, 2025..."
                )
              )
            )
          )
        ),
        fluidRow(
          box(
            title = tagList(icon("link"), " ", span(id = "kat_link_title_span", i18n$id$kat_link_title)),
            width = 12,
            uiOutput("daftarLinkArtikel")
          )
        ),
        fluidRow(
          box(
            title = tagList(icon("table"), " ", span(id = "kat_tbl_title_span", i18n$id$kat_tbl_title)),
            width = 12,
            tableOutput("tabelKatalog30")
          )
        )
      ),
      tabItem(
        tabName = "regresi_anova",
        fluidRow(
          box(
            title = span(id = "title_reg_model_span", i18n$id$box_reg_model),
            width = 6, status = "primary", solidHeader = TRUE,
            verbatimTextOutput("regSummary"),
            uiOutput("regInterpretation")
          ),
          box(
            title = span(id = "title_reg_plot_span", i18n$id$box_reg_plot),
            width = 6, status = "primary",
            plotOutput("regPlot", height = "340px")
          )
        ),
        fluidRow(
          box(
            title = span(id = "title_anova_ctx_span", i18n$id$box_anova_ctx),
            width = 6, status = "primary", solidHeader = TRUE,
            h3(style = "color: #5c4033; margin-top: 0; font-weight: bold;", "F(3, 216) = 17,51"),
            p(tags$b("p = 0,000 (p < 0,01)"), " — Group Discussion (68,78), Interpersonal (65,00), Public Speaking (56,26), Meetings (54,52).")
          ),
          box(
            title = span(id = "title_anova_int_span", i18n$id$box_anova_int),
            width = 6, status = "primary", solidHeader = TRUE,
            h3(style = "color: #6d4c3d; margin-top: 0; font-weight: bold;", "F(2, 144) = 32,77"),
            p(tags$b("p = 0,000 (p < 0,01)"), " — Acquaintance (66,83), Friend (64,53), Stranger (52,11).")
          )
        ),
        fluidRow(
          box(
            title = tagList(icon("chart-simple"), " ", span(id = "reg_extra_title_span", i18n$id$reg_extra_title)),
            width = 6,
            tags$ul(
              style = "line-height: 1.7;",
              tags$li(textOutput("reg_extra_1", inline = TRUE)),
              tags$li(textOutput("reg_extra_2", inline = TRUE)),
              tags$li(textOutput("reg_extra_3", inline = TRUE))
            )
          ),
          box(
            title = span(id = "title_friend_span", i18n$id$box_friend),
            width = 6,
            plotOutput("friendDistPlot", height = "220px")
          )
        )
      ),
      tabItem(
        tabName = "pariwisata",
        fluidRow(
          column(
            12,
            div(
              class = "problem-banner",
              h3(textOutput("biz_title")),
              p(textOutput("biz_desc"))
            )
          )
        ),
        fluidRow(
          box(title = span(id = "biz_c1_t_span", i18n$id$biz_c1_t), width = 6, status = "primary", p(textOutput("biz_c1_d"))),
          box(title = span(id = "biz_c2_t_span", i18n$id$biz_c2_t), width = 6, status = "primary", p(textOutput("biz_c2_d")))
        ),
        fluidRow(
          box(title = span(id = "biz_c3_t_span", i18n$id$biz_c3_t), width = 6, status = "primary", p(textOutput("biz_c3_d"))),
          box(title = span(id = "biz_c4_t_span", i18n$id$biz_c4_t), width = 6, status = "primary", p(textOutput("biz_c4_d")))
        )
      ),
      tabItem(
        tabName = "profil_kelompok",
        fluidRow(
          column(
            12,
            div(
              class = "problem-banner",
              h3(textOutput("profil_title")),
              p(textOutput("profil_desc"))
            )
          )
        ),
        uiOutput("kartuAnggotaKelompok")
      )
    )
  )
)

# 5. Server
server <- function(input, output, session) {
  lang_aktif <- reactive({
    val <- input$lang
    if (!is.null(val) && length(val) == 1 && val %in% names(i18n)) val else "id"
  })
  
  tr <- reactive({
    i18n[[lang_aktif()]]
  })
  
  observeEvent(lang_aktif(), {
    tryCatch({
      d <- tr()
      lng <- lang_aktif()
      
      span_updates <- list(
        header_title_span = d$app_title,
        menu_dash_span = d$menu_dash,
        menu_data_span = d$menu_data,
        menu_katalog_span = d$menu_katalog,
        menu_reg_span = d$menu_reg,
        menu_biz_span = d$menu_biz,
        menu_profil_span = d$menu_profil,
        txt_src_header_span = d$src_header,
        txt_btn_folder_span = d$btn_folder_drive,
        txt_sim_header_span = d$sim_header,
        title_prob_sum_span = d$prob_sum_title,
        title_dens_span = d$box_dens,
        title_disp_span = d$box_disp,
        title_comp_span = d$box_comp,
        title_source_link_span = d$box_source_link,
        title_bar_all_span = d$box_bar_all,
        title_raw_table_span = d$box_raw_table,
        kat_filter_title_span = d$kat_filter_title,
        kat_link_title_span = d$kat_link_title,
        kat_tbl_title_span = d$kat_tbl_title,
        title_reg_model_span = d$box_reg_model,
        title_reg_plot_span = d$box_reg_plot,
        title_anova_ctx_span = d$box_anova_ctx,
        title_anova_int_span = d$box_anova_int,
        reg_extra_title_span = d$reg_extra_title,
        title_friend_span = d$box_friend,
        biz_c1_t_span = d$biz_c1_t,
        biz_c2_t_span = d$biz_c2_t,
        biz_c3_t_span = d$biz_c3_t,
        biz_c4_t_span = d$biz_c4_t
      )
      
      for (el_id in names(span_updates)) {
        session$sendCustomMessage("updateSpanText", list(id = el_id, text = span_updates[[el_id]]))
      }
      
      updateSliderInput(session, "n_sampel", label = d$n_label)
      updateSelectInput(session, "pilih_kategori", label = d$cat_label)
      updateRadioButtons(
        session,
        "basis_param",
        label = d$basis_label,
        choiceNames = c(d$basis_wtc, d$basis_spk),
        choiceValues = c("wtc", "speaking"),
        selected = if (!is.null(input$basis_param)) input$basis_param else "wtc"
      )
      updateSliderInput(session, "adj_mean", label = d$adj_mean)
      updateSliderInput(session, "adj_sd", label = d$adj_sd)
      updateActionButton(session, "btn_generate", label = d$btn_gen)
      updateActionButton(session, "btn_sync_drive", label = d$btn_sync)
      updateCheckboxInput(session, "show_curve", label = d$chk_curve)
      updateSliderInput(session, "bins_slider", label = d$bins_label)
      
      lbl_jotis <- if (lng == "en") gdrive_specs$drive_jotis$label_en else gdrive_specs$drive_jotis$label_id
      lbl_master <- if (lng == "en") gdrive_specs$drive_master$label_en else gdrive_specs$drive_master$label_id
      updateSelectInput(
        session,
        "sumber_data",
        label = d$src_label,
        choices = setNames(c("internal", "drive_jotis", "drive_master"), c(d$src_internal, lbl_jotis, lbl_master)),
        selected = if (!is.null(input$sumber_data)) input$sumber_data else "internal"
      )
      
      updateSelectInput(
        session,
        "flt_tipe",
        label = d$kat_flt_tipe,
        choices = setNames(c("Semua", "Kuantitatif & Empiris", "Kualitatif & Kajian"), c(d$flt_all, d$flt_quant, d$flt_qual)),
        selected = if (!is.null(input$flt_tipe)) input$flt_tipe else "Semua"
      )
      updateTextInput(session, "flt_cari", label = d$kat_flt_cari, placeholder = d$kat_flt_ph)
      session$sendCustomMessage("updatePlaceholder", list(id = "flt_cari", label = d$kat_flt_cari, placeholder = d$kat_flt_ph))
      session$sendCustomMessage("updateInputLabel", list(id = "sumber_data", label = d$src_label))
      session$sendCustomMessage("updateInputLabel", list(id = "pilih_sheet", label = d$sheet_label))
      session$sendCustomMessage("updateInputLabel", list(id = "file_xlsx", label = d$upload_label_txt))
      session$sendCustomMessage("updateInputLabel", list(id = "flt_tipe", label = d$kat_flt_tipe))
      session$sendCustomMessage("updateInputLabel", list(id = "n_sampel", label = d$n_label))
      session$sendCustomMessage("updateInputLabel", list(id = "pilih_kategori", label = d$cat_label))
      session$sendCustomMessage("updateInputLabel", list(id = "basis_param", label = d$basis_label))
      session$sendCustomMessage("updateInputLabel", list(id = "adj_mean", label = d$adj_mean))
      session$sendCustomMessage("updateInputLabel", list(id = "adj_sd", label = d$adj_sd))
      session$sendCustomMessage("updateInputLabel", list(id = "show_curve", label = d$chk_curve))
      session$sendCustomMessage("updateInputLabel", list(id = "bins_slider", label = d$bins_label))
    }, error = function(e) {
      message("DEBUG lang_aktif observer error: ", conditionMessage(e))
    })
  }, ignoreInit = FALSE)
  
  observeEvent(list(input$sumber_data, input$file_xlsx), {
    tryCatch({
      d <- tr()
      if (!is.null(input$file_xlsx)) {
        sh <- readxl::excel_sheets(input$file_xlsx$datapath)
        updateSelectInput(session, "pilih_sheet", label = d$sheet_label, choices = sh, selected = sh[1])
      } else if (!is.null(input$sumber_data) && input$sumber_data %in% names(gdrive_specs)) {
        sh <- gdrive_specs[[input$sumber_data]]$sheets
        sel_def <- if (input$sumber_data == "drive_jotis") "Rekap_Lingkungan" else "2_Data_WTC_Bergil_2016"
        if (!sel_def %in% sh) sel_def <- sh[1]
        updateSelectInput(session, "pilih_sheet", label = d$sheet_label, choices = sh, selected = sel_def)
      }
    }, error = function(e) {
      message("DEBUG sheet observer error: ", conditionMessage(e))
    })
  }, ignoreInit = TRUE)
  
  dataset_eksternal <- eventReactive(
    list(input$sumber_data, input$pilih_sheet, input$btn_sync_drive, input$file_xlsx),
    {
      d <- tr()
      lng <- lang_aktif()
      src <- if (!is.null(input$sumber_data)) input$sumber_data else "internal"
      
      if (!is.null(input$file_xlsx)) {
        sh_list <- readxl::excel_sheets(input$file_xlsx$datapath)
        sh_sel <- if (!is.null(input$pilih_sheet) && input$pilih_sheet %in% sh_list) input$pilih_sheet else sh_list[1]
        df_up <- readxl::read_excel(input$file_xlsx$datapath, sheet = sh_sel)
        return(list(
          mode = "upload",
          label = paste0(input$file_xlsx$name, " [", sh_sel, "]"),
          data = df_up,
          error = NULL
        ))
      }
      
      if (src == "internal") {
        return(list(mode = "internal", label = d$src_internal, data = data_artikel10, error = NULL))
      }
      
      spec <- gdrive_specs[[src]]
      sh_sel <- if (!is.null(input$pilih_sheet) && input$pilih_sheet %in% spec$sheets) input$pilih_sheet else spec$sheets[1]
      tmp_xlsx <- unduh_excel_gdrive(spec$url)
      
      if (is.null(tmp_xlsx)) {
        return(list(
          mode = src,
          label = if (lng == "en") spec$label_en else spec$label_id,
          data = NULL,
          error = d$drive_err
        ))
      }
      
      df_drive <- readxl::read_excel(tmp_xlsx, sheet = sh_sel)
      list(
        mode = src,
        label = paste0(if (lng == "en") spec$label_en else spec$label_id, " [", sh_sel, "]"),
        data = df_drive,
        error = NULL
      )
    },
    ignoreNULL = FALSE
  )
  
  output$info_dataset_aktif <- renderUI({
    ds <- dataset_eksternal()
    if (!is.null(ds$error)) {
      return(
        div(
          style = "background-color: #fef9c3; border: 1px solid #d97706; padding: 10px 14px; border-radius: 8px; margin-bottom: 10px; color: #3b2820;",
          icon("exclamation-triangle"), " ", ds$error
        )
      )
    }
    p(
      style = "font-size: 12.5px; color: #5c4033; margin-bottom: 10px;",
      icon("database"), " ",
      strong(if (lang_aktif() == "id") "Dataset Aktif: " else "Active Dataset: "),
      ds$label
    )
  })
  
  output$badge_prob <- renderText({ tr()$badge_prob })
  output$banner_title <- renderText({ tr()$banner_title })
  output$banner_desc <- renderText({ tr()$banner_desc })
  
  output$txt_prob_sum_p1 <- renderText({ tr()$prob_sum_p1 })
  output$txt_prob_sum_p2 <- renderText({ tr()$prob_sum_p2 })
  output$txt_prob_sum_link <- renderText({ tr()$prob_sum_link_txt })
  
  output$txt_disp_note <- renderText({ tr()$box_disp_note })
  
  output$src_main_lead <- renderText({ tr()$src_main_lead })
  output$src_main_title <- renderText({ tr()$src_main_title })
  output$src_main_venue <- renderText({ tr()$src_main_venue })
  output$txt_btn_jotis <- renderText({ tr()$btn_jotis })
  output$txt_btn_doi_jotis <- renderText({ tr()$btn_doi_jotis })
  
  output$reg_extra_1 <- renderText({ tr()$reg_extra_1 })
  output$reg_extra_2 <- renderText({ tr()$reg_extra_2 })
  output$reg_extra_3 <- renderText({ tr()$reg_extra_3 })
  
  output$biz_title <- renderText({ tr()$biz_title })
  output$biz_desc <- renderText({ tr()$biz_desc })
  output$biz_c1_d <- renderText({ tr()$biz_c1_d })
  output$biz_c2_d <- renderText({ tr()$biz_c2_d })
  output$biz_c3_d <- renderText({ tr()$biz_c3_d })
  output$biz_c4_d <- renderText({ tr()$biz_c4_d })
  
  output$profil_title <- renderText({ tr()$profil_title })
  output$profil_desc <- renderText({ tr()$profil_desc })
  
  output$kartuAnggotaKelompok <- renderUI({
    d <- tr()
    lng <- lang_aktif()
    cols_per_row <- 3
    n_rows <- ceiling(nrow(anggota_kelompok) / cols_per_row)
    w_col <- floor(12 / cols_per_row)
    
    rows_ui <- lapply(seq_len(n_rows), function(r) {
      idx_start <- (r - 1) * cols_per_row + 1
      idx_end <- min(r * cols_per_row, nrow(anggota_kelompok))
      
      cards <- lapply(idx_start:idx_end, function(i) {
        peran_txt <- if (lng == "en") anggota_kelompok$Peran_EN[i] else anggota_kelompok$Peran_ID[i]
        kontribusi_txt <- if (lng == "en") anggota_kelompok$Kontribusi_EN[i] else anggota_kelompok$Kontribusi_ID[i]
        
        column(
          width = w_col,
          div(
            style = paste0(
              "background-color: ", anggota_kelompok$Warna_Kartu[i], "; ",
              "border: 1.5px solid #d7ccc8; border-radius: 14px; padding: 18px 20px; ",
              "margin-bottom: 16px; box-shadow: 0 4px 12px rgba(92, 64, 51, 0.08); color: #3b2820;"
            ),
            div(
              style = "display: flex; align-items: center; gap: 12px; margin-bottom: 10px;",
              div(
                style = "width: 44px; height: 44px; border-radius: 50%; background-color: #6d4c3d; color: #fef9c3; display: flex; align-items: center; justify-content: center; font-weight: bold; font-size: 16px;",
                substr(anggota_kelompok$Nama[i], 1, 1)
              ),
              div(
                h4(style = "margin: 0; font-weight: bold; color: #4a3525;", anggota_kelompok$Nama[i]),
                div(style = "font-size: 12.5px; color: #6d4c3d; font-weight: 600;", anggota_kelompok$NIM[i])
              )
            ),
            p(style = "margin-bottom: 8px; font-size: 13px;", strong(d$profil_role_lbl), " ", peran_txt),
            p(style = "margin-bottom: 0; font-size: 13px; line-height: 1.55;", strong(d$profil_contrib_lbl), " ", kontribusi_txt)
          )
        )
      })
      
      do.call(fluidRow, cards)
    })
    
    do.call(tagList, rows_ui)
  })
  
  row_kat <- reactive({
    filter(data_artikel10, Kategori == input$pilih_kategori)
  })
  
  target_params <- reactive({
    d <- row_kat()
    basis <- if (!is.null(input$basis_param)) input$basis_param else "wtc"
    
    if (basis == "speaking" && !is.na(d$Mean_Speaking_Asli[1])) {
      mu0 <- d$Mean_Speaking_Asli[1]
      sd0 <- d$SD_Speaking_Asli[1]
    } else {
      mu0 <- d$Mean_WTC_Asli[1]
      sd0 <- if (!is.na(d$SD_Speaking_Asli[1])) d$SD_Speaking_Asli[1] else 15.0
    }
    
    mu <- mu0 + input$adj_mean
    sd <- max(2.0, sd0 + input$adj_sd)
    list(mu0 = mu0, sd0 = sd0, mu = mu, sd = sd)
  })
  
  sim_data <- eventReactive(
    list(input$btn_generate, input$n_sampel, input$pilih_kategori, input$basis_param, input$adj_mean, input$adj_sd),
    {
      p <- target_params()
      x <- rnorm(input$n_sampel, mean = p$mu, sd = p$sd)
      pmin(pmax(x, 0), 100)
    },
    ignoreNULL = FALSE
  )
  
  output$box_n <- renderValueBox({
    valueBox(
      value = input$n_sampel,
      subtitle = tr()$sub_n,
      icon = icon("users"),
      color = "blue"
    )
  })
  
  output$box_mean <- renderValueBox({
    p <- target_params()
    valueBox(
      value = round(mean(sim_data()), 2),
      subtitle = sprintf(tr()$sub_mean, round(p$mu, 2)),
      icon = icon("calculator"),
      color = "purple"
    )
  })
  
  output$box_sd <- renderValueBox({
    p <- target_params()
    valueBox(
      value = round(sd(sim_data()), 2),
      subtitle = sprintf(tr()$sub_sd, round(p$sd, 2)),
      icon = icon("wave-square"),
      color = "maroon"
    )
  })
  
  output$box_pval <- renderValueBox({
    x <- sim_data()
    pv <- if (length(unique(round(x, 6))) > 2) shapiro.test(x)$p.value else NA
    valueBox(
      value = if (is.na(pv)) "NA" else format.pval(pv, digits = 3),
      subtitle = tr()$sub_pval,
      icon = icon("check-circle"),
      color = "navy"
    )
  })
  
  output$densityPlot <- renderPlot({
    x <- sim_data()
    df <- data.frame(skor = x)
    bw <- (max(x) - min(x)) / input$bins_slider
    if (is.na(bw) || bw <= 0) bw <- 2
    
    p <- ggplot(df, aes(x = skor)) +
      geom_histogram(
        aes(y = after_stat(density)),
        binwidth = bw,
        fill = "#ddd6fe",
        color = "#5c4033",
        alpha = 0.85
      ) +
      geom_density(color = "#6d4c3d", linewidth = 1.1) +
      geom_vline(xintercept = mean(x), color = "#7c6992", linetype = "dashed", linewidth = 1) +
      labs(
        x = if (lang_aktif() == "id") "Skor Simulasi" else "Simulated Score",
        y = if (lang_aktif() == "id") "Kerapatan (Density)" else "Density"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#fffdf7", color = NA),
        panel.background = element_rect(fill = "#fdfaf3", color = NA)
      )
    
    if (isTRUE(input$show_curve)) {
      p <- p + stat_function(
        fun = dnorm,
        args = list(mean = mean(x), sd = sd(x)),
        color = "#d97706",
        linewidth = 1,
        linetype = "dotdash"
      )
    }
    p
  })
  
  output$boxPlot <- renderPlot({
    df <- data.frame(skor = sim_data(), Grup = input$pilih_kategori)
    ggplot(df, aes(x = Grup, y = skor)) +
      geom_boxplot(fill = "#bae6fd", color = "#5c4033", width = 0.45, outlier.color = "#7c6992") +
      geom_jitter(width = 0.12, alpha = 0.45, color = "#6d4c3d", size = 1.8) +
      labs(x = NULL, y = if (lang_aktif() == "id") "Skor" else "Score") +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#fffdf7", color = NA),
        panel.background = element_rect(fill = "#fdfaf3", color = NA)
      )
  })
  
  output$tabelKomparasi <- renderTable({
    d <- row_kat()
    x <- sim_data()
    miss <- tr()$source_missing
    
    if (lang_aktif() == "id") {
      data.frame(
        Kategori = d$Kategori[1],
        Tipe = d$Tipe_ID[1],
        Mean_WTC_Asli = d$Mean_WTC_Asli[1],
        Rentang_WTC_Asli = d$Rentang_Rata2_WTC[1],
        Mean_Speaking_Asli = ifelse(is.na(d$Mean_Speaking_Asli[1]), miss, as.character(d$Mean_Speaking_Asli[1])),
        SD_Speaking_Asli = ifelse(is.na(d$SD_Speaking_Asli[1]), miss, as.character(d$SD_Speaking_Asli[1])),
        Mean_Simulasi = round(mean(x), 2),
        SD_Simulasi = round(sd(x), 2),
        check.names = FALSE
      )
    } else {
      data.frame(
        Category = d$Kategori[1],
        Type = d$Tipe_EN[1],
        Original_WTC_Mean = d$Mean_WTC_Asli[1],
        Original_WTC_Range = d$Rentang_Rata2_WTC[1],
        Original_Speaking_Mean = ifelse(is.na(d$Mean_Speaking_Asli[1]), miss, as.character(d$Mean_Speaking_Asli[1])),
        Original_Speaking_SD = ifelse(is.na(d$SD_Speaking_Asli[1]), miss, as.character(d$SD_Speaking_Asli[1])),
        Simulated_Mean = round(mean(x), 2),
        Simulated_SD = round(sd(x), 2),
        check.names = FALSE
      )
    }
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  output$barComparison <- renderPlot({
    lng <- lang_aktif()
    df_plot <- data_artikel10 %>%
      mutate(
        Tipe_Label = if (lng == "id") Tipe_ID else Tipe_EN,
        Kategori_Ord = factor(Kategori, levels = Kategori[order(Mean_WTC_Asli)])
      )
    
    ggplot(df_plot, aes(x = Kategori_Ord, y = Mean_WTC_Asli, fill = Tipe_Label)) +
      geom_col(color = "#5c4033", width = 0.65) +
      geom_text(aes(label = sprintf("%.2f", Mean_WTC_Asli)), hjust = -0.15, size = 3.8, color = "#3b2820") +
      coord_flip(ylim = c(0, 82)) +
      scale_fill_manual(values = c("#c4b5fd", "#bae6fd", "#fef08a", "#fde68a")) +
      labs(
        x = NULL,
        y = if (lng == "id") "Mean Skor WTC Asli" else "Original Mean WTC Score",
        fill = if (lng == "id") "Kelompok" else "Group"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#fffdf7", color = NA),
        panel.background = element_rect(fill = "#fdfaf3", color = NA)
      )
  })
  
  output$tabelAsliLengkap <- renderTable({
    ds <- dataset_eksternal()
    if (!is.null(ds$error) || is.null(ds$data)) {
      return(NULL)
    }
    
    if (ds$mode != "internal") {
      df_show <- ds$data
      df_show <- df_show[rowSums(!is.na(df_show)) > 0, , drop = FALSE]
      return(head(df_show, 50))
    }
    
    lng <- lang_aktif()
    miss <- tr()$source_missing
    out <- data_artikel10 %>%
      mutate(
        Tipe = if (lng == "id") Tipe_ID else Tipe_EN,
        Mean_Speaking_Asli = ifelse(is.na(Mean_Speaking_Asli), miss, as.character(Mean_Speaking_Asli)),
        SD_Speaking_Asli = ifelse(is.na(SD_Speaking_Asli), miss, as.character(SD_Speaking_Asli))
      ) %>%
      select(Kategori, Tipe, Mean_WTC_Asli, Rentang_Rata2_WTC, Mean_Speaking_Asli, SD_Speaking_Asli)
    
    if (lng == "en") {
      names(out) <- c("Category", "Type", "Original WTC Mean", "Original WTC Range", "Original Speaking Mean", "Original Speaking SD")
    }
    out
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  filtered_katalog <- reactive({
    df <- katalog_30
    tipe_sel <- if (!is.null(input$flt_tipe)) input$flt_tipe else "Semua"
    cari_sel <- if (!is.null(input$flt_cari)) trimws(input$flt_cari) else ""
    
    if (tipe_sel != "Semua") {
      df <- df %>% filter(Tipe_Data == tipe_sel)
    }
    if (nzchar(cari_sel)) {
      pat <- tolower(cari_sel)
      df <- df %>% filter(
        grepl(pat, tolower(Judul), fixed = TRUE) |
          grepl(pat, tolower(Judul_EN), fixed = TRUE) |
          grepl(pat, tolower(Tahun_Publikasi), fixed = TRUE) |
          grepl(pat, tolower(Tahun_EN), fixed = TRUE) |
          grepl(pat, tolower(Metode_Jenis), fixed = TRUE) |
          grepl(pat, tolower(Metode_EN), fixed = TRUE) |
          grepl(pat, tolower(Ringkasan_Angka_Temuan), fixed = TRUE) |
          grepl(pat, tolower(Ringkasan_EN), fixed = TRUE) |
          grepl(pat, tolower(No_Artikel), fixed = TRUE) |
          grepl(pat, tolower(No_Artikel_EN), fixed = TRUE)
      )
    }
    df
  })
  
  output$daftarLinkArtikel <- renderUI({
    df <- filtered_katalog()
    lng <- lang_aktif()
    if (nrow(df) == 0) {
      return(p(if (lng == "id") "Tidak ada artikel yang cocok dengan filter." else "No articles match the current filter."))
    }
    btns <- lapply(seq_len(nrow(df)), function(i) {
      label_no <- if (lng == "en") df$No_Artikel_EN[i] else df$No_Artikel[i]
      label_yr <- if (lng == "en") df$Tahun_EN[i] else df$Tahun_Publikasi[i]
      tags$a(
        class = "source-btn",
        href = df$URL_Sumber[i],
        target = "_blank",
        rel = "noopener noreferrer",
        icon("external-link-alt"), " ",
        sprintf("[%s] (%s)", label_no, label_yr)
      )
    })
    do.call(tagList, btns)
  })
  
  output$tabelKatalog30 <- renderTable({
    df <- filtered_katalog()
    if (lang_aktif() == "en") {
      df %>%
        transmute(
          Article_No = No_Artikel_EN,
          Publication_Year = Tahun_EN,
          Title = Judul_EN,
          Method_Type = Metode_EN,
          Key_Findings_Summary = Ringkasan_EN
        )
    } else {
      df %>%
        transmute(
          No_Artikel = No_Artikel,
          Tahun_Publikasi = Tahun_Publikasi,
          Judul = Judul,
          Metode_Jenis = Metode_Jenis,
          Ringkasan_Angka_Temuan = Ringkasan_Angka_Temuan
        )
    }
  }, striped = TRUE, bordered = TRUE, hover = TRUE)
  
  reg_df <- reactive({
    valid <- filter(data_artikel10, !is.na(Mean_Speaking_Asli))
    data.frame(
      Kategori = valid$Kategori,
      WTC = valid$Mean_WTC_Asli,
      Speaking = valid$Mean_Speaking_Asli
    )
  })
  
  output$regSummary <- renderPrint({
    mod <- lm(Speaking ~ WTC, data = reg_df())
    summary(mod)
  })
  
  output$regInterpretation <- renderUI({
    mod <- lm(Speaking ~ WTC, data = reg_df())
    b0 <- coef(mod)[1]
    b1 <- coef(mod)[2]
    r2 <- summary(mod)$r.squared
    if (lang_aktif() == "id") {
      p(sprintf("Persamaan: Speaking = %.2f + %.2f × WTC (R² = %.3f). Kenaikan 1 poin WTC berasosiasi dengan perubahan rata-rata skor Speaking sebesar %.2f poin.", b0, b1, r2, b1))
    } else {
      p(sprintf("Equation: Speaking = %.2f + %.2f × WTC (R² = %.3f). A 1-point increase in WTC is associated with an average change of %.2f points in Speaking.", b0, b1, r2, b1))
    }
  })
  
  output$regPlot <- renderPlot({
    ggplot(reg_df(), aes(x = WTC, y = Speaking)) +
      geom_smooth(method = "lm", se = TRUE, color = "#6d4c3d", fill = "#ddd6fe", alpha = 0.7) +
      geom_point(color = "#5c4033", size = 3.5) +
      geom_text(aes(label = Kategori), vjust = -0.8, size = 3.5, color = "#3b2820") +
      labs(
        x = if (lang_aktif() == "id") "Mean Skor WTC Asli" else "Original Mean WTC Score",
        y = if (lang_aktif() == "id") "Mean Skor Speaking Asli" else "Original Mean Speaking Score"
      ) +
      theme_minimal(base_size = 13) +
      theme(
        plot.background = element_rect(fill = "#fffdf7", color = NA),
        panel.background = element_rect(fill = "#fdfaf3", color = NA)
      )
  })
  
  output$friendDistPlot <- renderPlot({
    lng <- lang_aktif()
    df_f <- distribusi_friend %>%
      mutate(Level_Plot = if (lng == "id") Level_ID else Level_EN)
    
    ggplot(df_f, aes(x = Level_Plot, y = Persentase, fill = Level_Plot)) +
      geom_col(color = "#5c4033", width = 0.55, show.legend = FALSE) +
      geom_text(aes(label = sprintf("%.2f%% (n=%d)", Persentase, Jumlah)), vjust = -0.4, size = 3.8, color = "#3b2820") +
      ylim(0, 72) +
      scale_fill_manual(values = c("#bae6fd", "#fef08a", "#ddd6fe")) +
      labs(
        x = NULL,
        y = if (lng == "id") "Persentase (%)" else "Percentage (%)"
      ) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = "#fffdf7", color = NA),
        panel.background = element_rect(fill = "#fdfaf3", color = NA)
      )
  })
}

shinyApp(ui = ui, server = server)