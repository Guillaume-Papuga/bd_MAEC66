######co-occu
library(cooccur)
avifaune <- read.csv("C:/Users/pierr/Desktop/bd_MAEC66/data/processed/d.avifaune.csv")

library(dplyr)
library(tidyr)

pa <- avifaune %>%
  distinct(ref_placette, Nom_scientifique) %>%
  mutate(pres = 1) %>%
  pivot_wider(names_from = Nom_scientifique,
              values_from = pres,
              values_fill = 0) %>%
  as.data.frame()

rownames(pa) <- pa$ref_placette
pa$ref_placette <- NULL          # cette ligne est essentielle

# vérifications
names(pa)[1:3]                   # doit afficher des noms d'espèces, pas "ref_placette"
table(sapply(pa, class))         # doit afficher uniquement "numeric"
dim(pa)                                 # attendu : 40 lignes, 34 colonnes

fisher_pairs <- function(pa, min_expected = 1) {
  pa <- as.matrix(pa)
  N  <- nrow(pa)
  sp <- colnames(pa)
  out <- list()
  
  for (i in 1:(ncol(pa) - 1)) {
    for (j in (i + 1):ncol(pa)) {
      a <- sum(pa[, i] == 1 & pa[, j] == 1)   # les deux présentes
      b <- sum(pa[, i] == 1 & pa[, j] == 0)   # i seule
      c <- sum(pa[, i] == 0 & pa[, j] == 1)   # j seule
      d <- sum(pa[, i] == 0 & pa[, j] == 0)   # aucune des deux
      tab <- matrix(c(a, b, c, d), nrow = 2)
      
      exp <- (a + b) * (a + c) / N
      ft  <- fisher.test(tab)                              # bilatéral
      p_gt <- fisher.test(tab, alternative = "greater")$p.value  # association positive
      p_lt <- fisher.test(tab, alternative = "less")$p.value     # association négative
      
      out[[length(out) + 1]] <- data.frame(
        sp1 = sp[i], sp2 = sp[j],
        obs = a, exp = round(exp, 2),
        odds_ratio = unname(ft$estimate),
        p = ft$p.value, p_gt = p_gt, p_lt = p_lt
      )
    }
  }
  res <- do.call(rbind, out)
  res <- res[res$exp >= min_expected, ]      # optionnel : écarte les paires sans puissance
  res$type  <- ifelse(res$obs > res$exp, "positive", "negative")
  res$p_adj <- p.adjust(res$p, method = "BH")
  res[order(res$p), ]
}

res_f <- fisher_pairs(pa)
nrow(res_f)
subset(res_f, p < 0.05)
subset(res_f, p_adj < 0.05)

tab_sig <- res_f %>%
  filter(p < 0.05) %>%
  transmute(Paire = paste(sp1, "×", sp2),
            Association = ifelse(type == "positive", "Positive", "Négative"),
            `Co-occ. observées` = obs,
            `Co-occ. attendues` = exp,
            p = signif(p, 2),
            `p corrigée` = signif(p_adj, 2))

tab_sig
knitr::kable(tab_sig)                              # joli rendu dans un Rmd/Quarto
write.csv2(tab_sig, "associations_fisher.csv",     # s'ouvre bien dans Excel en français
           row.names = FALSE, fileEncoding = "UTF-8")


ordre <- names(sort(colSums(pa), decreasing = TRUE))
pa <- pa[, ordre]
res_f <- fisher_pairs(pa)


library(ggplot2)

mat <- res_f %>%
  mutate(score  = ifelse(type == "positive", 1, -1) * -log10(p),
         etoile = case_when(p_adj < 0.05 ~ "**",
                            p < 0.05     ~ "*",
                            TRUE         ~ ""),
         sp1 = factor(sp1, levels = ordre),
         sp2 = factor(sp2, levels = rev(ordre)))

ggplot(mat, aes(sp1, sp2, fill = score)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = etoile), size = 5, vjust = 0.75) +
  scale_fill_gradient2(low = "#e41a1c", mid = "white", high = "#377eb8",
                       midpoint = 0, name = "Force de\nl'association") +
  labs(caption = "Bleu : association positive, rouge : négative.\n* p < 0,05 ; ** p corrigée < 0,05. Cases vides : paires non testées (< 1 co-occurrence attendue).") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, face = "italic"),
        axis.text.y = element_text(face = "italic"),
        axis.title = element_blank(),
        panel.grid = element_blank())
