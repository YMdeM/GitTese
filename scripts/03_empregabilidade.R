# ==============================================================================
# 03_empregabilidade.R: empregabilidade e renda entre os egressos (capítulo 6;
# apêndice E): taxa de resposta e IPW, modelos EM1 a EM4, Wald, LR, Shapley.
# Entrada: Dados/tratados/base_tese.rds (scripts/01_tratamento.R)
# Saídas: abas em resultados_tese_2026-11.xlsx e complemento_graficos_2026-11.xlsx
# ==============================================================================

source(file.path(Sys.getenv("TESE_DIR", "."), "scripts", "00_config.R"))
b <- carregar("base_tese")
se1 <- b$se1; eg2 <- b$eg2; eleg <- b$eleg
rm(b)

# ==============================================================================
# ETAPA 2: EMPREGABILIDADE E RENDA (capítulo 6; H2a, H8 a H11)
# ==============================================================================

guardar("E2_taxa_resposta", data.frame(
  Elegiveis = nrow(eleg), Respondentes = sum(eleg$respondeu),
  Taxa_resposta = mean(eleg$respondeu), Na_amostra_analitica = sum(eleg$na_amostra)))
vars_sel <- c("mulher", "idade", "cor", "escolaridade", "renda", "ocupacao2", "tipo_turma",
              "modalidade", "ano_f")
tab_sel <- smd(eleg, "respondeu", vars_sel)
names(tab_sel)[3:4] <- c("Respondentes", "Nao_respondentes")
guardar("E2_respondentes_x_nao", tab_sel)
max_smd <- max(abs(tab_sel$SMD), na.rm = TRUE)

d_sel <- eleg %>% filter(ocupacao2 != "Não informado", cor != "Não informado") %>%
  mutate(ocupacao2 = factor(ocupacao2), cor = factor(cor), modalidade = factor(modalidade))
d_sel <- droplevels(cc(d_sel, c("respondeu", vars_sel)))
m_resp <- glm(as.formula(paste("respondeu ~", paste(vars_sel, collapse = " + "))),
              data = d_sel, family = binomial)
d_sel$p_resp <- fitted(m_resp)
eg2 <- eg2 %>% left_join(d_sel[, c("id_alunos", "p_resp")], by = "id_alunos") %>%
  mutate(w_ipw = ifelse(is.na(p_resp), NA_real_, 1 / p_resp),
         w_ipw = w_ipw / mean(w_ipw, na.rm = TRUE))

ctrl2 <- "psocial_beneficiario + moradia + mulher + idade + cor + escolaridade + ano_f"
f2 <- list(
  EM1  = paste("renda_melhora ~", inst, "+ ocupacao2 +", ctrl2),
  EM1_renda_inicial = paste("renda_melhora ~", inst, "+ ocupacao2 + renda +", ctrl2),
  EM1a = paste("renda_melhora ~ trabalho_mudanca +", inst, "+", ctrl2),
  EM1b = paste("renda_melhora ~ formal_mudanca +", inst, "+ ocupacao2 +", ctrl2),
  EM1ab = paste("renda_melhora ~ trabalho_mudanca + formal_mudanca +", inst, "+", ctrl2),
  EM2  = paste("trabalho_mudanca ~", inst, "+ renda +", ctrl2),
  EM2_inativo = paste("trabalho_mudanca ~", inst, "+ renda + inativo +", ctrl2),
  EM2_desocupados = paste("trabalho_mudanca ~", inst, "+ renda +", ctrl2),
  EM3  = paste("formal_saida ~", inst, "+ renda +", ctrl2),
  EM4  = paste("mudanca_geral ~", inst, "+", ctrl2)
)
amostra2 <- list(
  EM1a = function(d) d[!is.na(d$ocupacaoE), ],
  EM1b = function(d) d[!is.na(d$ocupacaoE), ],
  EM1ab = function(d) d[!is.na(d$ocupacaoE), ],
  EM2 = function(d) d[d$ocupacao2 != "Ocupado", ],
  EM2_inativo = function(d) d[d$ocupacao2 != "Ocupado", ],
  EM2_desocupados = function(d) d[d$ocupacao2 == "Desocupação", ],
  EM3 = function(d) d[!is.na(d$ocupacaoE) & d$formal_entrada == 0, ]
)
mods2 <- list(); dados2 <- list(); V2 <- list()
for (nm in names(f2)) {
  fo <- as.formula(f2[[nm]])
  d <- if (nm %in% names(amostra2)) amostra2[[nm]](eg2) else eg2
  d <- droplevels(cc(d, c(all.vars(fo), "id_escolas")))
  mods2[[nm]] <- ajusta_logit(fo, d)
  dados2[[nm]] <- d
  V2[[nm]] <- vc_cl(mods2[[nm]], d$id_escolas)
}
guardar("E2_modelos", do.call(rbind, lapply(names(mods2), function(nm) tab_glm(mods2[[nm]], V2[[nm]], nm))))
guardar("E2_ajuste", do.call(rbind, lapply(names(mods2), function(nm) ajuste(mods2[[nm]], nm))))
guardar("E2_H2a_Wald_institucional", do.call(rbind, lapply(c("EM1", "EM2", "EM3", "EM4"), function(nm)
  wald_bloco(mods2[[nm]], V2[[nm]], blocos[["Institucionais"]], nm, "Institucionais"))))

# H2a: decomposição de Shapley do pseudo-R² de McFadden (Tabela E.10)
shapley_em <- function(nm) {
  fo <- as.formula(f2[[nm]])
  d  <- dados2[[nm]]
  y  <- all.vars(fo)[1]
  xs <- setdiff(all.vars(fo), c(y, "ano_f"))
  bl <- list(Institucionais   = intersect(xs, blocos[["Institucionais"]]),
             Socioeconomicas  = intersect(xs, blocos[["Socioeconômicas"]]),
             Demograficas     = intersect(xs, blocos[["Demográficas"]]))
  bl <- bl[lengths(bl) > 0]
  K  <- length(bl)

  ll0 <- as.numeric(logLik(glm(as.formula(paste(y, "~ 1")), data = d, family = binomial)))
  r2  <- function(vs) {
    f <- as.formula(paste(y, "~", paste(c(vs, "ano_f"), collapse = " + ")))
    1 - as.numeric(logLik(glm(f, data = d, family = binomial))) / ll0
  }
  ch   <- function(s) if (length(s) == 0) "vazio" else paste(sort(s), collapse = "+")
  subs <- unlist(lapply(0:K, function(k) combn(names(bl), k, simplify = FALSE)), recursive = FALSE)
  r2s  <- setNames(sapply(subs, function(s) r2(unlist(bl[s]))), sapply(subs, ch))

  sh <- sapply(names(bl), function(b) {
    outros <- setdiff(names(bl), b)
    tot <- 0
    for (k in 0:length(outros)) for (s in combn(outros, k, simplify = FALSE)) {
      w <- factorial(length(s)) * factorial(K - length(s) - 1) / factorial(K)
      tot <- tot + w * (r2s[[ch(c(s, b))]] - r2s[[ch(s)]])
    }
    tot
  })

  data.frame(Modelo = nm, Bloco = names(bl),
             Contribuicao_McFadden = as.numeric(sh),
             Participacao = as.numeric(sh) / sum(sh),
             McFadden_ano = r2s[["vazio"]],
             McFadden_completo = r2s[[ch(names(bl))]],
             N = nrow(d))
}

guardar("E2_H2a_Shapley_pseudoR2",
        do.call(rbind, lapply(c("EM1", "EM1_renda_inicial", "EM2", "EM3", "EM4"), shapley_em)))

ame2 <- do.call(rbind, lapply(c("EM1", "EM1a", "EM1b", "EM2", "EM3", "EM4"), function(nm)
  ame(mods2[[nm]], dados2[[nm]], V2[[nm]], nm)))
guardar("E2_AME", ame2)
for (nm in c("EM1", "EM2", "EM3", "EM4")) grafico_ame(ame2[ame2$Modelo == nm, ],
                                                      paste0("E2_AME_", nm, ".png"),
                                                      paste0(nm, ": efeitos marginais médios"))

mods_ipw <- list()
for (nm in c("EM1", "EM2", "EM3", "EM4")) {
  d <- cc(dados2[[nm]], "w_ipw")
  mods_ipw[[nm]] <- ajusta_logit(as.formula(f2[[nm]]), d, w = d$w_ipw)
  mods_ipw[[nm]]$cl <- d$id_escolas
}
guardar("E2_IPW", cbind(
  do.call(rbind, lapply(names(mods_ipw), function(nm)
    tab_glm(mods_ipw[[nm]], vc_cl(mods_ipw[[nm]], mods_ipw[[nm]]$cl), paste(nm, "IPW")))),
  SMD_max_selecao = max_smd))

# --- Complemento para os gráficos em Python ---
# Probabilidades previstas por sexo e por transição (EM1a e EM1b).

comp[["P_sexo_EM"]] <- do.call(rbind, lapply(c("EM1", "EM2", "EM3", "EM4"), function(nm)
  prob_prevista(mods2[[nm]], dados2[[nm]], V2[[nm]], "mulher", c(1, 0), nm)))
comp[["P_EM1a_EM1b"]] <- rbind(
  prob_prevista(mods2$EM1a, dados2$EM1a, V2$EM1a, "trabalho_mudanca", c(0, 1), "EM1a"),
  prob_prevista(mods2$EM1b, dados2$EM1b, V2$EM1b, "formal_mudanca", c(0, 1), "EM1b"))



exportar(saidas, "resultados_tese_2026-11.xlsx")
exportar(comp, "complemento_graficos_2026-11.xlsx")
