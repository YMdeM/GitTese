# ==============================================================================
# 02_exito.R: determinantes do êxito (capítulo 5; apêndices A a D)
# Entrada: Dados/tratados/base_tese.rds (scripts/01_tratamento.R)
# Saídas: abas em resultados_tese_2026-11.xlsx e complemento_graficos_2026-11.xlsx
# ==============================================================================

source(file.path(Sys.getenv("TESE_DIR", "."), "scripts", "00_config.R"))
b <- carregar("base_tese")
se1 <- b$se1
guardar("T1_fluxo_amostra", b$fluxo)
rm(b)

# ==============================================================================
# ETAPA 1: DETERMINANTES DO ÊXITO (capítulo 5; H1a, H1b, H3 a H7)
# ==============================================================================

guardar("E1_tipo_turma", as.data.frame(table(Tipo_de_curso = se1$tipo_turma, useNA = "ifany")))

taxa <- mean(se1$exito)
n1 <- nrow(se1)
ic_w <- prop.test(sum(se1$exito), n1, correct = FALSE)$conf.int
guardar("E1_H1a_taxa_exito", data.frame(
  N = n1, Exitos = sum(se1$exito), Taxa = taxa, IC_inf = ic_w[1], IC_sup = ic_w[2],
  Benchmark_Pronatec_FIC = 0.43,
  p_unilateral = binom.test(sum(se1$exito), n1, p = 0.43, alternative = "greater")$p.value,
  H1a = ifelse(ic_w[1] > 0.43, "Confirmada", "Não confirmada")))

guardar("E1_descritivo_por_ano", se1 %>%
          group_by(Ano_ingresso = ano_ingresso) %>%
          summarise(Matriculas = n(),
                    Part_capacitacao = mean(tipo_turma == "0-Capacitação"),
                    Taxa_exito = mean(exito),
                    Exito_capacitacao = mean(exito[tipo_turma == "0-Capacitação"]),
                    Exito_qualificacao = mean(exito[tipo_turma == "1-Qualificação"]),
                    Exito_tecnico_superior = mean(exito[tipo_turma == "Tecnico/Superior"])))

f1 <- list(
  CM1  = paste("exito ~", inst, "+ renda + ocupado + tempo2 + psocial_beneficiario + mulher + idade + cor + escolaridade + ano_f"),
  CM2  = "exito ~ renda + ocupado + ano_f",
  CM3  = paste("exito ~", inst, "+ renda + mulher + idade + cor + escolaridade + moradia + ano_f"),
  CM4  = paste("exito ~", inst, "+ renda + horas + mulher + idade + cor + escolaridade + moradia + ano_f"),
  CM5  = paste("exito ~", inst, "+ RS + mulher + idade + cor + escolaridade + moradia + ano_f"),
  CM5b = "exito ~ RS + ano_f",
  CM5c = "exito ~ RS + mulher + idade + cor + escolaridade + moradia + ano_f",
  CM6  = paste("exito ~", inst, "+ ano_f")
)
amostra1 <- list(CM3 = function(d) d[d$ocupacao2 == "Desocupação", ],
                 CM4 = function(d) d[d$ocupacao2 == "Ocupado", ])

mods1 <- list(); dados1 <- list(); V1 <- list()
for (nm in names(f1)) {
  fo <- as.formula(f1[[nm]])
  d  <- if (nm %in% names(amostra1)) amostra1[[nm]](se1) else se1
  d  <- droplevels(cc(d, all.vars(fo)))
  mods1[[nm]] <- ajusta_logit(fo, d)
  dados1[[nm]] <- d
  V1[[nm]] <- vc_hc1(mods1[[nm]])
}
guardar("E1_modelos_binarios", do.call(rbind, lapply(names(mods1), function(nm) tab_glm(mods1[[nm]], V1[[nm]], nm))))
guardar("E1_ajuste", do.call(rbind, lapply(names(mods1), function(nm) ajuste(mods1[[nm]], nm))))

rob1 <- list(
  CM1_escol_cat = sub("escolaridade", "escolaridade_f", f1$CM1),
  CM4_horas_escol_cat = sub("horas", "horas_f", sub("escolaridade", "escolaridade_f", f1$CM4)),
  CM5_escol_cat = sub("escolaridade", "escolaridade_f", f1$CM5)
)
mods_rob1 <- list()
for (nm in names(rob1)) {
  fo <- as.formula(rob1[[nm]])
  base_nm <- sub("_.*", "", nm)
  d <- if (base_nm %in% names(amostra1)) amostra1[[base_nm]](se1) else se1
  d <- droplevels(cc(d, all.vars(fo)))
  mods_rob1[[nm]] <- ajusta_logit(fo, d)
}
guardar("E1_robustez_categoricas", do.call(rbind, lapply(names(mods_rob1), function(nm)
  tab_glm(mods_rob1[[nm]], vc_hc1(mods_rob1[[nm]]), nm))))

fo_ha3 <- as.formula(paste(f1$CM1, "+ renda:ocupado"))
m_ha3 <- ajusta_logit(fo_ha3, dados1$CM1)
V_ha3 <- vc_hc1(m_ha3)
guardar("E1_Ha3_interacao", tab_glm(m_ha3, V_ha3, "CM1 + renda × ocupado"))
ame_ha3 <- rbind(
  ame(m_ha3, dados1$CM1, V_ha3, "Ocupados", fixar = list(ocupado = 1)),
  ame(m_ha3, dados1$CM1, V_ha3, "Não ocupados", fixar = list(ocupado = 0)))
guardar("E1_Ha3_efeito_renda", ame_ha3[ame_ha3$Variavel == "Renda", ])

ame_cm1 <- ame(mods1$CM1, dados1$CM1, V1$CM1, "CM1")
ame_cm5 <- ame(mods1$CM5, dados1$CM5, V1$CM5, "CM5")
guardar("E1_AME_CM1_CM5", rbind(ame_cm1, ame_cm5))
grafico_ame(ame_cm1, "E1_AME_CM1.png", "CM1: efeitos marginais médios sobre o êxito")
grafico_ame(ame_cm5, "E1_AME_CM5.png", "CM5: efeitos marginais médios sobre o êxito")

v_inst  <- blocos[["Institucionais"]]
v_socio <- c("renda", "ocupado", "tempo2", "psocial_beneficiario")
v_demo  <- c("mulher", "idade", "cor", "escolaridade")
d_h1 <- dados1$CM1
blocos_h1 <- list(Institucionais = v_inst, Socioeconomicas = v_socio, Demograficas = v_demo)
mcf <- function(vs) {
  fo <- as.formula(paste("exito ~", paste(c(vs, "ano_f"), collapse = " + ")))
  m <- glm(fo, data = d_h1, family = binomial)
  list(m = m, r2 = 1 - as.numeric(logLik(m)) / as.numeric(logLik(m0)))
}
m0 <- glm(exito ~ 1, data = d_h1, family = binomial)
m_ano <- glm(exito ~ ano_f, data = d_h1, family = binomial)
r2_ano <- 1 - as.numeric(logLik(m_ano)) / as.numeric(logLik(m0))
subconj <- unlist(lapply(0:3, function(k) combn(names(blocos_h1), k, simplify = FALSE)), recursive = FALSE)
r2_sub <- sapply(subconj, function(s) if (length(s) == 0) r2_ano else mcf(unlist(blocos_h1[s]))$r2)
chave <- function(s) if (length(s) == 0) "vazio" else paste(sort(s), collapse = "+")
names(r2_sub) <- sapply(subconj, chave)
shap <- sapply(names(blocos_h1), function(b) {
  outros <- setdiff(names(blocos_h1), b)
  tot <- 0
  for (k in 0:length(outros)) for (s in combn(outros, k, simplify = FALSE)) {
    w <- factorial(length(s)) * factorial(length(blocos_h1) - length(s) - 1) / factorial(length(blocos_h1))
    tot <- tot + w * (r2_sub[[chave(c(s, b))]] - r2_sub[[chave(s)]])
  }
  tot
})
guardar("E1_H1b_Shapley_pseudoR2", data.frame(
  Bloco = names(blocos_h1), Contribuicao_McFadden = as.numeric(shap),
  Participacao = as.numeric(shap) / sum(shap),
  McFadden_ano = r2_ano, McFadden_completo = r2_sub[["Demograficas+Institucionais+Socioeconomicas"]],
  N = nrow(d_h1)))
m_full <- mcf(unlist(blocos_h1))$m
lr <- function(sem, rot) {
  m_r <- mcf(unlist(blocos_h1[setdiff(names(blocos_h1), sem)]))$m
  t <- lmtest::lrtest(m_r, m_full)
  data.frame(Teste = rot, LR = t$Chisq[2], gl = t$Df[2], p = t$`Pr(>Chisq)`[2])
}
guardar("E1_H1b_razao_verossimilhanca", rbind(
  lr("Institucionais", "Completo × sem institucionais"),
  lr(c("Socioeconomicas", "Demograficas"), "Completo × sem socioeconômicas e demográficas"),
  lr("Socioeconomicas", "Completo × sem socioeconômicas"),
  lr("Demograficas", "Completo × sem demográficas")))
guardar("E1_H1b_modelos_blocos", rbind(
  ajuste(mcf(v_inst)$m, "Só institucionais"),
  ajuste(mcf(c(v_socio, v_demo))$m, "Só socioeconômicas e demográficas"),
  ajuste(m_full, "Completo")))

multi <- function(fo_bin, d, nome) {
  fo <- update(as.formula(fo_bin), classe_calc ~ .)
  m <- nnet::multinom(fo, data = d, trace = FALSE, maxit = 1000, Hess = TRUE)
  m_nulo <- nnet::multinom(classe_calc ~ 1, data = d, trace = FALSE)
  s <- summary(m)
  out <- do.call(rbind, lapply(rownames(s$coefficients), function(y) {
    b <- s$coefficients[y, ]; e <- s$standard.errors[y, ]
    data.frame(Modelo = nome, Desfecho = y, termo = names(b), b = b, ep = e)
  }))
  out <- out[out$termo != "(Intercept)", ]
  out$p <- 2 * pnorm(-abs(out$b / out$ep))
  out$RRR <- exp(out$b); out$IC_inf <- exp(out$b - 1.96 * out$ep); out$IC_sup <- exp(out$b + 1.96 * out$ep)
  out$Sig <- estrelas(out$p)
  out$Bloco <- sapply(out$termo, bloco_de); out$ordem <- sapply(out$termo, ordem_de)
  out$Variavel <- rotulo(out$termo)
  out <- out[order(out$Desfecho, out$ordem, out$termo), ]
  list(tab = out[, c("Modelo", "Desfecho", "Bloco", "Variavel", "RRR", "IC_inf", "IC_sup", "p", "Sig")],
       aj = data.frame(Modelo = nome,
                       McFadden = 1 - as.numeric(logLik(m)) / as.numeric(logLik(m_nulo)),
                       N = nrow(d)))
}
mm1 <- multi(f1$CM1, dados1$CM1, "CM1 multinomial")
mm5 <- multi(f1$CM5, dados1$CM5, "CM5 multinomial")
guardar("E1_multinomiais", rbind(mm1$tab, mm5$tab))
guardar("E1_multinomiais_ajuste", rbind(mm1$aj, mm5$aj))

# --- Complemento para os gráficos em Python ---
# Taxa de êxito por categoria dos ingressantes, com IC de 95%.

cat_ing <- categorias(se1)

comp[["Exito_por_categoria"]] <- do.call(rbind, lapply(names(cat_ing), function(v) {
  x <- cat_ing[[v]]
  ok <- !is.na(x)
  do.call(rbind, lapply(sort(unique(x[ok])), function(l) {
    y <- se1$exito[ok & x == l]
    ic <- prop.test(sum(y), length(y), correct = FALSE)$conf.int
    data.frame(Variavel = v, Categoria = l, N = length(y), Taxa_exito = mean(y),
               IC_inf = ic[1], IC_sup = ic[2])
  }))
}))


exportar(saidas, "resultados_tese_2026-11.xlsx")
exportar(comp, "complemento_graficos_2026-11.xlsx")
