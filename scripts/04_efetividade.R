# ==============================================================================
# 04_efetividade.R: comparação com a PNAD Contínua (capítulo 7; apêndice F; H2b)
#
# Partes:
#   1. Pareamento CEM, ATT, limites de Lee, NNT e IPM (resultados_tese_2026-11.xlsx)
#   2. Estatísticas descritivas e complemento para os gráficos
#   3. Renda domiciliar (resultados_renda_domiciliar.xlsx)
#   4. Diferença em diferenças da ocupação (resultados_did_ocupacao.xlsx)
#   5. Painel da PNAD Contínua, ocupação (resultados_painel_pnad.xlsx); estimativa
#      principal da ocupação
#   6. Painel da PNAD Contínua, formalização (resultados_painel_formal.xlsx)
#
# Entradas: base_tese.rds, pnad_controles.rds e pnad_painel.rds (scripts/01_tratamento.R)
# ==============================================================================

source(file.path(Sys.getenv("TESE_DIR", "."), "scripts", "00_config.R"))
b <- carregar("base_tese")
se1 <- b$se1; eg2 <- b$eg2
rm(b)

# ==============================================================================
# 1. PAREAMENTO CEM COM A PNAD CONTÍNUA (ATT, LIMITES DE LEE, NNT, IPM)
# ==============================================================================

trat <- eg2 %>%
  transmute(
    tratado = 1L, id_registro = as.character(id_alunos),
    sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
    cor_h = as.character(cor), moradia_h = as.character(moradia),
    escolaridade_h = c("Sem instrucao", "Fundamental incompleto", "Fundamental completo",
                       "Medio incompleto", "Medio completo", "Superior incompleto",
                       "Superior completo")[escolaridade + 1],
    idade_h = idade, ano_h = as.character(ano_quest), tipo_turma_h = as.character(tipo_turma),
    uf_h = "Goiás", v1028 = NA_real_,
    forca_trabalho = ocupacao2E != "Inativo",
    ocupado_h = case_when(ocupacao2E == "Ocupado" ~ 1L, ocupacao2E == "Desocupação" ~ 0L,
                          TRUE ~ NA_integer_),
    formal_h = case_when(
      ocupacaoE %in% c("Empregado(a) com carteira", "Servidor(a) público(a)") ~ 1L,
      ocupacaoE %in% c("Empregado(a) sem carteira", "Freelancer/Trabalho eventual",
                       "Trabalhador PJ", "Estagiário/Jovem aprendiz") ~ 0L,
      TRUE ~ NA_integer_),
    renda_faixa_h = rendaE_n - 1,
    renda_faixa_h = ifelse(renda_faixa_h < 0, NA_real_, renda_faixa_h)
  )

pnad <- carregar("pnad_controles")
anos <- intersect(sort(unique(trat$ano_h)), c("2022", "2023", "2024"))
guardar("E3_exclusoes_PNAD", pnad$excl %>% filter(Ano %in% anos))
# controles com a renda individual (pareamento principal); a domiciliar fica para a parte 3
ctrl <- pnad$ctrl %>% filter(ano_h %in% anos) %>% select(-faixa_total, -faixa_pc)

covs <- c("sexo_h", "cor_h", "moradia_h", "escolaridade_h", "idade_h", "ano_h")
base3 <- bind_rows(trat, ctrl) %>% filter(if_all(all_of(covs), ~ !is.na(.)))
regioes <- list(GO = "Goiás",
                CO = c("Goiás", "Distrito Federal", "Mato Grosso", "Mato Grosso do Sul"),
                BR = NULL)
pm <- c(0.5, 1.5, 3.5, 6, 8.5, 12)
pm15 <- c(0.5, 1.5, 3.5, 6, 8.5, 15)

l1 <- function(d, w, vars) {
  cel <- interaction(d[, vars], drop = TRUE)
  ft <- tapply(w[d$tratado == 1], cel[d$tratado == 1], sum)
  fc <- tapply(w[d$tratado == 0], cel[d$tratado == 0], sum)
  ft[is.na(ft)] <- 0; fc[is.na(fc)] <- 0
  0.5 * sum(abs(ft / sum(ft) - fc / sum(fc)))
}

media_aparada <- function(y, w, p, ponta) {
  o <- order(y, decreasing = (ponta == "topo"))
  y <- y[o]; w <- w[o]
  corte <- p * sum(w)
  acum <- cumsum(w)
  w2 <- pmax(0, pmin(w, acum - corte))
  sum(y * w2) / sum(w2)
}

lee <- function(par, y, obs) {
  t1 <- par$tratado == 1
  q_t <- weighted.mean(obs[t1], par$weights[t1])
  q_c <- weighted.mean(obs[!t1], par$weights[!t1])
  yt <- y[t1 & obs]; wt <- par$weights[t1 & obs]
  yc <- y[!t1 & obs]; wc <- par$weights[!t1 & obs]
  if (q_c >= q_t) {
    p <- (q_c - q_t) / q_c
    mt <- weighted.mean(yt, wt)
    inf <- mt - media_aparada(yc, wc, p, "base")
    sup <- mt - media_aparada(yc, wc, p, "topo")
  } else {
    p <- (q_t - q_c) / q_t
    mc <- weighted.mean(yc, wc)
    inf <- media_aparada(yt, wt, p, "topo") - mc
    sup <- media_aparada(yt, wt, p, "base") - mc
  }
  data.frame(Selecao_tratados = q_t, Selecao_controles = q_c, Proporcao_aparada = p,
             Limite_inferior = min(inf, sup), Limite_superior = max(inf, sup))
}

rodar_cem <- function(base, com_cor, pesos_pnad, rotulo_spec) {
  f <- if (com_cor) tratado ~ sexo_h + cor_h + moradia_h + escolaridade_h + idade_h + ano_h
  else tratado ~ sexo_h + moradia_h + escolaridade_h + idade_h + ano_h
  m <- matchit(f, data = base, method = "cem", cutpoints = list(idade_h = cortes_idade))
  par <- match.data(m)
  if (pesos_pnad) {
    fator <- ifelse(par$tratado == 1, 1, par$v1028 / mean(par$v1028[par$tratado == 0], na.rm = TRUE))
    par$weights <- par$weights * fator
  }
  vl1 <- c("sexo_h", "moradia_h", "escolaridade_h", "idade_h", "ano_h", if (com_cor) "cor_h")
  L1_antes  <- l1(base, rep(1, nrow(base)), vl1)
  L1_depois <- l1(par, par$weights, vl1)
  nn <- summary(m)$nn
  n_estratos <- length(unique(par$subclass))
  par$renda_sm   <- pm[par$renda_faixa_h + 1]
  par$renda_sm15 <- pm15[par$renda_faixa_h + 1]
  des <- list(
    "Ocupação"         = list(d = par %>% filter(forca_trabalho, !is.na(ocupado_h)), y = "ocupado_h"),
    "Formalização"     = list(d = par %>% filter(ocupado_h == 1, !is.na(formal_h)), y = "formal_h"),
    "Renda (faixa)"    = list(d = par %>% filter(!is.na(renda_faixa_h)), y = "renda_faixa_h"),
    "Renda (faixa, ocupados)" = list(d = par %>% filter(ocupado_h %in% 1, !is.na(renda_faixa_h)), y = "renda_faixa_h"),
    "Renda (SM)"       = list(d = par %>% filter(!is.na(renda_faixa_h)), y = "renda_sm"),
    "Renda (SM, teto 15)" = list(d = par %>% filter(!is.na(renda_faixa_h)), y = "renda_sm15"))
  res <- bind_rows(lapply(names(des), function(k) {
    dd <- des[[k]]$d; y <- des[[k]]$y
    mod <- lm_robust(as.formula(paste(y, "~ tratado")), data = dd, weights = weights,
                     clusters = subclass)
    s <- summary(mod)$coefficients
    data.frame(Especificacao = rotulo_spec, Desfecho = k,
               ATT = s["tratado", "Estimate"], EP = s["tratado", "Std. Error"],
               IC_inf = s["tratado", "CI Lower"], IC_sup = s["tratado", "CI Upper"],
               p = s["tratado", "Pr(>|t|)"], N_modelo = nobs(mod),
               N_tratados_desfecho = sum(dd$tratado == 1),
               Media_tratados = weighted.mean(dd[[y]][dd$tratado == 1], dd$weights[dd$tratado == 1]),
               Media_controles = weighted.mean(dd[[y]][dd$tratado == 0], dd$weights[dd$tratado == 0]))
  }))
  res$Tratados_total <- nn["All", "Treated"]
  res$Tratados_pareados <- nn["Matched", "Treated"]
  res$Tratados_sem_par <- nn["Unmatched", "Treated"]
  res$Perc_sem_par <- nn["Unmatched", "Treated"] / nn["All", "Treated"]
  res$Controles_pareados <- nn["Matched", "Control"]
  res$N_estratos <- n_estratos
  res$L1_antes <- L1_antes
  res$L1_depois <- L1_depois
  sig <- res$p < 0.05
  res$NNT_NNH <- ifelse(sig, 1 / abs(res$ATT), NA_real_)
  res$Tipo <- ifelse(!sig, "n.s.", ifelse(res$ATT > 0, "NNT", "NNH"))
  res$NNT_IC_a <- ifelse(sig & sign(res$IC_inf) == sign(res$IC_sup), 1 / abs(res$IC_sup), NA_real_)
  res$NNT_IC_b <- ifelse(sig & sign(res$IC_inf) == sign(res$IC_sup), 1 / abs(res$IC_inf), NA_real_)
  res$NNT_IC_inf <- pmin(res$NNT_IC_a, res$NNT_IC_b); res$NNT_IC_sup <- pmax(res$NNT_IC_a, res$NNT_IC_b)
  res$NNT_IC_a <- NULL; res$NNT_IC_b <- NULL
  res[grepl("^Renda \\(SM", res$Desfecho), c("NNT_NNH", "NNT_IC_inf", "NNT_IC_sup")] <- NA
  res[grepl("^Renda", res$Desfecho), "Tipo"] <- "não se aplica"
  lb <- rbind(
    cbind(Especificacao = rotulo_spec, Desfecho = "Formalização",
          lee(par, par$formal_h, par$ocupado_h %in% 1 & !is.na(par$formal_h))),
    cbind(Especificacao = rotulo_spec, Desfecho = "Renda (faixa, ocupados)",
          lee(par, par$renda_faixa_h, par$ocupado_h %in% 1 & !is.na(par$renda_faixa_h))))
  list(res = res, lee = lb, par = par)
}

specs <- list(
  list(nome = "GO sem cor (principal)", reg = "GO", cor = FALSE, pesos = FALSE),
  list(nome = "GO com cor",            reg = "GO", cor = TRUE,  pesos = FALSE),
  list(nome = "GO pesos V1028",        reg = "GO", cor = FALSE, pesos = TRUE),
  list(nome = "CO sem cor",            reg = "CO", cor = FALSE, pesos = FALSE),
  list(nome = "BR sem cor",            reg = "BR", cor = FALSE, pesos = FALSE))
tipos <- list(Geral = NULL, "Capacitação" = "0-Capacitação", "Qualificação" = "1-Qualificação")

res3 <- list(); lee3 <- list(); par_principal <- NULL
for (sp in specs) for (tp in names(tipos)) {
  b <- base3
  if (!is.null(regioes[[sp$reg]])) b <- b %>% filter(tratado == 1 | uf_h %in% regioes[[sp$reg]])
  if (!is.null(tipos[[tp]])) b <- b %>% filter(tratado == 0 | tipo_turma_h == tipos[[tp]])
  r <- rodar_cem(b, sp$cor, sp$pesos, paste(sp$nome, "|", tp))
  r$res$Regiao <- sp$reg; r$res$Base <- tp
  res3[[length(res3) + 1]] <- r$res
  lee3[[length(lee3) + 1]] <- r$lee
  if (sp$nome == "GO sem cor (principal)" && tp == "Geral") par_principal <- r$par
  cat("CEM:", sp$nome, "|", tp, "concluído\n")
}
res3 <- bind_rows(res3)
guardar("E3_ATT_CEM", res3)
guardar("E3_Lee", bind_rows(lee3))
perda_go <- res3$Perc_sem_par[res3$Especificacao == "GO sem cor (principal) | Geral"][1]
guardar("E3_decisao_recorte", data.frame(
  Perc_sem_par_GO = perda_go,
  Recomendacao = ifelse(perda_go > 0.10, "Usar Centro-Oeste como principal", "Manter Goiás como principal")))

ipm <- function(d, rot) {
  comp <- c("MS (qualquer melhora)" = "mudanca_geral", "Transição para a ocupação" = "trabalho_mudanca",
            "Transição para a formalização" = "formal_mudanca", "Aumento de renda" = "renda_melhora")
  do.call(rbind, lapply(names(comp), function(k) {
    p <- mean(coalesce(d[[comp[k]]], 0))
    data.frame(Base = rot, Indicador = k, N = nrow(d), Proporcao = p, IPM = 1 / p)
  }))
}
guardar("E3_IPM", rbind(ipm(eg2, "Geral"),
                        ipm(eg2[eg2$tipo_turma == "0-Capacitação", ], "Capacitação"),
                        ipm(eg2[eg2$tipo_turma == "1-Qualificação", ], "Qualificação")))

# --- Complemento para os gráficos em Python ---
# Proporção de cor/raça não informada por ano da pesquisa com egressos.

comp[["Cor_nao_informada_ano"]] <- eg2 %>%
  group_by(Ano = ano_quest) %>%
  summarise(N = n(), Nao_informada = mean(cor == "Não informado")) %>%
  bind_rows(data.frame(Ano = NA, N = nrow(eg2), Nao_informada = mean(eg2$cor == "Não informado")))


# ==============================================================================
# 2. ESTATÍSTICAS DESCRITIVAS (ingressantes, egressos e controles pareados)
# ==============================================================================

desc_col <- function(d, w, rot) {
  w <- w / sum(w)
  wm <- function(x) sum(w * x, na.rm = TRUE) / sum(w[!is.na(x)])
  esc <- d$escolaridade_h
  data.frame(
    Variavel = c("Mulher", "Idade média", "Cor branca", "Cor não branca", "Cor não informada",
                 "Moradia urbana", paste("Escolaridade:", c("Sem instrucao", "Fundamental incompleto",
                                                            "Fundamental completo", "Medio incompleto", "Medio completo", "Superior incompleto",
                                                            "Superior completo")), "Ocupado no momento de referência", "Renda até 1 SM",
                 "Renda de 1 a 2 SM", "Renda acima de 2 SM"),
    Valor = c(wm(d$sexo_h == "Mulher"), wm(d$idade_h), wm(d$cor_h == "Branca"),
              wm(d$cor_h == "Não branca"), wm(d$cor_h == "Não informado"),
              wm(d$moradia_h == "Urbana"),
              sapply(c("Sem instrucao", "Fundamental incompleto", "Fundamental completo",
                       "Medio incompleto", "Medio completo", "Superior incompleto",
                       "Superior completo"), function(l) wm(esc == l)),
              wm(d$ocupado_h), wm(d$renda_faixa_h == 0), wm(d$renda_faixa_h == 1),
              wm(d$renda_faixa_h >= 2)),
    Grupo = rot)
}
ing <- se1 %>% transmute(
  sexo_h = ifelse(mulher == 1, "Mulher", "Homem"), idade_h = idade, cor_h = as.character(cor),
  moradia_h = as.character(moradia),
  escolaridade_h = c("Sem instrucao", "Fundamental incompleto", "Fundamental completo",
                     "Medio incompleto", "Medio completo", "Superior incompleto",
                     "Superior completo")[escolaridade + 1],
  ocupado_h = ocupado, renda_faixa_h = pmax(renda - 1, 0))
egd <- trat %>% mutate(ocupado_h = ifelse(ocupado_h %in% 1, 1, 0))
ctr <- par_principal[par_principal$tratado == 0, ] %>% mutate(ocupado_h = ifelse(ocupado_h %in% 1, 1, 0))
desc <- rbind(desc_col(ing, rep(1, nrow(ing)), "Ingressantes"),
              desc_col(egd, rep(1, nrow(egd)), "Egressos"),
              desc_col(ctr, ctr$weights, "Controles pareados (PNAD, GO)"))
guardar("T7_descritivos", tidyr::pivot_wider(desc, names_from = Grupo, values_from = Valor))

g1 <- se1 %>%
  mutate(Tipo = recode(as.character(tipo_turma), "0-Capacitação" = "Capacitação",
                       "1-Qualificação" = "Qualificação", "Tecnico/Superior" = "Técnico/Superior")) %>%
  group_by(Tipo) %>% summarise(Taxa = mean(exito), N = n())
p1 <- ggplot(g1, aes(x = Tipo, y = 100 * Taxa)) +
  geom_col(fill = "#1D6FA3", width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * Taxa)), vjust = -0.4, family = "serif") +
  labs(x = NULL, y = "Taxa de êxito (%)") + ylim(0, 100) +
  theme_minimal(base_size = 12, base_family = "serif")
ggsave(file.path(graf_dir, "T7_exito_por_tipo.png"), p1, width = 7, height = 4.5, dpi = 300, bg = "white")

g2 <- bind_rows(
  data.frame(Momento = "Ingresso", Situacao = as.character(eg2$ocupacao2)),
  data.frame(Momento = "Pesquisa com egressos", Situacao = as.character(eg2$ocupacao2E))) %>%
  mutate(Situacao = recode(Situacao, "Desocupação" = "Desocupado"),
         Momento = factor(Momento, levels = c("Ingresso", "Pesquisa com egressos"))) %>%
  count(Momento, Situacao) %>% group_by(Momento) %>% mutate(p = n / sum(n))
p2 <- ggplot(g2, aes(x = Situacao, y = 100 * p, fill = Momento)) +
  geom_col(position = position_dodge(0.7), width = 0.65) +
  geom_text(aes(label = sprintf("%.1f%%", 100 * p)), position = position_dodge(0.7),
            vjust = -0.4, size = 3.4, family = "serif") +
  scale_fill_manual(values = c("#9EC5E0", "#1D6FA3"), name = NULL) +
  labs(x = NULL, y = "Egressos (%)") +
  theme_minimal(base_size = 12, base_family = "serif") + theme(legend.position = "bottom")
ggsave(file.path(graf_dir, "T7_situacao_trabalho.png"), p2, width = 7, height = 4.5, dpi = 300, bg = "white")

fx <- c("Nenhuma", "Até 1 SM", "1 a 2 SM", "2 a 5 SM", "5 a 7 SM", "7 a 10 SM", "Mais de 10 SM")
g3 <- bind_rows(
  data.frame(Momento = "Ingresso", Faixa = fx[eg2$renda + 1]),
  data.frame(Momento = "Pesquisa com egressos", Faixa = fx[eg2$rendaE_n + 1])) %>%
  filter(!is.na(Faixa)) %>%
  mutate(Faixa = factor(Faixa, levels = fx),
         Momento = factor(Momento, levels = c("Ingresso", "Pesquisa com egressos"))) %>%
  count(Momento, Faixa) %>% group_by(Momento) %>% mutate(p = n / sum(n))
p3 <- ggplot(g3, aes(x = Faixa, y = 100 * p, fill = Momento)) +
  geom_col(position = position_dodge(0.7), width = 0.65) +
  scale_fill_manual(values = c("#9EC5E0", "#1D6FA3"), name = NULL) +
  labs(x = NULL, y = "Egressos (%)") +
  theme_minimal(base_size = 12, base_family = "serif") +
  theme(legend.position = "bottom", axis.text.x = element_text(angle = 20, hjust = 1))
ggsave(file.path(graf_dir, "T7_faixas_renda.png"), p3, width = 7, height = 4.5, dpi = 300, bg = "white")

# --- Complemento para os gráficos em Python ---
# Distribuição por categoria (ingressantes, egressos e controles pareados)
# e matrizes de transição para os gráficos aluviais.

cat_ing <- categorias(se1)
cat_eg  <- categorias(eg2)
ctr_pp  <- par_principal[par_principal$tratado == 0, ]
cat_ctr <- data.frame(
  Sexo = ctr_pp$sexo_h,
  `Faixa etária` = faixa_idade(ctr_pp$idade_h),
  `Cor/raça` = ctr_pp$cor_h,
  Escolaridade = recode(ctr_pp$escolaridade_h, "Sem instrucao" = "Sem instrução",
                        "Medio incompleto" = "Médio incompleto", "Medio completo" = "Médio completo"),
  Moradia = ctr_pp$moradia_h,
  check.names = FALSE, stringsAsFactors = FALSE)

comp[["Dist_categorias"]] <- rbind(
  dist_cat(cat_ing, "Ingressantes"),
  dist_cat(cat_eg, "Egressos"),
  dist_cat(cat_ctr, "Controles pareados (PNAD, GO)", ctr_pp$weights))

ocu_in <- recode(as.character(eg2$ocupacao2), "Desocupação" = "Desocupado")
ocu_eg <- recode(as.character(eg2$ocupacao2E), "Desocupação" = "Desocupado")
comp[["Aluvial_ocupacao"]] <- as.data.frame(table(Ingresso = ocu_in, Egresso = ocu_eg),
                                            stringsAsFactors = FALSE)
comp[["Aluvial_renda"]] <- as.data.frame(table(Ingresso = faixa5(eg2$renda),
                                               Egresso = faixa5(eg2$rendaE_n)),
                                         stringsAsFactors = FALSE)

# ==============================================================================

exportar(saidas, "resultados_tese_2026-11.xlsx")
exportar(comp, "complemento_graficos_2026-11.xlsx")
writeLines(capture.output(sessionInfo()), file.path(saida_dir, "sessionInfo.txt"))



# ##############################################################################
# 3. RENDA DOMICILIAR
# ##############################################################################

# ==============================================================================
# Etapa 3 com renda DOMICILIAR (caminho A)
#
# Refaz o pareamento CEM comparando a faixa de renda declarada pelos egressos
# com a renda domiciliar do trabalho na PNAD Contínua (soma da VD4020 de todos
# os moradores do domicílio). Calcula duas versões:
#   - total do domicílio (todas as especificações e amostras);
#   - per capita (só a especificação principal, Goiás sem cor/raça).
#
# Diferença em relação ao script principal: a faixa "Nenhum" dos egressos deixa
# de ser descartada e vira a categoria 0 (sem renda), comparada aos domicílios
# da PNAD sem nenhuma renda do trabalho. Escala: 0 = sem renda, 1 = até 1 SM,
# 2 = 1 a 2, 3 = 2 a 5, 4 = 5 a 7, 5 = 7 a 10, 6 = mais de 10 SM.
#
# Não altera o resultados_tese_2026-11.xlsx: grava um arquivo à parte,
# resultados_renda_domiciliar.xlsx, na mesma pasta de resultados.
# ==============================================================================


# Controles com a renda domiciliar do trabalho (escala 0 a 6), do 01_tratamento.R
ctrl_d <- pnad$ctrl %>% filter(ano_h %in% anos) %>% select(-renda_faixa_h)

# Egressos: faixa declarada na pesquisa, com "Nenhum" = 0 (escala 0 a 6).
# trat foi criado a partir de eg2 com transmute, então as linhas estão na mesma ordem.
stopifnot(nrow(trat) == nrow(eg2))
trat_d <- trat %>% mutate(faixa_total = eg2$rendaE_n, faixa_pc = eg2$rendaE_n)

# Pontos médios em salários mínimos para a escala 0 a 6 (sobrescreve os da sessão)
pm   <- c(0, 0.5, 1.5, 3.5, 6, 8.5, 12)
pm15 <- c(0, 0.5, 1.5, 3.5, 6, 8.5, 15)

base_dom <- function(versao) {
  bind_rows(trat_d, ctrl_d) %>%
    mutate(renda_faixa_h = .data[[versao]]) %>%
    select(-faixa_total, -faixa_pc) %>%
    filter(if_all(all_of(covs), ~ !is.na(.)))
}

rodar_versao <- function(versao, rotulo, so_principal) {
  b0 <- base_dom(versao)
  res <- list(); lb <- list(); desc <- list()
  for (sp in specs) {
    if (so_principal && sp$nome != "GO sem cor (principal)") next
    for (tp in names(tipos)) {
      b <- b0
      if (!is.null(regioes[[sp$reg]])) b <- b %>% filter(tratado == 1 | uf_h %in% regioes[[sp$reg]])
      if (!is.null(tipos[[tp]])) b <- b %>% filter(tratado == 0 | tipo_turma_h == tipos[[tp]])
      r <- rodar_cem(b, sp$cor, sp$pesos, paste(sp$nome, "|", tp))
      r$res$Regiao <- sp$reg; r$res$Base <- tp; r$res$Renda <- rotulo
      r$lee$Renda <- rotulo
      res[[length(res) + 1]] <- r$res
      lb[[length(lb) + 1]] <- r$lee
      if (sp$nome == "GO sem cor (principal)") {
        pp <- r$par %>% filter(!is.na(renda_faixa_h))
        desc[[length(desc) + 1]] <- pp %>%
          group_by(Grupo = ifelse(tratado == 1, "Egressos", "Controles pareados"),
                   Faixa = c("Sem renda", "Até 1 SM", "1 a 2 SM", "2 a 5 SM", "5 a 7 SM",
                             "7 a 10 SM", "Mais de 10 SM")[renda_faixa_h + 1]) %>%
          summarise(Peso = sum(weights), .groups = "drop") %>%
          group_by(Grupo) %>% mutate(Proporcao = Peso / sum(Peso)) %>% ungroup() %>%
          mutate(Base = tp, Renda = rotulo)
      }
      cat("CEM renda", rotulo, ":", sp$nome, "|", tp, "concluído\n")
    }
  }
  list(res = bind_rows(res), lee = bind_rows(lb), desc = bind_rows(desc))
}

v_total <- rodar_versao("faixa_total", "Domiciliar total", so_principal = FALSE)
v_pc    <- rodar_versao("faixa_pc", "Domiciliar per capita", so_principal = TRUE)

wb_d <- createWorkbook()
for (nm in c("ATT_dom_total", "Lee_dom_total", "Dist_dom_total",
             "ATT_dom_pc", "Lee_dom_pc", "Dist_dom_pc")) addWorksheet(wb_d, nm)
writeData(wb_d, "ATT_dom_total", v_total$res)
writeData(wb_d, "Lee_dom_total", v_total$lee)
writeData(wb_d, "Dist_dom_total", v_total$desc)
writeData(wb_d, "ATT_dom_pc", v_pc$res)
writeData(wb_d, "Lee_dom_pc", v_pc$lee)
writeData(wb_d, "Dist_dom_pc", v_pc$desc)
saveWorkbook(wb_d, file.path(saida_dir, "resultados_renda_domiciliar.xlsx"), overwrite = TRUE)
cat("\nGravado:", file.path(saida_dir, "resultados_renda_domiciliar.xlsx"), "\n")

# ##############################################################################
# 4. DIFERENÇA EM DIFERENÇAS DA OCUPAÇÃO
# ##############################################################################

# ==============================================================================
# Etapa 3: diferença em diferenças para a ocupação (teste de robustez, seção 7.1)
#
# Usa os MESMOS egressos nas duas pontas:
#   - ingresso: situação de trabalho declarada no SIGA (ocupacao2), pareada com
#     controles da PNAD Contínua do ano de ingresso;
#   - saída: situação na pesquisa com egressos (ocupacao2E), pareada com
#     controles da PNAD Contínua do ano da pesquisa.
# Só entram os egressos pareados nos dois momentos (suporte comum), e os dois
# CEMs usam as mesmas variáveis e os mesmos cortes da especificação principal
# (Goiás, sem cor/raça).
#
# Efeito = coeficiente da interação em  y ~ tratado * periodo  (base empilhada,
# pesos do CEM, erros agrupados por estrato). Cada egresso fica no cluster do
# seu estrato de ingresso nas duas linhas, para que as duas observações da
# mesma pessoa não sejam tratadas como independentes.
#
# Desfechos:
#   - Ocupação entre todos (inativo conta como não ocupado);
#   - Participação na força de trabalho;
#   - Ocupação entre a força de trabalho (definição do ATT principal).
#
# Extra: o pareamento de ingresso também é feito com todos os ingressantes da
# base do êxito (se1). A diferença entre a distância dos ingressantes para a
# PNAD e a dos egressos para a PNAD, no ingresso, mede a seleção de quem conclui.
#
# Grava resultados_did_ocupacao.xlsx na pasta de resultados.
# ==============================================================================


LIMIAR <- 0.03   # +3 p.p., teto das estimativas observacionais do Pronatec

esc_h <- c("Sem instrucao", "Fundamental incompleto", "Fundamental completo",
           "Medio incompleto", "Medio completo", "Superior incompleto", "Superior completo")

desfechos <- c("Ocupação (todos)"               = "ocup_todos",
               "Participação na força de trabalho" = "ft",
               "Ocupação (força de trabalho)"   = "ocup_ft")

# A partir da situação em texto, cria os três desfechos.
codifica_sit <- function(d) {
  d %>%
    filter(sit %in% c("Ocupado", "Desocupação", "Inativo")) %>%
    mutate(ocup_todos = as.integer(sit == "Ocupado"),
           ft         = as.integer(sit != "Inativo"),
           ocup_ft    = ifelse(sit == "Inativo", NA_integer_, as.integer(sit == "Ocupado")))
}

# ------------------------------------------------------------------------------
# 4.1 Controles da PNAD (Goiás), com todos os anos de ingresso e de pesquisa
# ------------------------------------------------------------------------------

# Controles da PNAD de todos os anos (ingresso e pesquisa), do 01_tratamento.R
ctrl <- pnad$ctrl

ctrl_go <- ctrl %>%
  filter(uf_h == "Goiás") %>%
  mutate(sit = case_when(ocupado_h %in% 1 ~ "Ocupado",
                         ocupado_h %in% 0 ~ "Desocupação",
                         !forca_trabalho ~ "Inativo",
                         TRUE ~ NA_character_)) %>%
  select(tratado, id_registro, sexo_h, moradia_h, escolaridade_h, idade_h, ano_h,
         tipo_turma_h, sit) %>%
  codifica_sit()

# ------------------------------------------------------------------------------
# 4.2 Egressos no ingresso e na saída; ingressantes (base do êxito) no ingresso
# ------------------------------------------------------------------------------

# idade em eg2 é a idade na pesquisa com egressos; no ingresso, desconta-se o
# tempo entre o ano de ingresso e o ano da pesquisa. A escolaridade disponível
# é uma só e é usada nos dois momentos.
base_eg <- eg2 %>%
  transmute(tratado = 1L, id_registro = as.character(id_alunos),
            sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
            moradia_h = as.character(moradia),
            escolaridade_h = esc_h[escolaridade + 1],
            tipo_turma_h = as.character(tipo_turma),
            idade_sai = idade, idade_ing = idade - (ano_quest - ano_ingresso),
            ano_sai = as.character(ano_quest), ano_ing = as.character(ano_ingresso),
            sit_sai = as.character(ocupacao2E), sit_ing = as.character(ocupacao2))

trat_ing <- base_eg %>%
  transmute(tratado, id_registro, sexo_h, moradia_h, escolaridade_h, tipo_turma_h,
            idade_h = idade_ing, ano_h = ano_ing, sit = sit_ing) %>%
  codifica_sit()

trat_sai <- base_eg %>%
  transmute(tratado, id_registro, sexo_h, moradia_h, escolaridade_h, tipo_turma_h,
            idade_h = idade_sai, ano_h = ano_sai, sit = sit_sai) %>%
  codifica_sit()

trat_todos_ing <- se1 %>%
  filter(sexo %in% c(0, 1), !is.na(escolaridade), !is.na(idade)) %>%
  transmute(tratado = 1L, id_registro = paste0("ing_", row_number()),
            sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
            moradia_h = as.character(moradia),
            escolaridade_h = esc_h[escolaridade + 1],
            tipo_turma_h = as.character(tipo_turma),
            idade_h = idade, ano_h = as.character(ano_ingresso),
            sit = as.character(ocupacao2)) %>%
  codifica_sit()

# ------------------------------------------------------------------------------
# 4.3 Funções
# ------------------------------------------------------------------------------

covs_did <- c("sexo_h", "moradia_h", "escolaridade_h", "idade_h", "ano_h")

cem_did <- function(base) {
  base <- base %>% filter(if_all(all_of(covs_did), ~ !is.na(.)), idade_h >= 16, idade_h <= 100)
  m <- matchit(tratado ~ sexo_h + moradia_h + escolaridade_h + idade_h + ano_h,
               data = base, method = "cem", cutpoints = list(idade_h = cortes_idade))
  match.data(m)
}

filtra_tipo <- function(d, tp) if (is.null(tp)) d else d %>% filter(tratado == 0 | tipo_turma_h == tp)

att_simples <- function(par, y) {
  d <- par[!is.na(par[[y]]), ]
  m <- lm_robust(as.formula(paste(y, "~ tratado")), data = d, weights = weights, clusters = subclass)
  s <- summary(m)$coefficients
  data.frame(Est = s["tratado", "Estimate"], IC_inf = s["tratado", "CI Lower"],
             IC_sup = s["tratado", "CI Upper"], p = s["tratado", "Pr(>|t|)"],
             Media_tratados = weighted.mean(d[[y]][d$tratado == 1], d$weights[d$tratado == 1]),
             Media_controles = weighted.mean(d[[y]][d$tratado == 0], d$weights[d$tratado == 0]),
             N_tratados = sum(d$tratado == 1))
}

tipos_did <- list(Geral = NULL, "Capacitação" = "0-Capacitação", "Qualificação" = "1-Qualificação")

# ------------------------------------------------------------------------------
# 4.4 Diferença em diferenças por tipo de curso
# ------------------------------------------------------------------------------

res_did <- list(); res_sel <- list(); res_amostra <- list()

for (tp in names(tipos_did)) {
  b_ing <- filtra_tipo(bind_rows(trat_ing, ctrl_go), tipos_did[[tp]])
  b_sai <- filtra_tipo(bind_rows(trat_sai, ctrl_go), tipos_did[[tp]])

  # primeira rodada só para achar o suporte comum
  p_ing0 <- cem_did(b_ing); p_sai0 <- cem_did(b_sai)
  comuns <- intersect(p_ing0$id_registro[p_ing0$tratado == 1],
                      p_sai0$id_registro[p_sai0$tratado == 1])

  # segunda rodada só com os egressos pareados nos dois momentos
  p_ing <- cem_did(b_ing %>% filter(tratado == 0 | id_registro %in% comuns))
  p_sai <- cem_did(b_sai %>% filter(tratado == 0 | id_registro %in% comuns))

  res_amostra[[tp]] <- data.frame(
    Base = tp,
    Egressos_com_situacao_nos_dois_momentos = length(intersect(filtra_tipo(trat_ing, tipos_did[[tp]])$id_registro,
                                                               trat_sai$id_registro)),
    Pareados_no_ingresso = sum(p_ing0$tratado == 1),
    Pareados_na_saida = sum(p_sai0$tratado == 1),
    Pareados_nos_dois = length(comuns),
    Controles_ingresso = sum(p_ing$tratado == 0),
    Controles_saida = sum(p_sai$tratado == 0))

  # clusters: estrato do ingresso para o egresso nas duas linhas
  est_ing <- setNames(paste0("P0_", p_ing$subclass[p_ing$tratado == 1]),
                      p_ing$id_registro[p_ing$tratado == 1])
  cols <- c("id_registro", "tratado", "weights", "subclass", unname(desfechos))
  pil <- bind_rows(
    p_ing[, cols] %>% mutate(periodo = 0L, cl = paste0("P0_", subclass)),
    p_sai[, cols] %>% mutate(periodo = 1L, cl = paste0("P1_", subclass))) %>%
    mutate(cl = ifelse(tratado == 1, unname(est_ing[id_registro]), cl))

  for (k in names(desfechos)) {
    y <- desfechos[[k]]
    d <- pil[!is.na(pil[[y]]), ]
    m <- lm_robust(as.formula(paste(y, "~ tratado * periodo")), data = d,
                   weights = weights, clusters = cl)
    s <- summary(m)$coefficients
    a_ing <- att_simples(p_ing, y); a_sai <- att_simples(p_sai, y)
    res_did[[length(res_did) + 1]] <- data.frame(
      Base = tp, Desfecho = k,
      Media_egressos_ingresso = a_ing$Media_tratados, Media_controles_ingresso = a_ing$Media_controles,
      Media_egressos_saida = a_sai$Media_tratados, Media_controles_saida = a_sai$Media_controles,
      ATT_ingresso = a_ing$Est, ATT_ingresso_IC_inf = a_ing$IC_inf, ATT_ingresso_IC_sup = a_ing$IC_sup,
      ATT_saida = a_sai$Est, ATT_saida_IC_inf = a_sai$IC_inf, ATT_saida_IC_sup = a_sai$IC_sup,
      DiD = s["tratado:periodo", "Estimate"], DiD_EP = s["tratado:periodo", "Std. Error"],
      DiD_IC_inf = s["tratado:periodo", "CI Lower"], DiD_IC_sup = s["tratado:periodo", "CI Upper"],
      DiD_p = s["tratado:periodo", "Pr(>|t|)"],
      N_egressos = length(unique(d$id_registro[d$tratado == 1])), N_modelo = nobs(m))
  }

  # extra: seleção de quem conclui, no ingresso
  p_todos <- cem_did(filtra_tipo(bind_rows(trat_todos_ing, ctrl_go), tipos_did[[tp]]))
  for (k in names(desfechos)) {
    y <- desfechos[[k]]
    a_t <- att_simples(p_todos, y); a_e <- att_simples(p_ing, y)
    res_sel[[length(res_sel) + 1]] <- data.frame(
      Base = tp, Desfecho = k,
      ATT_ingressantes = a_t$Est, ATT_ingressantes_IC_inf = a_t$IC_inf, ATT_ingressantes_IC_sup = a_t$IC_sup,
      N_ingressantes = a_t$N_tratados,
      ATT_egressos = a_e$Est, ATT_egressos_IC_inf = a_e$IC_inf, ATT_egressos_IC_sup = a_e$IC_sup,
      N_egressos = a_e$N_tratados,
      Selecao = a_e$Est - a_t$Est)
  }
  cat("DiD:", tp, "concluído\n")
}

res_did <- bind_rows(res_did); res_sel <- bind_rows(res_sel); res_amostra <- bind_rows(res_amostra)

# ------------------------------------------------------------------------------
# 4.5 Limites para a H2b (ocupação): ATT na saída (inferior) e DiD (superior)
# ------------------------------------------------------------------------------

res_lim <- res_did %>%
  filter(Desfecho %in% c("Ocupação (todos)", "Ocupação (força de trabalho)")) %>%
  transmute(Base, Desfecho, ATT_saida, DiD,
            Inferior = pmin(ATT_saida, DiD), Superior = pmax(ATT_saida, DiD),
            Veredicto_H2b = case_when(Superior <= LIMIAR ~ "Sustentada pelos dados",
                                      Inferior > LIMIAR ~ "Contrariada pelos dados",
                                      TRUE ~ "Inconclusiva"))

# ------------------------------------------------------------------------------
# 4.6 Gravação
# ------------------------------------------------------------------------------

wb_did <- createWorkbook()
for (nm in c("DiD", "Limites_H2b", "Selecao_conclusao", "Amostra")) addWorksheet(wb_did, nm)
writeData(wb_did, "DiD", res_did)
writeData(wb_did, "Limites_H2b", res_lim)
writeData(wb_did, "Selecao_conclusao", res_sel)
writeData(wb_did, "Amostra", res_amostra)
saveWorkbook(wb_did, file.path(saida_dir, "resultados_did_ocupacao.xlsx"), overwrite = TRUE)
cat("\nGravado:", file.path(saida_dir, "resultados_did_ocupacao.xlsx"), "\n")

print(res_did %>% select(Base, Desfecho, ATT_ingresso, ATT_saida, DiD, DiD_IC_inf, DiD_IC_sup, DiD_p) %>%
        mutate(across(where(is.numeric), ~ round(., 3))))
print(res_lim %>% mutate(across(where(is.numeric), ~ round(., 3))))

# ##############################################################################
# 5. PAINEL DA PNAD CONTÍNUA: OCUPAÇÃO
# ##############################################################################

# ==============================================================================
# Etapa 3: contrafactual da ocupação com o painel da PNAD Contínua
#
# Objetivo: descontar a mudança espontânea de situação ocupacional (por exemplo,
# a recolocação de quem estava desocupado), que a diferença em diferenças com
# cortes transversais da PNAD não capta.
#
# Desenho:
#   1. Usa os pares do painel trimestral da PNAD Contínua (2022T1 a 2024T4)
#      montados no 01_tratamento.R.
#   2. Com os pares (trimestre t, trimestre t + k), k = 1 a 4, estima a
#      probabilidade de estar ocupado (e de estar na força de trabalho) em t + k
#      condicional à situação em t (ocupado, desocupado, inativo), ao intervalo k,
#      ao sexo, à faixa etária, à escolaridade, à moradia e ao ano de t.
#   3. Para cada egresso, prevê essa probabilidade com a situação declarada no
#      ingresso (SIGA), o perfil no ingresso e o intervalo entre a matrícula e a
#      pesquisa com egressos, em trimestres (limitado a 1 a 4).
#   4. Efeito = proporção observada de ocupados na pesquisa com egressos menos a
#      média das probabilidades contrafactuais. IC por bootstrap (reamostragem
#      de UPAs na PNAD e de egressos).
#
# Recortes: Goiás (principal) e Centro-Oeste (robustez, mais observações).
# A exclusão de quem fez curso técnico ou de qualificação não é aplicada aqui,
# porque essas perguntas só existem na entrevista anual.
#
# Grava resultados_painel_pnad.xlsx na pasta de resultados.
# ==============================================================================


set.seed(20261204)
B_BOOT <- 100                       # repetições do bootstrap
RODAR_CO <- FALSE                   # TRUE para rodar também o Centro-Oeste
# A base não tem a data da pesquisa com egressos nem a da conclusão ("data" é a
# do questionário socioeconômico, próxima da matrícula). Como a pesquisa ocorre
# de 3 a 6 meses após a conclusão, o intervalo ingresso-pesquisa é tratado por
# cenários, com o mesmo k (em trimestres) para todos os egressos.
K_CENARIOS <- c(2, 3, 4)
UF_CO <- c(50, 51, 52, 53)          # MS, MT, GO, DF
SITS <- c("Ocupado", "Desocupação", "Inativo")

pares_pnad <- carregar("pnad_painel")
pares <- pares_pnad %>% mutate(sit0 = factor(sit0_3, levels = SITS))

# ------------------------------------------------------------------------------
# 5.1 Egressos: situação e perfil no ingresso, intervalo em trimestres
# ------------------------------------------------------------------------------

eg_p <- eg2 %>%
  transmute(
    id_registro = as.character(id_alunos),
    tipo = recode(as.character(tipo_turma), "0-Capacitação" = "Capacitação",
                  "1-Qualificação" = "Qualificação"),
    sit0 = factor(as.character(ocupacao2), levels = SITS),
    sit_saida = as.character(ocupacao2E),
    dias = as.numeric(as.Date(data) - as.Date(data_matricula)),
    k_bruto = dias / 91.31,
    k = pmin(pmax(round(k_bruto), 1), 4), k_f = factor(k, levels = 1:4),
    idade0 = idade - (ano_quest - ano_ingresso), faixa = faixa(idade0),
    sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
    moradia_h = as.character(moradia),
    esc4 = esc4(escolaridade + 1),
    ano0 = as.character(ano_ingresso),
    ocup_obs = as.integer(sit_saida == "Ocupado"),
    ft_obs = as.integer(sit_saida != "Inativo")) %>%
  filter(!is.na(sit0), sit_saida %in% SITS, !is.na(faixa), !is.na(esc4), !is.na(k))

intervalo <- data.frame(
  Egressos = nrow(eg_p),
  Dias_mediana = median(eg_p$dias, na.rm = TRUE),
  Dias_p25 = quantile(eg_p$dias, 0.25, na.rm = TRUE),
  Dias_p75 = quantile(eg_p$dias, 0.75, na.rm = TRUE),
  Perc_acima_de_4_trimestres = mean(eg_p$k_bruto > 4.5, na.rm = TRUE),
  Perc_abaixo_de_1_trimestre = mean(eg_p$k_bruto < 0.5, na.rm = TRUE))
dist_k <- as.data.frame(table(Trimestres = eg_p$k))

# ------------------------------------------------------------------------------
# 5.2 Modelo contrafactual e efeito
# ------------------------------------------------------------------------------

form <- function(y) as.formula(paste(y, "~ sit0 * (k_f + sexo_h + faixa + esc4 + moradia_h + ano0)"))

preve <- function(pp, eg, y) {
  m <- suppressWarnings(glm(form(y), data = pp, family = quasibinomial(), weights = w))
  tryCatch(predict(m, newdata = eg, type = "response"), error = function(e) rep(NA_real_, nrow(eg)))
}

desfechos_p <- c("Ocupação (todos)" = "ocup1", "Participação na força de trabalho" = "ft1")
obs_de <- c(ocup1 = "ocup_obs", ft1 = "ft_obs")
bases_p <- list(Geral = NULL, "Capacitação" = "Capacitação", "Qualificação" = "Qualificação")
recortes <- if (RODAR_CO) list(GO = 52, CO = UF_CO) else list(GO = 52)

res_ef <- list(); res_sit <- list(); res_trans <- list(); res_n <- list()
eg_base <- eg_p

for (kc in K_CENARIOS) {
eg_p <- eg_base %>% mutate(k = kc, k_f = factor(kc, levels = 1:4))
cen <- paste0("k = ", kc, " trimestres")
for (rc in names(recortes)) {
  pp <- pares %>% filter(uf %in% recortes[[rc]])

  res_n[[rc]] <- pp %>% count(sit0, k, name = "Pares") %>% mutate(Recorte = rc)
  res_trans[[rc]] <- pp %>% group_by(sit0, k) %>%
    summarise(P_ocupado = weighted.mean(ocup1, w), P_forca_trabalho = weighted.mean(ft1, w),
              Pares = n(), .groups = "drop") %>% mutate(Recorte = rc)

  for (y in desfechos_p) {
    pred <- preve(pp, eg_p, y)
    eg_y <- eg_p %>% mutate(pred = pred, obs = .data[[obs_de[[y]]]])

    # bootstrap: reamostra UPAs da PNAD e egressos
    idx_upa <- split(seq_len(nrow(pp)), pp$upa)
    boot <- replicate(B_BOOT, {
      u <- sample(length(idx_upa), length(idx_upa), replace = TRUE)
      pb <- pp[unlist(idx_upa[u], use.names = FALSE), ]
      ib <- sample(nrow(eg_p), replace = TRUE)
      pr <- preve(pb, eg_p[ib, ], y)
      sapply(names(bases_p), function(b) {
        sel <- if (is.null(bases_p[[b]])) rep(TRUE, length(ib)) else eg_p$tipo[ib] == bases_p[[b]]
        mean(eg_y$obs[ib][sel]) - mean(pr[sel], na.rm = TRUE)
      })
    })

    for (b in names(bases_p)) {
      d <- if (is.null(bases_p[[b]])) eg_y else eg_y %>% filter(tipo == bases_p[[b]])
      ef <- mean(d$obs) - mean(d$pred, na.rm = TRUE)
      bt <- boot[b, ]
      res_ef[[length(res_ef) + 1]] <- data.frame(
        Cenario = cen, Recorte = rc, Base = b, Desfecho = names(desfechos_p)[desfechos_p == y],
        Observado = mean(d$obs), Contrafactual = mean(d$pred, na.rm = TRUE), Efeito = ef,
        IC_inf = quantile(bt, 0.025, na.rm = TRUE), IC_sup = quantile(bt, 0.975, na.rm = TRUE),
        EP_boot = sd(bt, na.rm = TRUE), Boot_validos = sum(!is.na(bt)), N_egressos = nrow(d),
        Veredicto_H2b = if (y == "ocup1") {
          if (quantile(bt, 0.975, na.rm = TRUE) <= 0.03) "Sustentada pelos dados"
          else if (quantile(bt, 0.025, na.rm = TRUE) > 0.03) "Contrariada pelos dados"
          else "Inconclusiva"
        } else NA_character_)
      res_sit[[length(res_sit) + 1]] <- d %>% group_by(Situacao_ingresso = sit0) %>%
        summarise(N = n(), Observado = mean(obs), Contrafactual = mean(pred, na.rm = TRUE),
                  Diferenca = Observado - Contrafactual, .groups = "drop") %>%
        mutate(Cenario = cen, Recorte = rc, Base = b, Desfecho = names(desfechos_p)[desfechos_p == y], .before = 1)
    }
    cat("Painel:", cen, "|", rc, "|", y, "concluído\n")
  }
}
}
eg_p <- eg_base

res_ef <- bind_rows(res_ef); rownames(res_ef) <- NULL
res_sit <- bind_rows(res_sit); res_trans <- bind_rows(res_trans); res_n <- bind_rows(res_n)

# ------------------------------------------------------------------------------
# 5.3 Gravação
# ------------------------------------------------------------------------------

wb_p <- createWorkbook()
abas <- list(Efeito = res_ef, Por_situacao_ingresso = res_sit, Transicoes_PNAD = res_trans,
             Pares_PNAD = res_n, Intervalo_egressos = intervalo, Distribuicao_k = dist_k)
for (nm in names(abas)) { addWorksheet(wb_p, nm); writeData(wb_p, nm, abas[[nm]]) }
saveWorkbook(wb_p, file.path(saida_dir, "resultados_painel_pnad.xlsx"), overwrite = TRUE)
cat("\nGravado:", file.path(saida_dir, "resultados_painel_pnad.xlsx"), "\n")

r3 <- function(d) d %>% mutate(across(where(is.numeric), ~ round(., 3)))
print(r3(res_ef))
print(r3(res_sit %>% filter(Base == "Geral")))



# ##############################################################################
# 6. PAINEL DA PNAD CONTÍNUA: FORMALIZAÇÃO
# ##############################################################################
# Mesmo desenho da parte 5, com a situação inicial em quatro grupos (formal,
# informal, desocupado, inativo) e dois desfechos: formalização entre todos e
# formalização entre os ocupados (comparável ao ATT; é a usada no veredicto da H2b).

set.seed(20261204)                  # mesma semente da parte 5 (bootstrap)
SITS <- c("Formal", "Informal", "Desocupação", "Inativo")
pares <- pares_pnad %>% mutate(sit0 = factor(sit0_4, levels = SITS))
# ------------------------------------------------------------------------------
# 6.1 Egressos: situação e perfil no ingresso, intervalo em trimestres
# ------------------------------------------------------------------------------

# Situação no ingresso com a resposta original da Q11 (formal x informal), ligada
# no 01_tratamento.R (situacao_ingresso4).
eg_p <- eg2 %>%
  transmute(
    id_registro = as.character(id_alunos),
    tipo = recode(as.character(tipo_turma), "0-Capacitação" = "Capacitação",
                  "1-Qualificação" = "Qualificação"),
    sit0 = factor(situacao_ingresso4, levels = SITS),
    sit_saida = as.character(ocupacao2E),
    formal_saida_h = case_when(
      ocupacaoE %in% c("Empregado(a) com carteira", "Servidor(a) público(a)") ~ 1L,
      ocupacaoE %in% c("Empregado(a) sem carteira", "Freelancer/Trabalho eventual",
                       "Trabalhador PJ", "Estagiário/Jovem aprendiz") ~ 0L,
      TRUE ~ NA_integer_),
    dias = as.numeric(as.Date(data) - as.Date(data_matricula)),
    k_bruto = dias / 91.31,
    k = pmin(pmax(round(k_bruto), 1), 4), k_f = factor(k, levels = 1:4),
    idade0 = idade - (ano_quest - ano_ingresso), faixa = faixa(idade0),
    sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
    moradia_h = as.character(moradia),
    esc4 = esc4(escolaridade + 1),
    ano0 = as.character(ano_ingresso),
    f_todos_obs = as.integer(formal_saida_h %in% 1),
    f_ocup_obs = ifelse(sit_saida == "Ocupado", formal_saida_h, NA_integer_)) %>%
  filter(!is.na(sit0), sit_saida %in% c("Ocupado", "Desocupação", "Inativo"), !is.na(faixa), !is.na(esc4), !is.na(k))

intervalo <- data.frame(
  Egressos = nrow(eg_p),
  Dias_mediana = median(eg_p$dias, na.rm = TRUE),
  Dias_p25 = quantile(eg_p$dias, 0.25, na.rm = TRUE),
  Dias_p75 = quantile(eg_p$dias, 0.75, na.rm = TRUE),
  Perc_acima_de_4_trimestres = mean(eg_p$k_bruto > 4.5, na.rm = TRUE),
  Perc_abaixo_de_1_trimestre = mean(eg_p$k_bruto < 0.5, na.rm = TRUE))
dist_k <- as.data.frame(table(Trimestres = eg_p$k))

# ------------------------------------------------------------------------------
# 6.2 Modelo contrafactual e efeito
# ------------------------------------------------------------------------------

form <- function(y) as.formula(paste(y, "~ sit0 * (k_f + sexo_h + faixa + esc4 + moradia_h + ano0)"))

preve <- function(pp, eg, y) {
  m <- suppressWarnings(glm(form(y), data = pp, family = quasibinomial(), weights = w))
  tryCatch(predict(m, newdata = eg, type = "response"), error = function(e) rep(NA_real_, nrow(eg)))
}

desfechos_p <- c("Formalização (todos)" = "f_todos", "Formalização (ocupados)" = "f_ocup")
obs_de <- c(f_todos = "f_todos_obs", f_ocup = "f_ocup_obs")
bases_p <- list(Geral = NULL, "Capacitação" = "Capacitação", "Qualificação" = "Qualificação")
recortes <- if (RODAR_CO) list(GO = 52, CO = UF_CO) else list(GO = 52)

res_ef <- list(); res_sit <- list(); res_trans <- list(); res_n <- list()
eg_base <- eg_p

for (kc in K_CENARIOS) {
eg_p <- eg_base %>% mutate(k = kc, k_f = factor(kc, levels = 1:4))
cen <- paste0("k = ", kc, " trimestres")
for (rc in names(recortes)) {
  pp <- pares %>% filter(uf %in% recortes[[rc]])

  res_n[[rc]] <- pp %>% count(sit0, k, name = "Pares") %>% mutate(Recorte = rc)
  res_trans[[rc]] <- pp %>% group_by(sit0, k) %>%
    summarise(P_formal_todos = weighted.mean(f_todos, w),
              P_formal_ocupados = weighted.mean(f_ocup, w, na.rm = TRUE),
              Pares = n(), .groups = "drop") %>% mutate(Recorte = rc)

  for (y in desfechos_p) {
    egy <- eg_p %>% mutate(obs = .data[[obs_de[[y]]]]) %>% filter(!is.na(obs))
    pred <- preve(pp, egy, y)
    eg_y <- egy %>% mutate(pred = pred)

    # bootstrap: reamostra UPAs da PNAD e egressos
    idx_upa <- split(seq_len(nrow(pp)), pp$upa)
    boot <- replicate(B_BOOT, {
      u <- sample(length(idx_upa), length(idx_upa), replace = TRUE)
      pb <- pp[unlist(idx_upa[u], use.names = FALSE), ]
      ib <- sample(nrow(egy), replace = TRUE)
      pr <- preve(pb, egy[ib, ], y)
      sapply(names(bases_p), function(b) {
        sel <- if (is.null(bases_p[[b]])) rep(TRUE, length(ib)) else egy$tipo[ib] == bases_p[[b]]
        mean(eg_y$obs[ib][sel]) - mean(pr[sel], na.rm = TRUE)
      })
    })

    for (b in names(bases_p)) {
      d <- if (is.null(bases_p[[b]])) eg_y else eg_y %>% filter(tipo == bases_p[[b]])
      ef <- mean(d$obs) - mean(d$pred, na.rm = TRUE)
      bt <- boot[b, ]
      res_ef[[length(res_ef) + 1]] <- data.frame(
        Cenario = cen, Recorte = rc, Base = b, Desfecho = names(desfechos_p)[desfechos_p == y],
        Observado = mean(d$obs), Contrafactual = mean(d$pred, na.rm = TRUE), Efeito = ef,
        IC_inf = quantile(bt, 0.025, na.rm = TRUE), IC_sup = quantile(bt, 0.975, na.rm = TRUE),
        EP_boot = sd(bt, na.rm = TRUE), Boot_validos = sum(!is.na(bt)), N_egressos = nrow(d),
        Veredicto_H2b = if (quantile(bt, 0.975, na.rm = TRUE) <= 0.03) "Sustentada pelos dados"
          else if (quantile(bt, 0.025, na.rm = TRUE) > 0.03) "Contrariada pelos dados"
          else "Inconclusiva")
      res_sit[[length(res_sit) + 1]] <- d %>% group_by(Situacao_ingresso = sit0) %>%
        summarise(N = n(), Observado = mean(obs), Contrafactual = mean(pred, na.rm = TRUE),
                  Diferenca = Observado - Contrafactual, .groups = "drop") %>%
        mutate(Cenario = cen, Recorte = rc, Base = b, Desfecho = names(desfechos_p)[desfechos_p == y], .before = 1)
    }
    cat("Painel:", cen, "|", rc, "|", y, "concluído\n")
  }
}
}
eg_p <- eg_base

res_ef <- bind_rows(res_ef); rownames(res_ef) <- NULL
res_sit <- bind_rows(res_sit); res_trans <- bind_rows(res_trans); res_n <- bind_rows(res_n)

# ------------------------------------------------------------------------------
# 6.3 Gravação
# ------------------------------------------------------------------------------

wb_p <- createWorkbook()
abas <- list(Efeito = res_ef, Por_situacao_ingresso = res_sit, Transicoes_PNAD = res_trans,
             Pares_PNAD = res_n, Intervalo_egressos = intervalo, Distribuicao_k = dist_k)
for (nm in names(abas)) { addWorksheet(wb_p, nm); writeData(wb_p, nm, abas[[nm]]) }
saveWorkbook(wb_p, file.path(saida_dir, "resultados_painel_formal.xlsx"), overwrite = TRUE)
cat("\nGravado:", file.path(saida_dir, "resultados_painel_formal.xlsx"), "\n")

r3 <- function(d) d %>% mutate(across(where(is.numeric), ~ round(., 3)))
print(r3(res_ef))
print(r3(res_sit %>% filter(Base == "Geral")))


