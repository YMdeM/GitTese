# ==============================================================================
# 01_tratamento.R: leitura, ligação e recodificação de todas as bases
#
# Único script que lê dados brutos. Gera, em Dados/tratados/:
#   base_tese.rds       se1 (ingressantes), eg2 (egressos), eleg (concluintes
#                       elegíveis à pesquisa com egressos) e o fluxo da amostra;
#   pnad_controles.rds  controles da PNAD Contínua anual (2022 a 2024, 2ª visita),
#                       com renda individual e domiciliar, e tabela de exclusões;
#   pnad_painel.rds     pares (t, t + k) do painel trimestral da PNAD Contínua
#                       (Centro-Oeste, 2022T1 a 2024T4).
#
# Entradas:
#   Dados/dadosSE.csv, Dados/dadosEG.xlsx, Dados/EG.xlsx   (ids públicos)
#   Dados/privado/                                          (ids do SIGA, fora do Git)
#     - EG_SIGA.csv: a mesma exportação da pesquisa com egressos, na mesma ordem
#       de linhas do dadosEG.xlsx, mas com o id do SIGA (ponte entre os ids);
#     - arquivos .dta do SIGA com a pergunta de situação de trabalho do
#       questionário socioeconômico (COTECitem_14, COTECitem_439, EFGitem_11,
#       EFGitem_417). O script procura essas colunas em todos os .dta da pasta.
#   PNAD Contínua: baixada pelo PNADcIBGE na primeira execução (Dados/pnadc_cache).
#
# Por que a Q11 original: na base exportada, a categoria "Empregado St.Privado"
# junta empregados com e sem carteira, o que impede saber se o egresso tinha
# vínculo formal no ingresso. A resposta original vem dos questionários do SIGA,
# ligados à pesquisa com egressos pela ponte de ids.
# ==============================================================================

source(file.path(Sys.getenv("TESE_DIR", "."), "scripts", "00_config.R"))

# ==============================================================================
# 1. SITUAÇÃO DE TRABALHO NO INGRESSO (Q11 ORIGINAL DO SIGA)
# ==============================================================================

ITENS_Q11 <- c("COTECitem_14", "COTECitem_439", "EFGitem_11", "EFGitem_417")  # ordem de desempate

# Texto em UTF-8 lido como latin1 nos .dta do SIGA
corrige <- function(x) {
  y <- iconv(x, from = "UTF-8", to = "latin1")
  Encoding(y) <- "UTF-8"
  ifelse(is.na(y) | !validUTF8(y), x, y)
}

le_q11 <- function(arq) {
  cols <- names(read_dta(arq, n_max = 0))
  itens <- intersect(ITENS_Q11, cols)
  if (length(itens) == 0 || !all(c("id_alunos", "data") %in% cols)) return(NULL)
  d <- read_dta(arq, col_select = all_of(c("id_alunos", "data", itens)), encoding = "latin1")
  bind_rows(lapply(itens, function(it) {
    resp <- d[[it]]
    if (is.labelled(resp)) resp <- as.character(as_factor(resp))
    data.frame(id_siga = num(d$id_alunos), data = as.character(as.Date(d$data)),
               resp = corrige(as.character(resp)), fonte = it, stringsAsFactors = FALSE)
  })) %>% filter(!is.na(resp), resp != "")
}

arqs_dta <- list.files(priv_dir, pattern = "\\.dta$", full.names = TRUE)
Q <- bind_rows(lapply(arqs_dta, le_q11)) %>% distinct()
faltam <- setdiff(ITENS_Q11, unique(Q$fonte))
if (length(faltam) > 0) stop("Itens da Q11 não encontrados em ", priv_dir, ": ", paste(faltam, collapse = ", "))

# Ponte entre ids: as duas exportações da pesquisa com egressos têm as mesmas
# linhas, na mesma ordem; a pública traz o id do repositório e a privada, o do SIGA.
eg_pub  <- read_excel(file.path(dados_dir, "dadosEG.xlsx"))
eg_siga <- read.csv(file.path(priv_dir, "EG_SIGA.csv"), encoding = "UTF-8", stringsAsFactors = FALSE)
stopifnot(nrow(eg_pub) == nrow(eg_siga),
          all(as.character(as.Date(eg_pub$data)) == as.character(as.Date(eg_siga$data))))
ponte <- data.frame(id_alunos = eg_pub$id_alunos, id_siga = eg_siga$id_alunos,
                    data = as.character(as.Date(eg_pub$data))) %>%
  distinct(id_alunos, .keep_all = TRUE)

# Resposta do mesmo questionário: mesmo id do SIGA e mesma data. Se houver mais
# de uma, vale a primeira na ordem de ITENS_Q11.
q11 <- ponte %>%
  left_join(Q, by = c("id_siga", "data"), relationship = "many-to-many") %>%
  mutate(ordem = match(fonte, ITENS_Q11)) %>%
  arrange(id_alunos, ordem) %>%
  distinct(id_alunos, .keep_all = TRUE) %>%
  transmute(id_alunos, q11_original = resp, fonte_q11 = fonte,
            sit_q11 = case_when(
              grepl("^Não trabalho, mas", resp) ~ "Desocupação",
              grepl("^Não trabalho e não|^Aposentad", resp) ~ "Inativo",
              grepl("sem carteira|informal|Empresári|Estagiári|Jovem aprendiz|Freelancer|PJ", resp) ~ "Informal",
              grepl("com carteira|^Servidor|^Trabalhador\\(a\\) formal", resp) ~ "Formal",
              TRUE ~ NA_character_))
rm(Q, eg_pub, eg_siga, ponte); invisible(gc())

# Respostas que não caíram em nenhuma categoria (por exemplo, por problema de acentuação)
sem_cat <- q11 %>% filter(!is.na(q11_original), is.na(sit_q11), !grepl("^N.o sei", q11_original))
if (nrow(sem_cat) > 0) {
  warning(nrow(sem_cat), " respostas da Q11 sem categoria. Confira a acentuação:")
  print(count(sem_cat, q11_original))
}

# ==============================================================================
# 2. INGRESSANTES E EGRESSOS: LEITURA, RECODIFICAÇÃO E RECORTES
# ==============================================================================

se_raw <- read.csv(file.path(dados_dir, "dadosSE.csv"), encoding = "UTF-8",
                   stringsAsFactors = FALSE)
eg_raw <- read_excel(file.path(dados_dir, "dadosEG.xlsx"))
arq_eg <- file.path(dados_dir, "EG.xlsx")
col_eg <- names(read_excel(arq_eg, n_max = 0))
eg_uni <- read_excel(arq_eg, col_types = ifelse(col_eg %in% c("id_alunos", "id_escolas"), "guess", "skip")) %>%
  distinct(id_alunos, .keep_all = TRUE)

recod_comum <- function(d) {
  d %>%
    mutate(
      mulher        = ifelse(sexo %in% c(0, 1), 1 - sexo, NA_real_),
      ano_ingresso  = year(as.Date(data_matricula)),
      ano_f         = factor(ano_ingresso),
      ano_quest     = year(as.Date(data)),
      turno         = relevel(factor(turno), ref = "MATUTINO"),
      tipo_turma    = relevel(factor(tipo_turma), ref = "1-Qualificação"),
      moradia       = relevel(factor(moradia), ref = "Urbana"),
      escolaridade_f = factor(escolaridade)
    )
}

se <- recod_comum(se_raw) %>%
  mutate(
    exito      = ifelse(classe_calc == "4-Êxito", 1, 0),
    ocupado    = ifelse(ocupacao2 == "Ocupado", 1, 0),
    modalidade = case_when(modalidade == "EAD" ~ "EaD",
                           modalidade == "Hibrida" ~ "Híbrida",
                           TRUE ~ modalidade),
    modalidade = relevel(factor(modalidade), ref = "Presencial"),
    horas_f    = factor(horas),
    renda_cat  = cut(renda, c(-Inf, 2, 5, Inf), labels = c("Baixa", "Média", "Alta")),
    RS         = interaction(ocupacao2, renda_cat, sep = " + ", drop = TRUE)
  )

fluxo1 <- data.frame(Etapa = "Ingressantes", Passo = "Base integrada", N = nrow(se))
se1 <- se %>% filter(ano_quest <= 2024)
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Questionário até dez./2024", N = nrow(se1)))
se1 <- se1 %>% filter(ano_ingresso >= ANO_INI, ano_ingresso <= ANO_FIM) %>% mutate(ano_f = droplevels(ano_f))
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Ingresso entre 2022 e 2024", N = nrow(se1)))
se1 <- se1 %>% filter(cor != "Não informado")
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Cor/raça informada", N = nrow(se1)))
se1 <- se1 %>% filter(!is.na(renda))
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Renda informada", N = nrow(se1)))
se1 <- se1 %>% filter(ocupacao2 != "Não informado")
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Situação ocupacional informada", N = nrow(se1)))
se1 <- se1 %>% filter(!is.na(classe_calc))
fluxo1 <- rbind(fluxo1, data.frame(Etapa = "Ingressantes", Passo = "Situação da matrícula informada", N = nrow(se1)))

se1 <- se1 %>%
  mutate(cor = relevel(factor(cor), ref = "Não branca"),
         RS  = relevel(droplevels(RS), ref = "Desocupação + Baixa"),
         ocupacao2 = relevel(factor(ocupacao2), ref = "Ocupado"),
         classe_calc = relevel(factor(classe_calc), ref = "4-Êxito"))

rendaE_num <- function(x) case_when(
  x == "Nenhum" ~ 0, x == "Até 1 salário mínimo" ~ 1,
  x == "Mais de 1 até 2 salários mínimos" ~ 2, x == "Mais de 2 até 5 salários mínimos" ~ 3,
  x == "Mais de 5 até 7 salários mínimos" ~ 4, x == "Mais de 7 até 10 salários mínimos" ~ 5,
  x == "Mais do que 10 salários mínimos" ~ 6, TRUE ~ NA_real_)

eg <- recod_comum(eg_raw) %>%
  left_join(eg_uni, by = "id_alunos") %>%
  mutate(
    ocupacao2  = case_when(ocupacao %in% c("Empregado St.Público", "Empregado St.Privado",
                                           "Empresário/Empreendedor/MEI",
                                           "Estagiário/Jovem Aprendiz") ~ "Ocupado",
                           ocupacao == "Desocupação" ~ "Desocupação",
                           TRUE ~ ocupacao),
    ocupacao2E = ifelse(ocupacao2E == "Desocupado", "Desocupação", ocupacao2E),
    modalidade = ifelse(modalidade == "Presencial", "Presencial", "Não presencial"),
    modalidade = relevel(factor(modalidade), ref = "Presencial"),
    cor        = relevel(factor(cor), ref = "Não branca"),
    rendaE_n   = rendaE_num(rendaE)
  )

fluxo2 <- data.frame(Etapa = "Egressos", Passo = "Pesquisa com egressos", N = nrow(eg))
eg2 <- eg %>% filter(idade >= 16, idade <= 100, sexo %in% c(0, 1))
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Idade de 16 a 100 anos e sexo informado", N = nrow(eg2)))
eg2 <- eg2 %>% filter(ano_quest <= 2024)
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Questionário até dez./2024", N = nrow(eg2)))
eg2 <- eg2 %>% filter(ano_ingresso >= ANO_INI, ano_ingresso <= ANO_FIM) %>% mutate(ano_f = droplevels(ano_f))
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Ingresso entre 2022 e 2024", N = nrow(eg2)))
eg2 <- eg2 %>% filter(!is.na(renda), !is.na(rendaE), rendaE != "Não sei/Prefiro não responder")
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Renda informada nos dois momentos", N = nrow(eg2)))
eg2 <- eg2 %>% filter(!is.na(ocupacao2), ocupacao2 != "Não informado", !is.na(ocupacao2E))
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Situação ocupacional informada nos dois momentos", N = nrow(eg2)))
eg2 <- eg2 %>% filter(!is.na(escolaridade))
fluxo2 <- rbind(fluxo2, data.frame(Etapa = "Egressos", Passo = "Escolaridade informada", N = nrow(eg2)))

# Q11 original (seção 1). Sem resposta no SIGA, desocupados e inativos mantêm a
# situação da base exportada; ocupados ficam sem a distinção formal/informal.
eg2 <- eg2 %>%
  left_join(q11, by = "id_alunos") %>%
  mutate(situacao_ingresso4 = coalesce(sit_q11,
                                       ifelse(ocupacao %in% c("Desocupação", "Inativo"), ocupacao, NA)),
         formal_entrada_nova = case_when(situacao_ingresso4 == "Formal" ~ 1,
                                         !is.na(situacao_ingresso4) ~ 0,
                                         TRUE ~ NA_real_))

eg2 <- eg2 %>%
  mutate(
    ocupacao2        = relevel(factor(ocupacao2), ref = "Desocupação"),
    inativo          = ifelse(ocupacao2 == "Inativo", 1, 0),
    renda_melhora    = ifelse(rendaE_n > renda, 1, 0),
    trabalho_mudanca = ifelse(ocupacao2 != "Ocupado" & ocupacao2E == "Ocupado", 1, 0),
    formal_entrada   = ifelse(ocupacao %in% c("Empregado St.Público", "Empregado St.Privado"), 1, 0),
    formal_saida     = ifelse(is.na(ocupacaoE), NA_real_,
                              ifelse(ocupacaoE %in% c("Empregado(a) com carteira",
                                                      "Servidor(a) público(a)"), 1, 0)),
    formal_mudanca   = ifelse(is.na(formal_saida), NA_real_,
                              ifelse(formal_entrada == 0 & formal_saida == 1, 1, 0)),
    mudanca_geral    = ifelse(renda_melhora == 1 | trabalho_mudanca == 1 |
                                (!is.na(formal_mudanca) & formal_mudanca == 1), 1, 0)
  )
# Substitui a formalidade no ingresso pela classificação da Q11 original (sem resposta, mantém a antiga)
eg2 <- eg2 %>%
  mutate(
    formal_entrada = ifelse(is.na(formal_entrada_nova), formal_entrada, formal_entrada_nova),
    formal_mudanca = ifelse(is.na(formal_saida), NA_real_,
                            ifelse(formal_entrada == 0 & formal_saida == 1, 1, 0)),
    mudanca_geral  = ifelse(renda_melhora == 1 | trabalho_mudanca == 1 |
                              (!is.na(formal_mudanca) & formal_mudanca == 1), 1, 0)
  )


# Concluintes elegíveis à pesquisa com egressos (taxa de resposta e IPW, script 03)
eleg <- se %>%
  filter(ano_quest <= 2024, ano_ingresso >= ANO_INI, ano_ingresso <= ANO_FIM,
         classe_calc == "4-Êxito" | id_alunos %in% eg$id_alunos) %>%
  mutate(ano_f = droplevels(ano_f)) %>%
  mutate(respondeu = ifelse(id_alunos %in% eg$id_alunos, 1, 0),
         na_amostra = ifelse(id_alunos %in% eg2$id_alunos, 1, 0))

fluxo <- rbind(fluxo1, fluxo2)

# Conferência com a versão anterior (egressos_q11_original.csv), se ela existir
arq_ant <- file.path(priv_dir, "egressos_q11_original.csv")
if (file.exists(arq_ant)) {
  ant <- read.csv(arq_ant, encoding = "UTF-8", stringsAsFactors = FALSE)
  cmp <- eg2 %>% select(id_alunos, situacao_ingresso4) %>%
    inner_join(ant %>% select(id_alunos, sit_ant = situacao_ingresso4), by = "id_alunos")
  cat("Q11: concordância com a versão anterior =",
      mean(coalesce(cmp$situacao_ingresso4, "NA") == coalesce(cmp$sit_ant, "NA")), "\n")
}

# ==============================================================================
# 3. PNAD CONTÍNUA ANUAL (CONTROLES DO PAREAMENTO)
# ==============================================================================
# Pessoas de 16 a 100 anos que não fizeram curso técnico nem de qualificação.
# A renda do trabalho do domicílio é calculada com todos os moradores, antes dos
# filtros; domicílios em que algum ocupado não informou o rendimento ficam com
# renda ausente.

pnad_ano <- function(ano) {
  vars <- c("UF", "UPA", "V1008", "V1014", "V1028", "V2007", "V2009", "V2010", "V1022",
            "VD3004", "VD4001", "VD4002", "VD4009", "VD4020", "V3019A", "V3021A", "V3026", "V3029")
  p <- get_pnadc(year = as.integer(ano), topic = 2, design = FALSE, labels = TRUE,
                 reload = FALSE, savedir = cache_dir, vars = vars)
  p <- p %>%
    mutate(dom = paste(UPA, V1008, V1014, sep = "_"),
           r_ind = as.numeric(VD4020),
           ocup_sem_renda = VD4002 %in% "Pessoas ocupadas" & is.na(r_ind)) %>%
    group_by(dom) %>%
    mutate(renda_dom = ifelse(any(ocup_sem_renda), NA_real_, sum(r_ind, na.rm = TRUE)),
           n_mor = n()) %>%
    ungroup() %>%
    filter(V2009 >= 16, V2009 <= 100) %>%
    mutate(
      fez_tecnico = (!is.na(V3019A) & grepl("^Sim", V3019A)) | (!is.na(V3021A) & grepl("^Sim", V3021A)),
      fez_qualif  = (!is.na(V3026) & grepl("^Sim", V3026)) | (!is.na(V3029) & grepl("^Sim", V3029)))
  excl <- data.frame(Ano = ano, Pessoas_16_100 = nrow(p), Exc_tecnico = sum(p$fez_tecnico),
                     Exc_qualificacao = sum(p$fez_qualif & !p$fez_tecnico),
                     Controles = sum(!p$fez_tecnico & !p$fez_qualif),
                     Controles_GO = sum(!p$fez_tecnico & !p$fez_qualif & as.character(p$UF) == "Goiás"))
  s <- sm[[as.character(ano)]]
  p <- p %>%
    filter(!fez_tecnico, !fez_qualif) %>%
    transmute(
      tratado = 0L, id_registro = paste0("pnadc_", ano, "_", row_number()),
      sexo_h = as.character(V2007),
      cor_h = case_when(V2010 == "Branca" ~ "Branca",
                        V2010 %in% c("Preta", "Amarela", "Parda", "Indígena") ~ "Não branca",
                        TRUE ~ "Não informado"),
      moradia_h = as.character(V1022),
      escolaridade_h = case_when(
        grepl("Sem instru", VD3004) ~ "Sem instrucao",
        grepl("Fundamental incompleto", VD3004) ~ "Fundamental incompleto",
        grepl("Fundamental completo", VD3004) ~ "Fundamental completo",
        grepl("dio incompleto", VD3004) ~ "Medio incompleto",
        grepl("dio completo", VD3004) ~ "Medio completo",
        grepl("Superior incompleto", VD3004) ~ "Superior incompleto",
        grepl("Superior completo", VD3004) ~ "Superior completo", TRUE ~ NA_character_),
      idade_h = V2009, ano_h = as.character(ano), tipo_turma_h = NA_character_,
      uf_h = as.character(UF), v1028 = as.numeric(V1028),
      forca_trabalho = VD4001 == "Pessoas na força de trabalho",
      ocupado_h = case_when(VD4002 == "Pessoas desocupadas" ~ 0L,
                            VD4002 == "Pessoas ocupadas" ~ 1L, TRUE ~ NA_integer_),
      formal_h = case_when(
        grepl("com carteira|estatut|militar", VD4009, ignore.case = TRUE) ~ 1L,
        grepl("sem carteira|conta.pr|conta pr", VD4009, ignore.case = TRUE) ~ 0L,
        TRUE ~ NA_integer_),
      # renda individual do trabalho, escala 0 a 5 (pareamento principal)
      renda_faixa_h = case_when(is.na(as.numeric(VD4020)) ~ NA_real_,
                                as.numeric(VD4020) <= s ~ 0, as.numeric(VD4020) <= 2 * s ~ 1,
                                as.numeric(VD4020) <= 5 * s ~ 2, as.numeric(VD4020) <= 7 * s ~ 3,
                                as.numeric(VD4020) <= 10 * s ~ 4, TRUE ~ 5),
      # renda do trabalho do domicílio, total e per capita, escala 0 a 6
      faixa_total = faixa_sm7(renda_dom, s),
      faixa_pc    = faixa_sm7(renda_dom / n_mor, s))
  list(p = p, excl = excl)
}

pn <- lapply(c("2022", "2023", "2024"), pnad_ano)
pnad_controles <- list(ctrl = bind_rows(lapply(pn, `[[`, "p")),
                       excl = do.call(rbind, lapply(pn, `[[`, "excl")))
rm(pn); invisible(gc())

# ==============================================================================
# 4. PAINEL TRIMESTRAL DA PNAD CONTÍNUA (CONTRAFACTUAL DA OCUPAÇÃO E DA FORMALIZAÇÃO)
# ==============================================================================
# Liga a mesma pessoa entre entrevistas por UPA, domicílio (V1008), painel
# (V1014), sexo e data de nascimento, e forma os pares (trimestre t, t + k),
# k = 1 a 4. Situação em t em quatro grupos (formal, informal, desocupado,
# inativo; VD4009: 1, 3, 5 e 7 = formal; 2, 4, 6 e 9 = informal) e em três
# (ocupado, desocupado, inativo). A exclusão de quem fez curso técnico ou de
# qualificação não é aplicada, porque essas perguntas só existem na entrevista
# anual. Baixa 12 trimestres na primeira execução (demora); depois lê do cache.

TRIMESTRES <- expand.grid(tri = 1:4, ano = 2022:2024)[, c("ano", "tri")]
UF_CO <- c(50, 51, 52, 53)          # MS, MT, GO, DF

# ------------------------------------------------------------------------------
# 4.1 Leitura dos trimestres (Centro-Oeste, com cache em .rds)
# ------------------------------------------------------------------------------

vars_p <- c("UF", "UPA", "V1008", "V1014", "V1016", "V1022", "V1028", "V2007", "V2008",
            "V20081", "V20082", "V2009", "VD3004", "VD4001", "VD4002", "VD4009")

ler_tri <- function(ano, tri) {
  arq <- file.path(cache_dir, sprintf("painel_CO_f_%d_T%d.rds", ano, tri))
  if (file.exists(arq)) return(readRDS(arq))
  cat("Baixando/lendo PNAD", ano, "T", tri, "\n")
  p <- get_pnadc(year = ano, quarter = tri, vars = vars_p, labels = FALSE,
                 deflator = FALSE, design = FALSE, reload = FALSE, savedir = cache_dir)
  p <- as.data.frame(p)
  p <- data.frame(
    ano = num(p$Ano), tri = num(p$Trimestre), uf = num(p$UF), upa = as.character(p$UPA),
    dom = num(p$V1008), painel = num(p$V1014), entrevista = num(p$V1016),
    peso = num(p$V1028), sexo = num(p$V2007), dia = num(p$V2008), mes = num(p$V20081),
    ano_nasc = num(p$V20082), idade = num(p$V2009), urb = num(p$V1022),
    esc = num(p$VD3004), vd4001 = num(p$VD4001), vd4002 = num(p$VD4002), vd4009 = num(p$VD4009))
  p <- p[p$uf %in% UF_CO, ]
  saveRDS(p, arq)
  invisible(gc())
  p
}

pn <- bind_rows(lapply(seq_len(nrow(TRIMESTRES)), function(i) ler_tri(TRIMESTRES$ano[i], TRIMESTRES$tri[i])))

# ------------------------------------------------------------------------------
# 4.2 Identificação das pessoas e formação dos pares (t, t + k)
# ------------------------------------------------------------------------------

pn <- pn %>%
  filter(dia != 99, mes != 99, ano_nasc != 9999, !is.na(dia), !is.na(ano_nasc)) %>%
  mutate(q = (ano - 2022) * 4 + tri,
         id = paste(upa, dom, painel, sexo, dia, mes, ano_nasc, sep = "_"),
         # VD4009: 1, 3, 5 = com carteira; 7 = militar/estatutário (formal);
         #         2, 4, 6 = sem carteira; 9 = conta própria (informal);
         #         8 = empregador, 10 = familiar auxiliar (ocupado, formalidade NA)
         formal = case_when(vd4009 %in% c(1, 3, 5, 7) ~ 1L, vd4009 %in% c(2, 4, 6, 9) ~ 0L,
                            TRUE ~ NA_integer_),
         sit = case_when(vd4002 == 1 & formal %in% 1 ~ "Formal",
                         vd4002 == 1 ~ "Informal",
                         vd4002 == 2 ~ "Desocupação",
                         vd4001 == 2 ~ "Inativo", TRUE ~ NA_character_),
         # situação em três grupos (painel da ocupação)
         sit3 = ifelse(sit %in% c("Formal", "Informal"), "Ocupado", sit)) %>%
  filter(!is.na(sit))

# descarta identificadores repetidos no mesmo trimestre (gêmeos, erros de registro)
dup <- pn %>% count(id, q) %>% filter(n > 1) %>% distinct(id)
pn <- pn %>% anti_join(dup, by = "id")

base_t <- pn %>%
  filter(idade >= 16, idade <= 100) %>%
  transmute(id, upa, uf, q0 = q, ano0 = as.character(ano), idade0 = idade, peso,
            sexo_h = ifelse(sexo == 1, "Homem", "Mulher"),
            moradia_h = ifelse(urb == 1, "Urbana", "Rural"),
            esc4 = esc4(esc), sit0_4 = sit, sit0_3 = sit3)
fut_t <- pn %>% transmute(id, q1 = q, idade1 = idade, sit1 = sit, sit1_3 = sit3,
                          ocupado1 = vd4002 %in% 1, formal1 = formal)

pares <- inner_join(base_t, fut_t, by = "id", relationship = "many-to-many") %>%
  mutate(k = q1 - q0) %>%
  filter(k >= 1, k <= 4, idade1 - idade0 >= 0, idade1 - idade0 <= 2) %>%
  mutate(ocup1 = as.integer(sit1_3 == "Ocupado"), ft1 = as.integer(sit1_3 != "Inativo"),
         f_todos = as.integer(sit1 == "Formal"),
         f_ocup = ifelse(ocupado1, formal1, NA_integer_),
         k_f = factor(k, levels = 1:4),
         faixa = faixa(idade0), w = peso / mean(peso, na.rm = TRUE)) %>%
  filter(!is.na(esc4), !is.na(faixa)) %>%
  select(-sit1, -sit1_3, -ocupado1, -formal1)
rm(pn, base_t, fut_t); invisible(gc())

# ==============================================================================
# 5. GRAVAÇÃO
# ==============================================================================

saveRDS(list(se1 = se1, eg2 = eg2, eleg = eleg, fluxo = fluxo),
        file.path(trat_dir, "base_tese.rds"))
saveRDS(pnad_controles, file.path(trat_dir, "pnad_controles.rds"))
saveRDS(pares, file.path(trat_dir, "pnad_painel.rds"))

cat("\nBases tratadas gravadas em", trat_dir, "\n")
print(fluxo)
cat("\nSituação no ingresso (Q11 original) entre os egressos:\n")
print(table(eg2$situacao_ingresso4, useNA = "ifany"))
