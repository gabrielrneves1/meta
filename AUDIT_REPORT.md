# Auditoria de QA — Ponderis (`gabrielrneves1/meta`)

Data: 2026-12-09 · Commit auditado: `a832b27` · Ambiente: macOS, R 4.6.1, meta 8.5.0, Node 22

## 1. Resumo executivo

- **Projeto**: app web R/Shiny (~25 mil linhas) para revisões sistemáticas e meta-análise: protocolo, busca
  (PubMed/OpenAlex/Europe PMC), triagem, coleta de dados, forest plot (`meta`/`metafor`), Kaplan-Meier reconstruído
  (`IPDfromKM`), risco de viés, GRADE, redação do manuscrito e recursos de IA (API da Anthropic).
- **Estado inicial dos testes**: 17 scripts R (`stopifnot`, sem runner, sem CI) + 9 scripts Playwright com caminhos
  Linux fixos. **Baseline: 6 passavam, 10 falhavam, 1 pulado.**
- **Estado final**: **17 passam, 0 falham, 1 pulado** (teste live da API, opt-in) — 177 s.
- **7 bugs reais corrigidos** no código de produção, 3 deles quebravam telas inteiras:
  o resultado de toda meta-análise de proporções, a leitura/aba de código com GLMM, e o servidor sob `testServer`.
- **7 testes desatualizados** realinhados ao contrato atual (o código evoluiu, os testes não).
- **Suíte nova** `tests/test_audit.R` (77 verificações), runner `tests/run_all.R`, CI no GitHub Actions.

## 2. Mapeamento

| Item | Detalhe |
|---|---|
| Linguagens | R (lógica, servidor), JavaScript (UI: `www/*.js`), CSS, HTML (site e sketches) |
| Framework | Shiny + bslib; DT; pdf.js no front |
| Entrada | `app.R` (UI + server); `run_app.R` / `.bat` / `.command`; `install_packages.R` |
| Estrutura | `R/` (≈70 arquivos: `*_module.R` = UI/server; `*_helpers.R` = funções puras), `www/`, `tests/`, `sketches/`, `docs/` |
| Motor estatístico | `meta`, `metafor`, `survival`, `IPDfromKM`, `estmeansd`, `lme4` (GLMM) |
| Serviços externos | API Anthropic (`httr2`, chave do servidor ou do usuário), NCBI E-utilities, OpenAlex, Europe PMC |
| Persistência | arquivos JSON em `projects/<email-slug>/` (login de demonstração, sem senha) |
| Padrão-chave | o app **gera código R** a partir das escolhas do usuário, roda e exporta o mesmo script (reprodutibilidade) |

## 3. Funcionalidades e fluxos críticos auditados

| Fluxo | Caminho feliz | Entradas inválidas / limites | Falhas externas | Como foi verificado |
|---|---|---|---|---|
| CSV → validação → forest plot (4 tipos de dado) | ✅ | eventos > total, totais 0, negativos, texto em coluna numérica, IC invertido, razão ≤ 0, k < 2, k = 2, nomes duplicados, double-zero, RCT + observacional | — | `test_engine`, `test_edge`, `test_audit`, E2E no navegador |
| Leitura de CSV | ✅ | `;` + vírgula decimal, latin1, BOM, tab, linhas vazias, vazio, 1 coluna, > 2000 linhas, > 5 MB | — | `test_audit` |
| Geração de código (segurança) | ✅ | nomes de coluna/estudo/título com `"); system(...)` | — | `test_audit` (nenhum código injetado executa) |
| Conversores mediana→média, SE/IC→DP, combinar grupos | ✅ fórmulas conferidas (Wan 2014, Luo 2018, Cochrane 6.5.2) | fora de ordem, n < 3, mín = máx | — | `test_conv`, `test_audit` |
| PRISMA, RoB, GRADE | ✅ | contagens negativas/decimais, risco > 1000/1000 | — | `test_review`, `test_grade`, `test_audit` |
| Kaplan-Meier | ✅ | — | — | `test_km_*` |
| IA (cliente) | ✅ | PDF inválido, > 600 páginas, JSON inválido, recusa, truncado | 401/403/413/429/5xx/timeout/rede; chave nunca exposta | `test_ai`, `test_ai_app`, `test_audit` |
| Servidor completo | ✅ | input ainda `NULL` (antes do browser enviar) | — | `test_app`, `test_km_app`, `test_ai_app` |
| E2E (navegador) | ✅ forest plot com dados de exemplo nos 4 tipos + medida "Other" + todas as abas + aba de código, sem erros no console | — | — | servidor local + navegador embutido |

## 4. Achados e correções aplicadas

### Bugs de produção

**B1 — Proporções (logit/GLMM) quebravam a leitura, a aba de código e o cabeçalho** · *Alto*
- Causa raiz: com `lme4` instalado, o padrão para proporções é GLMM, e `meta` devolve **dois** p-valores do teste Q
  (Wald e razão de verossimilhança). Vários `if (m$pval.Q < ...)` recebiam um vetor → erro "the condition has length > 1".
- Impacto: aba de leitura (`howto.R`), aba de código (`code_module.R`), pílulas de heterogeneidade (`app.R`) quebravam
  na análise padrão de proporções.
- Correção: helper `pq1(m)` em `R/helpers.R` (usa o Wald, como `write_helpers.R` já fazia); `.hw_p` e `.rp_p` aceitam vetor.
- Validar: `test_audit.R` (bloco BUG 1) e `test_howto.R`; no app, Forest plot → tipo "Single proportion" → dados de exemplo.

**B2 — Cartão de resultado com "subscript out of bounds" para proporções e medida "Other"** · *Alto* (achado no E2E)
- Causa raiz: `c(RR = ..., ...)[[m$sm]] %||% m$sm` — `[[` num vetor nomeado **lança erro** quando o nome não existe;
  o `%||%` nunca é alcançado. Proporções (`PLOGIT`...) e "Other" (`sm = ""`) não estavam na lista.
- Impacto: o painel principal de resultado ficava vazio com erro em toda meta-análise de proporção.
- Correção: `measure_label()` em `R/helpers.R`, usando `[` e fallback; `app.R` passa a usá-lo.
- Validar: `test_app.R` agora verifica `output$fp_result` nos 4 tipos; `test_audit.R` (BUG 4).

**B3 — Mesmo padrão `[[` no texto de Métodos (Writing)** · *Médio*
- `WR_SM[[sm]] %||% "effect size"` quebrava com efeito pré-calculado "Other". Correção em `R/write_helpers.R`.

**B4 — Servidor quebrava com `input$scr_sort` nulo** · *Médio*
- Causa raiz: `if (input$scr_sort %in% ...)` com `NULL` → `logical(0)` → "argument is of length zero" (`R/screen_module.R`).
- Impacto: qualquer sessão em que o observer rodasse antes do select existir; derrubava 3 suítes de servidor inteiras.
- Correção: `srt <- input$scr_sort %||% "orig"`. Validar: `test_app.R`, `test_km_app.R`, `test_ai_app.R`.

**B5 — PRISMA: erro de R com contagem decimal** · *Baixo*
- `sprintf("%d", ...)` com double não inteiro ("invalid format '%d'"). Correção: `%s` + `format()` em `R/review_helpers.R`.

**B6 — Conversor aceitava mínimo = máximo e devolvia DP = 0** · *Médio* (estatístico)
- Um estudo com DP 0 entraria no pooling com variância zero. Correção: `conv_check()` recusa `max <= min` (`R/conv_helpers.R`).

**B7 — Dependências inconsistentes / instalador não-interativo** · *Médio*
- `install_packages.R` não listava `officer`, `openxlsx`, `xml2`, `zip`, `robvis`, `ggplot2`, `jpeg`, `curl`, `htmltools`;
  `run_app.R` tinha outra lista. Exports .docx/.xlsx e PDFs grandes escaneados para IA falhavam ou sumiam silenciosamente.
  `Rscript install_packages.R` falhava sem espelho CRAN.
- Correção: listas unificadas + espelho padrão; `test_audit.R` falha se o código usar um pacote não listado.

### Testes desatualizados realinhados (o código mudou de propósito)

| Teste | Causa | Ajuste |
|---|---|---|
| `test_ai.R` | PDFs > 24 MB agora vão como texto/imagens; arquivo de zeros é `bad_pdf` | testa `bad_pdf` e limite de 600 páginas |
| `test_ai_app.R` | painel de extração do forest plot foi removido (`R/ai_extract_module.R` não existe) | parte morta removida; funções seguem cobertas em `test_ai.R` |
| `test_compare.R`, `test_project.R` | biblioteca do digitalizador ganhou a coluna `outcome` | compara prefixos com `KM_COLS` |
| `test_grade.R` | inconsistência: app sugere 1 nível e pede ao revisor considerar 2 (Handbook 5.2.3) | testa o contrato novo |
| `test_review.R` | "Randomisation" → "Randomization" | grafia |
| `test_extra.R` | dados simulados fracos (p = 0,14 mesmo no teste z) + HK *ad hoc* | dados mais precisos; testa que HK nunca estreita o IC |

### Testes frágeis
- Scripts Playwright tinham caminhos `/opt/...` de Linux → agora `PLAYWRIGHT_MODULE`/`CHROMIUM_PATH` (fallback no pacote instalado).
- `test_extra.R` dependia de dados aleatórios no limite da significância (corrigido).
- Testes de servidor usam `Sys.sleep()` + `session$elapse()` (debounce) — estáveis aqui, mas sensíveis a máquina lenta.
- Mais lentos: `test_app.R` (50 s), `test_ai_app.R` (26 s), `test_km_app.R` (21 s).

## 5. Suíte de testes e como rodar

```sh
Rscript install_packages.R      # uma vez
Rscript tests/run_all.R         # tudo; sai com status 1 se algo falhar
Rscript tests/run_all.R audit   # só os arquivos que casam com o padrão
```

- **Novo** `tests/run_all.R`: cada arquivo num processo R isolado, timeout (`TEST_TIMEOUT`), resumo PASS/FAIL/SKIP.
- **Novo** `tests/test_audit.R` (77 verificações): regressões B1–B7, leitura de CSV, validação, whitelisting,
  segurança da geração de código, fórmulas contra cálculo manual, GRADE, cliente de IA, dependências.
- **Novo** `.github/workflows/tests.yml`: roda a suíte em push/PR (Ubuntu, R release, bibliotecas de sistema).
- **Novo** `tests/README.md`: o que cada arquivo cobre e como rodar os testes de navegador.

## 6. Backlog priorizado de melhorias

| # | Prioridade | Impacto × esforço | Melhoria |
|---|---|---|---|
| 1 | ~~Alta~~ **Feito** | — | ~~Autenticação real.~~ Implementada (seção 8). Restante: HTTPS obrigatório no deploy; recuperação de senha. Texto original: Hoje o login é demo: qualquer e-mail abre os projetos daquele e-mail, e o slug colide (`a.b@x.com` e `a-b@x.com` → mesma pasta). Usar provedor de identidade ou hash do e-mail como pasta (com migração). |
| 2 | ~~Alta~~ **Feito** | — | ~~Autosave silencioso~~ (corrigido, seção 8): `write_project()` falha dentro de `tryCatch(..., error = function(e) NULL)` sem log nem aviso — o usuário pode perder trabalho sem saber. Registrar o erro e mostrar notificação. |
| 3 | **Alta** | médio × baixo | Regra de lint para `vetor_nomeado[[x]]` com `x` vindo de dados (classe de B2/B3); trocar por helper seguro. |
| 4 | **Alta** | médio × médio | Testes de servidor para os fluxos de IA atuais (Evidence, Full text, RoB, Screening) com o `ponderis.ai_transport` falso, já suportado pelo código. |
| 5 | Média | alto × médio | Fixar versões (`renv.lock` ou `DESCRIPTION`) — resultados estatísticos mudam entre versões do `meta`. |
| 6 | ~~Média~~ **Feito** | — | ~~Testes Playwright no CI~~ (seção 9). (subir o app, portas por variável, gerar os fixtures de `tests/out`). |
| 7 | Média | médio × alto | Modularizar: `screen_module.R` (1.6 mil linhas), `app.R` (725), linhas muito longas; migrar para `moduleServer()` com namespaces. |
| 8 | Média | médio × baixo | Observabilidade: log estruturado (ex. `logger`) nos `tryCatch` que hoje engolem erros; métricas de chamadas de IA/APIs. |
| 9 | Média | médio × baixo | `shiny.maxRequestSize = 300 MB` + PDFs em `tempdir()`: limitar por usuário/sessão e limpar ao fim da sessão num deploy multiusuário. |
| 10 | Baixa | baixo × baixo | Migrar os scripts `stopifnot` para `testthat` (relatório por caso, `skip_if_not_installed`), mantendo o runner. |
| 11 | Baixa | baixo × baixo | Cache-busting faltando em `hints.js` e `collect.js` (`?v=mtime` como nos demais). |
| 12 | Baixa | baixo × baixo | Repositório de 89 MB: mover `sketches/` e `www/site/*-sketch*.html` para fora do app servido. |
| 13 | Baixa | baixo × baixo | `lintr`/`styler` no CI. |

## 7. Limitações desta auditoria
- Os 9 testes Playwright não foram executados (Playwright não está instalado aqui); foram verificados com `node --check`
  e o fluxo principal foi exercitado manualmente no navegador.
- `test_ai_live.R` (chamada real à API) não foi executado.
- As fórmulas foram conferidas contra as referências citadas no código, não contra uma segunda implementação para todos os casos.

## 8. Segunda rodada: login e autosave

**Autosave silencioso (corrigido)** — `R/screen_module.R`
- Antes: `tryCatch(write_project(), error = function(e) NULL)` no autosave, ao voltar ao Basecamp e no logout; e `file.copy`
  sem checar o resultado. Uma falha de disco não aparecia em lugar nenhum, e sair da revisão descartava o que estava na tela.
- Agora: todo salvamento passa por `save_now()`. Falha → linha no log do servidor (sem e-mail nem senha), notificação fixa
  na tela e botão "Not saved"; **voltar ao Basecamp e sair da conta ficam bloqueados** até um salvamento funcionar; o
  próximo salvamento bem-sucedido remove o aviso. Criar/configurar revisão também passa por ali (antes, um erro ali
  derrubava a sessão). Ao fechar a aba, a falha vai para o log.

**Login (implementado)** — novo `R/auth.R`, `R/screen_module.R`, `www/ui.js`, `www/loader-glue.js`
- Contas com e-mail e senha (mín. 8 caracteres) em `projects/.users.json` (permissão 600). Só o hash é guardado:
  bcrypt-pbkdf (64 rodadas, ~0,3 s) com sal aleatório de 16 bytes por conta.
- Mesma mensagem para e-mail inexistente e senha errada (e mesmo tempo de resposta). Bloqueio de 60 s após 5 falhas no mesmo e-mail.
- Pasta por conta sem colisão (`slug + hash do e-mail`). A primeira conta de um e-mail que já tinha pasta do login de demo
  herda essa pasta — nenhuma revisão se perde.
- A senha é apagada do campo depois de enviada; erro aparece no cartão de login e o loader fecha.
- Limites que continuam: a senha viaja pela conexão do Shiny (**use HTTPS** online); sem recuperação de senha; "Explorar sem
  conta" continua numa pasta `guest` compartilhada por todos os visitantes.

Testes: `tests/test_auth.R` (30 verificações: unidade + servidor com `testServer`, inclusive uma falha real de disco).
Verificado também no navegador: cadastro, senha errada, login, falha de disco ao salvar, bloqueio de saída e recuperação.

## 9. Terceira rodada: testes de navegador (Playwright) no CI

- Os 9 testes estavam todos quebrados: navegavam por uma barra de menus que hoje só aparece dentro de uma revisão,
  por etapas que viraram abas, e por telas que foram redesenhadas ou removidas.
- `tests/browser_helpers.js` concentra a navegação; `tests/run_browser.sh` gera as figuras, sobe o app numa cópia
  temporária e roda tudo; novo job `browser-tests` no CI (com cache dos pacotes R nos dois jobs).
- Atualizados ao app atual: digitalizador (estudo escolhido pela lista, papel Treatment/Control ao salvar, análise
  agrupada montada sozinha), Kaplan-Meier, revisão/GRADE (botões de avaliação), downloads.
- Removido: `test_conv_browser.js` (a página "Calculator" não está mais montada no app; as contas seguem em
  `test_conv.R`/`test_audit.R`). Partes removidas de outros testes: ida e volta de arquivo de projeto do digitalizador
  e o construtor manual de comparações (substituídos por salvar na revisão e pela análise agrupada); PRISMA digitado
  (hoje vem da Triagem; contas em `test_review.R`).
- `test_dig_browser.js` só imprimia valores; agora tem asserções (erro de traçado < 0,02 e HR agrupado ≈ 0,556).

**Bug encontrado pelos testes de navegador — B8: download em PDF dava erro 404 (Alto)**
- Causa: todos os downloads em PDF (forest, leave-one-out, funil, influência, subgrupos, meta-regressão, KM, PRISMA,
  risco de viés) usavam `cairo_pdf()`. Num Mac sem XQuartz, `capabilities("cairo")` diz TRUE mas o Cairo não carrega.
- Correção: `pdf_dev()` em `R/helpers.R` testa o Cairo uma vez e cai para o `pdf()` do R quando ele não funciona.
- Validar: `test_downloads_browser.js` (21 downloads, todos com arquivo real) e `test_audit.R`.

Resultado: 8 de 8 arquivos de navegador passam (cerca de 85 verificações), além dos 18 arquivos R.

## 10. Quarta rodada: bateria de curvas ponta a ponta (cores e preto e branco com marcadores)

Nove ensaios simulados (200 pacientes por braço, verdade conhecida), desenhados como figuras publicadas e digitalizados
no próprio app como um usuário faria; o erro é medido em cada etapa (`tests/validation/*curve_battery*`).

| Figura | Estilo | HR verdadeiro | HR do app | Erro do traçado (p95) |
|---|---|---|---|---|
| C1 | colorida, limpa | 0,460 | 0,46 | 0,003 |
| C2 | colorida, censura "+" | 0,624 | 0,62 | 0,003 |
| C3 | colorida, círculos vs quadrados | 0,490 | 0,51 | 0,003 |
| C4 | colorida, círculos e quadrados, JPEG 55 | 0,616 | 0,60 | 0,003 |
| N1 | preta, sólida vs tracejada | 0,582 | 0,62 | 0,006 |
| N2 | preta, sólida vs tracejada, censura "\|" | 0,702 | 0,70 | 0,004 |
| N3 | **preta, as duas sólidas, só círculos vs quadrados** | 0,603 | **1,66 → 0,61** | **0,22 → 0,003** |
| N4 | preta, sólida vs pontilhada, curvas que se cruzam | 1,029 | 1,03 | 0,006 |
| G1 | cinza, preta vs cinza, círculos vs quadrados | 0,649 | 0,64 | 0,005 |

A reconstrução a partir de pontos perfeitos ("oráculo") fica a até 0,05 do log HR verdadeiro em todas: o erro que
sobra é o do próprio método de Guyot, não do traçado. Medianas a até 0,6 mês da verdade.

**Bug B9 — duas curvas da mesma cor e estilo eram trocadas (Alto)** · `www/digitizer.js`
- Causa: o traçado automático sempre começa no canto superior esquerdo (onde toda curva de sobrevivência começa) e
  segue a linha mais próxima; o clique do usuário só definia a cor. Duas curvas pretas sólidas nascem juntas em (0, 1),
  e o traçado seguia a do outro braço — o segundo braço, com "ignorar curvas salvas", pegava a que sobrou.
- Impacto: **o HR saía invertido** (1,66 em vez de 0,60) sem nenhum aviso — figuras em preto e branco em que os grupos
  se distinguem só pelo marcador de censura são comuns em artigos.
- Correção: depois de traçar, o app confere se o traçado passou onde o usuário clicou; se não passou, traça de novo
  ancorado no clique (para a direita e para a esquerda) e avisa. Nas outras 8 figuras o resultado ficou idêntico.
- Validar: `bash tests/run_browser.sh curve_battery` (sem a correção, N3 falha: 98% dos pontos na curva errada).
