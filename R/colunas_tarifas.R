#' Dicionario das colunas tarifarias
#'
#' Significado, tipos e origem das principais colunas retornadas pelo pacote.
#' Colunas adicionais da planilha podem ser preservadas por [ler_anexo()] e
#' [fim_vigencia()]. Nem todas as funcoes retornam todas as colunas abaixo.
#'
#' @section Identificacao e descricoes:
#' \describe{
#'   \item{ncm}{Texto sem pontuacao, normalmente com oito digitos. O Anexo III
#'     pode conter codigos raiz mais curtos. Zeros iniciais sao preservados.}
#'   \item{no_ex}{Texto com o numero do destaque Ex, padronizado com tres
#'     digitos. Ausencia indica que o registro nao especifica destaque.}
#'   \item{anexo, nome_anexo}{Numero romano em minusculas e nome do anexo no
#'     catalogo e nas buscas. `fim_vigencia()` acrescenta somente `anexo`.}
#'   \item{lista}{Nome da lista de excecao; na consolidacao, nomes separados
#'     por virgula quando houver medidas em mais de uma lista.}
#'   \item{descricao_ncm}{Descricao da propria fonte na leitura dos Anexos
#'     I e II. Nas tarifas e buscas, vem do I, sem substituicao pelo texto do
#'     II ou das listas. Nas buscas do Anexo III, recebe `NA`.}
#'   \item{descricao_tec_concatenada}{Descricao formada com os niveis
#'     hierarquicos do Anexo I, a partir da posicao.}
#'   \item{descricao}{Texto da propria lista em `ler_anexo()` para IV, V,
#'     VI, VIII, IX, X e XI, e em `fim_vigencia()`. Preservado para Ex,
#'     codigo integral e quota.}
#'   \item{descricao_ex}{Nas buscas e em `ex_tarifarios()`, copia somente
#'     a descricao da lista quando ha Ex indicado em `no_ex`. Sem Ex ou sem
#'     descricao na lista, recebe `NA`. Nao usa nem concatena a descricao
#'     do Anexo I. Nas buscas, I, II e III recebem `NA`.}
#'   \item{bkbit}{Marcacao da NCM como bem de capital (BK) ou de informatica e
#'     telecomunicacoes (BIT), quando informada nos Anexos I e II. Nas tarifas
#'     e buscas vem do I; os valores de cada fonte permanecem preservados.}
#' }
#'
#' A indicacao de Ex segue a presenca de `no_ex`: `NA`, vazio apos remover
#' espacos e hifen sao ausencias. Zeros a esquerda sao preservados. Quota
#' preenchida, sozinha, nao preenche `descricao_ex`. Nas planilhas de 04/11 e
#' 11/11/2026 nao foram observados `0` ou `000`; esses valores continuam
#' tratados como preenchidos pela regra existente, sem validar a numeracao
#' legal nem reinterpreta-los silenciosamente como ausencia.
#'
#' @section Aliquotas e quotas:
#' \describe{
#'   \item{tec, teb}{Aliquotas percentuais da TEC e da Tarifa Externa
#'     Brasileira. Na tabela de tarifas aplicadas sao numericas.}
#'   \item{aliquota}{Percentual da lista ou do Anexo II, como texto no leitor,
#'     Ex e vencimentos. Nas buscas e numerica e pode representar a TEC do I.}
#'   \item{tarifa_aplicada}{Percentual numerico consolidado: lista de excecao
#'     vigente para NCM integral sem quota, depois TEB e, na ausencia, TEC.
#'     Nao representa automaticamente a tarifa especifica de cada Ex ou quota.}
#'   \item{quota, unidade_quota}{Quantidade e unidade informadas na fonte,
#'     como texto. O pacote nao calcula o saldo disponivel da quota.}
#'   \item{contagem_quota, contagem_ex}{Numero de registros vigentes com
#'     quota ou destaque, respectivamente; nao sao volumes de quota.}
#'   \item{ncm_integral}{Indicador 0/1 de presenca de registro sem Ex.
#'     Um registro integral com quota nao substitui a tarifa geral.}
#' }
#'
#' @section Atos e suas datas:
#' \describe{
#'   \item{ato_de_inclusao}{Atos de inclusao do Anexo II e listas de excecao.}
#'   \item{resolucoes}{Referencias normativas do Anexo I, nao necessariamente
#'     atos de inclusao.}
#'   \item{ato}{Campo das buscas que reune essas referencias normativas.
#'     Uma celula pode mencionar varios atos.}
#'   \item{data_do_ato_de_inclusao}{Data do ato de inclusao, de classe `Date`,
#'     nas listas e nas saidas derivadas quando aplicavel.}
#'   \item{data_do_ato}{Nome da coluna de data em [buscar_ncm()] e [buscar_ato()].}
#' }
#'
#' Na leitura individual dos anexos IV, V, VI, VIII, IX, X e XI, a coluna
#' so e retornada se existir na aba. O XI segue a mesma regra do V. Nas
#' buscas e saidas consolidadas com essa coluna, dados sem data recebem `NA`.
#'
#' O Anexo VII correspondia a Lista Covid. A
#' [compilacao oficial da Resolucao Gecex 272/2021](https://www.gov.br/mdic/pt-br/assuntos/camex/resolucoes/gecex/resolucoes-compiladas/resolucao-gecex-no-272-de-19-de-novembro-de-2021-compilada)
#' registra fim de vigencia em 31/03/2024 e revogacao expressa pela Resolucao
#' Gecex 592/2024. A aba VII nao consta das planilhas oficiais de 04/11/2026
#' e 11/11/2026 verificadas. O pacote nao suporta VII: a leitura explicita
#' rejeita esse argumento e as consultas consolidadas nao o incluem, mesmo
#' se houver uma aba historica. A compatibilidade com arquivos sem XI nao
#' significa cobertura da antiga Lista Covid. Nao ha coluna VII a migrar
#' nas planilhas verificadas; eventual suporte historico exigiria adaptacao
#' e validacao especificas.
#'
#' A conversao padrao aceita datas simples em formatos brasileiro e ISO
#' ou seriais inteiros do Excel (origem `1899-12-30`). Hifen, ausencias e
#' valores nao interpretaveis retornam `NA`, sem aviso especifico. O pacote
#' nao seleciona a maior data quando ha varias datas na mesma celula.
#'
#' Na consolidacao e em `tarifas_aplicadas(detalhar = TRUE)`, ato, datas dos
#' atos e vigencias pertencem ao registro integral sem quota que determina a
#' tarifa geral. Quando houver somente Ex ou quota, esses metadados sao `NA`.
#'
#' @section Vigencias e ausencia de prazo individual:
#' `inicio_de_vigencia` e `termino_de_vigencia` sao colunas de classe `Date`.
#' [tarifas_vigentes()] inclui ambos os limites e usa a data da consulta.
#' [tarifas_futuras()] seleciona inicios posteriores a essa data.
#'
#' `9999-12-31` (31/12/9999) e uma **sentinela de ausencia de prazo individual
#' conhecido na fonte**, usada quando o termino esta ausente, vazio ou como
#' hifen. Nao e uma data real de expiracao, nem garantia de vigencia indefinida.
#' Nao deve ser confundida com o limite normativo de utilizacao de uma lista,
#' como 31/12/2028 para a Letec+. O pacote nao insere esse limite na coluna de
#' termino individual. [fim_vigencia()] exclui a sentinela dos vencimentos.
#'
#' A sentinela nao e usada para datas ausentes de atos ou de inicio de vigencia.
#'
#' @section Outras colunas:
#' `regra` identifica a tabela de origem no Anexo III. `obs` preserva
#' observacoes, quando fornecidas pela funcao. Colunas como
#' `setor_do_produto_divisao_isic` provem da planilha e podem variar entre anexos.
#'
#' @section Migracao de nomes e arquivos antigos:
#' Arquivos antigos sem XI continuam aceitos pelas consultas consolidadas;
#' a leitura explicita de XI continua exigindo a aba.
#'
#' Renomeacoes: `descricao_tec` no I e nas tarifas, e `descricao` nas
#' buscas, passam a `descricao_ncm`. O II tambem passa de `descricao` para
#' `descricao_ncm`. Em `ex_tarifarios()`, `descricao` passa a `descricao_ex`.
#' Nas listas e vencimentos, `descricao` conserva seu nome. `aliquota_aplicada` no II e
#' `tarifa_ex` nos Ex passam a `aliquota`. No II, `atos_de_inclusao` passa a
#' `ato_de_inclusao` e `bit_bk` a `bkbit`. No catalogo, `numero_anexo` e
#' `nome_abreviado_anexo` passam a `anexo` e `nome_anexo`. Os nomes antigos
#' deixam de ser retornados. Tipos e valores dessas colunas sao preservados.
#'
#' `descricao_ex` nas buscas e uma coluna adicional em relacao a 0.8.0.
#' Para quem testou versoes intermediarias deste branch, `descricao_medida`
#' passa a `descricao_ncm` no II, a `descricao_ex` nas buscas/Ex e volta a
#' `descricao` nas listas/vencimentos. Nas buscas sem Ex, agora recebe `NA`.
#'
#' @section Ordem das colunas:
#' A ordem relativa das colunas preexistentes na 0.8.0 e preservada,
#' considerando as renomeacoes acima. `descricao_ex`
#' fica imediatamente antes de `descricao_ncm` nas buscas. Novas colunas podem deslocar posicoes numericas.
#'
#' Na leitura individual com [ler_anexo()], `lista` permanece na ultima
#' posicao. A data do ato ocupa a posicao da coluna de origem, se presente.
#' Os filtros de vigencia preservam a ordem da entrada.
#'
#' As outras funcoes mantem suas ordens proprias: `lista` nao precisa ser
#' a ultima coluna. [fim_vigencia()] preserva a ordem da uniao dos anexos,
#' que pode diferir da leitura individual. Prefira selecionar colunas por
#' nome, especialmente ao migrar entre versoes ou trocar a planilha.
#'
#' @name colunas_tarifas
#' @seealso [ler_anexo()], [buscar_ncm()], [buscar_ato()], [ex_tarifarios()],
#'   [detalhar_listas_excecao_vigentes()], [tarifas_aplicadas()], [fim_vigencia()]
NULL
