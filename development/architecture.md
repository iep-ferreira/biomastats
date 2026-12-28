# Arquitetura e diretrizes de analise

## Regra obrigatoria para toda funcao nova ou refatorada

**Herdar primeiro; pedir somente decisoes que o objeto de entrada nao contem.**
Esta regra vale para todas as novas funcoes e etapas intermediarias, incluindo
vetorizacao, redes e objetos destinados a exportacao; nao e uma particularidade de land_to_graph.

> Removemos `plot_options`: a funcao obtem colecao, classes, CRS e resolucao
> do objeto de mapas e cruza os codigos com `dict_build()` para nomes e cores.

- Cada etapa recebe diretamente os objetos publicos da etapa anterior, sem
  exigir scripts de adaptacao, duplicacao de metadados ou reconstrucao manual
  de estatisticas, tabelas, legendas e geometrias. O contrato deve documentar
  entradas aceitas, campos herdados, perdas de informacao e saidas reutilizaveis.
- Colecao vem de `load_rasters()` e aceita texto ou numero. Classes sao
  identificadas por codigo numerico. Nomes pt/en, grupos e paleta vem do
  dicionario da colecao; nunca de uma nova lista de opcoes de apresentacao.
  Os mesmos contratos internos de colecao/dicionario sao compartilhados pelas
  novas funcoes, evitando implementacoes divergentes.
- CRS, resolucao e anos vem dos rasters/metadados recebidos. A saida espacial
  conserva o CRS de origem por padrao; reprojecao exige uma escolha explicita.
  Se um unico ano torna a selecao inequivoca, nao e preciso informa-lo.
  Uma etapa que aceita intervalos herda os limites quando nao sao informados.
- Parametros adicionais representam decisoes analiticas (vizinhanca, peso,
  dissolucao, selecao temporal). Titulos, temas e escalas sao
  alterados nos objetos ggplot retornados. Nao criar `plot_options` ou APIs
  paralelas para informacoes ja presentes no objeto ou no dicionario.
- Cada transformacao preserva colecao, selecao de classes, dicionario e
  proveniencia (anos, CRS e resolucao de origem, unidades e convencoes), mesmo
  quando nao conserva os rasters originais. A selecao temporal deve indexar
  os anos do objeto de entrada, nunca presumir que o primeiro raster corresponde
  ao primeiro ano solicitado.
- Reclassificacao binaria de varias classes perde a identidade original por
  pixel. A vetorizacao registra o conjunto selecionado, mas nao inventa codigo,
  nome ou cor unicos para um fragmento misto. Fundo nao recebe a identidade da
  classe selecionada. Objetos legados sem colecao sao explicitamente incompletos;
  nao presumir uma colecao para preencher nomes ou cores.
- Preservar tipos padrao (`sf`, `ggplot`, `igraph`, matrizes e data.frames).
  Serializar e recuperar deve conservar o contrato e permitir exportacao sem
  refazer a analise. Formatos externos que nao conservam atributos R devem
  transportar as chaves em colunas e ter as limitacoes documentadas.
- Testes devem cobrir o encadeamento real entre funcoes, heranca de metadados,
  cores equivalentes ao dicionario, CRS herdado/reprojetado, selecao temporal e
  recuperacao RDS/exportacao. Exemplos locais devem demonstrar esse mesmo fluxo
  usando apenas funcoes publicas e operacoes padrao dos objetos retornados.

## Contratos nativos, dicionario e interoperabilidade

- Toda etapa necessaria ao fluxo analitico deve estar em funcoes do pacote.
  Exemplos e testes locais apenas chamam a API publica: nao devem corrigir
  resultados, recalcular estatisticas nem reconstruir visualizacoes que
  constituem funcionalidades oferecidas pelo pacote.
- `dict_build(collection)` e a fonte unica para identidades, nomes em portugues
  (`classe`, `grupo`), nomes em ingles (`class`, `group`) e cores (`color`).
  O codigo numerico e a chave de ligacao entre rasters, matrizes, tabelas e
  grafos; rotulos traduzidos nunca devem substituir essa chave.
- Tabelas e objetos analiticos preservam ambos os idiomas. A escolha de idioma
  altera a apresentacao. Cores sao herdadas do dicionario da colecao informada
  por load_rasters; a API analitica nao exige paleta ou rotulos adicionais.
  A paleta original do dicionario continua registrada. Codigos desconhecidos
  permanecem identificaveis e recebem fallback explicito, sem inferir classes.
- Resultados devem ser objetos prontos para reuso (data.frame, matrix, sf,
  igraph, ggplot e htmlwidget), com metadados de parametros, colecao, CRS,
  resolucao, unidades e versao do contrato. Serializacao RDS deve permitir
  recuperar e exportar a analise sem acessar novamente os rasters originais.
- As funcoes analiticas novas retornam os resultados prontos em memoria;
  nao criar uma funcao propria de exportacao nem argumentos de formato, caminho
  e sobrescrita na analise. A escrita usa os metodos padrao dos objetos:
  `ggplot2::ggsave()` para graficos personalizaveis pela gramatica ggplot2,
  `saveRDS()/readRDS()` para a analise completa, `utils::write.csv()` para
  tabelas, `igraph::write_graph()` para redes, `htmlwidgets::saveWidget()` para
  widgets e `sf::st_write()` para vetores. CSV deve conservar chaves e nomes
  UTF-8; RDS conserva o contrato completo. O suporte SHP preexistente de
  reclass_to_polygons continua documentado no seu contrato.
- Graficos devem aceitar opcoes documentadas de apresentacao e continuar
  editaveis na gramatica ggplot2. Grafico estatico e widget sao objetos
  independentes: alteracoes posteriores em um nao alteram automaticamente o
  outro. Titulos devem ser editaveis com `ggplot2::labs()` apos a analise; nao
  entram em opcoes especificas da funcao. Todo grafico estatico inclui uma
  legenda de classes com codigo e nome localizado, para conservar a leitura
  em impressao quando os nos usam apenas codigos. Amostras de cor devem ter
  tamanho fixo e visivel, sem imprimir codigos hexadecimais. A exportacao
  reutiliza os objetos fornecidos.

`land_to_graph()` implementa essas diretrizes com `language`, sem
`plot_options`: colecao (texto ou numero), classes presentes, CRS e resolucao
vem do objeto de load_rasters; nomes e cores vem de dict_build. Um unico ano
e herdado automaticamente; varios anos exigem selecao. Titulos, temas e
escalas sao personalizaveis nos ggplots retornados.
Retorna `biomastats_land_graph`, incluindo `class_dictionary`,
`metadata`, tabelas, matrizes, igraph e quatro visualizacoes prontas. Os
resultados podem ser personalizados e salvos diretamente pelas ferramentas
padrao do R, inclusive apos readRDS. A analise nao escreve arquivos.
O ranking de fronteiras e retornado como `edge_plot`, sem montagem externa.
Contagens de adjacencia e comprimentos conservam suas convencoes documentadas;
personalizacao e exportacao nao mudam os valores calculados.

## Fluxo espacial existente

### Conectividade de fragmentos: land_connectivity e patch_imp_fast

`land_connectivity()` recebe os sf ou listas temporais de reclass_to_polygons,
inclusive apos readRDS. Nao procura o ultimo arquivo nem depende de scripts,
coluna de habitat por posicao ou escrita/releitura de shapefiles. Herda
identidades, paleta, ano, selecao, CRS e proveniencia. Somente value=1 entra
quando a coluna existe; varios anos exigem escolha explicita. Fragmentos
invalidos ou com sobreposicao de interiores sao recusados, sem reparo/dissolucao
implicitos. IDs sao preservados em tabelas, sf, matrizes e vertices do grafo.

O limite do estudo segue de load_rasters$shape para biomastats_metrics$boundary
e para o atributo boundary dos poligonos. A conectividade o herda para seus
denominadores. Sem limite, usa fecho convexo do habitat, identificado como
aproximacao nos metadados. boundary explicito pode substituir o herdado.

Distancias minimas entre bordas sao calculadas uma vez e reutilizadas nos
limiares e remocoes. A analise precisa de metros: conserva projecoes metricas
ou transforma uma copia para UTM local, com limites espaciais documentados.
source_polygons conserva as geometrias originais; metadados registram CRS
de origem/analise, area do limite e unidades. Esta copia metrica nao altera o
contrato da vetorizacao, que continua herdando seu CRS por padrao.

O motor fica em `R/connectivity_engine.R`, compartilhado por land_connectivity
e patch_imp_fast. NC, LNK, SLC, MSC, CCP, LCP, CPL, ECS e AWF reproduzem o
lconnect 0.1.2. IIC segue a definicao de Pascual-Hortal & Saura (2006): soma
todos os fragmentos, inclusive i = j e os isolados (o lconnect os omite em
R/con_metric.R, linhas 188-194). O valor do lconnect continua em IIC_lconnect, e
`iic_rule = "lconnect"` reproduz a priorizacao original apenas para comparacao.
PC (Saura & Pascual-Hortal 2007) usa a probabilidade maxima de caminho,
exp(-k d*), com d* por Dijkstra; arestas com dois ou mais desvios estritamente
mais curtos sao podadas sem alterar d* de G nem de G - r. PC e AWF usam k
calibrado por `k` ou `p_ref`/`d_ref` (padrao: p = 0,5 a max_dist / 2).

A importancia de IIC e PC usa a decomposicao de Saura & Rubio (2010):
intra (a_r^2) e fluxo em forma fechada; o conector e recalculado so para os
fragmentos que estao em algum melhor caminho entre outros dois, e so entre
esses pares. `method = "removal"` mantem a remocao explicita como referencia.
AWF usa operacoes matriciais e diagonal zero, e sua importancia e toda fluxo.
patch_imp_fast e API publica para objetos lconnect ja existentes e retorna
pimp sem escrita, com `fractions` e os atributos index, k, method, iic_rule,
pruned e edges.

A poda do PC e opcional (`prune`): "auto" poda redes densas (>= 50 fragmentos e
>= 25% dos pares com ligacao finita), TRUE e FALSE forcam; o resultado e o mesmo,
so o tempo muda. A remocao explicita monta o grafo (podado ou nao) uma vez e
apaga um vertice por remocao, o que a regra das duas testemunhas mantem exato.

Paralelizacao (`parallel`): o teste de candidatos e o conector de cada fragmento
formam um laco unico, dividido em blocos (cerca de 4 por processo) e distribuido
com future.apply; a poda divide os fragmentos intermediarios em blocos. FALSE e
o padrao; TRUE herda o plano do usuario; um numero abre um plano multisession
temporario e restaura o anterior (em land_connectivity, uma vez para todos os
limiares). Os processos carregam o pacote instalado: os testes de paralelismo
(no maximo 2 processos) rodam no R CMD check, mas falham com
pkgload::load_all() se a versao instalada for anterior a esta implementacao.

As convencoes devem ficar explicitas: NC usa agrupamento <= limiar; LNK, grafo
exploratorio, IIC e CPL usam < limiar, incluem contatos de distancia zero e
preservam todos os fragmentos. Campos cluster_lconnect, component, iic_included,
graph_components e isolates distinguem essas interpretacoes em empates/contatos.
AWF usa todos os pares e seu limiar controla o decaimento. Se o indice inicial
for zero, a priorizacao por remocao e matematicamente indefinida: patch_imp_fast
retorna NaN por fragmento e anexa status "undefined_baseline" ao objeto pimp.
O mesmo status se aplica a uma paisagem de um fragmento, que nao tem ranking
relativo. CPL sem pares conectados e NA. A matriz de distancias e densa, e a
poda do PC custa n^3 operacoes; paisagens muito grandes requerem outro desenho.

O resultado biomastats_connectivity (metadata$schema_version 1.3) oferece
scenarios com objetos lconnect, pimp e igraph, sf enriquecido por limiar (dX e
fracoes dX_intra, dX_flux, dX_connector), fraction_metrics em formato longo,
matrizes, tabelas e seis ggplots: grafo espacial, componentes, importancia,
fracoes, mapa do conector e resposta ao range de distancias. Textos passam por
`.tr()`. Cores de habitat vem do dicionario; componentes usam paleta categorica
propria e importancias usam escala continua. Nenhuma identidade individual e inventada
para habitat composto de classes fundidas. O desenho de ligacoes entre pontos
interiores e apenas ilustrativo, sem inferir corredores ou distancia centroide.
Os objetos sao serializaveis e salvos por ferramentas padrao do R.

O exemplo executavel esta em
`testes-manuais/modulos/teste-modulo-conectividade.Rmd`, com HTML na mesma
pasta ignorada pelo Git. Testes incluem equivalencia com con_metric/patch_imp
originais e upload_land (regra lconnect), decomposicao contra remocao e contra
Floyd-Warshall independente, poda do PC, papel de trampolim, calibracao de k,
diagonal AWF, isolados, contatos/empates de limiar, unidades, heranca de
limite, recuperacao RDS das fracoes e graficos e fluxo completo com o recorte.

### Distancias externas, custo, ECA, ligacoes e Makurhini

A matriz de distancias e a unica entrada geometrica do motor; por isso
`land_connectivity(distance = )` aceita distancias externas (matriz nomeada por
fragment_id, dist ou tabela From/To/Distance do Makurhini), validadas e
alinhadas em `.connectivity_distance()`. NA e Inf sao barreiras; assimetria
acima de 1e-6 e erro. Unidade e origem vao para metadata (schema 1.3).

`resistance_surface()` e `cost_distance()` ficam em arquivos proprios.
A superficie e um RasterLayer em memoria (serializavel e aceito por Makurhini e
gdistance), projetado em metros. A distancia nativa usa um grafo igraph dirigido
de celulas (8 vizinhos, custo = passo x media dos custos, como gdistance), com
uma origem e um sumidouro virtuais por fragmento ligados por meio passo as
celulas vizinhas fora dele: a medida vai de borda a borda e os fragmentos nao
viram atalhos gratuitos (o trampolim continua no grafo de conectividade).
Diagonais entre duas barreiras sao bloqueadas. Origens sao divididas em blocos
com `.map_chunks()`. O custo cresce com celulas x fragmentos.

ECA = A_L sqrt(indice). As fracoes da paisagem (intra, direct, step) seguem a
saida overall do Makurhini e saem de L e M ja calculados na decomposicao;
ProtConn, Prot, ProtUnconn e RelConn derivam de ECA_PC. A importancia de uma
ligacao usa o mesmo teste de caminho justo do conector, com a aresta no lugar
do vertice: so arestas que sao o melhor caminho entre suas pontas sao
candidatas, e so os pares que passam por elas sao recalculados.

`connectivity_change()` apenas reune objetos de land_connectivity por ano
(executando-os quando recebe poligonos), sem novo calculo de indices, e
produz tabelas longas e ggplots; a animacao e um objeto gganim que o usuario
renderiza. `as_makurhini()` so monta argumentos (nos com area em m2, LA, matriz,
probability/distance_thresholds equivalentes a k, pij_min = 0) e, com run =
TRUE, chama o Makurhini por `.makurhini_fun()`, via nome em variavel, porque o
pacote vem do GitHub e nao esta em Suggests. Testes comparam ECA, fracoes,
dIIC/dPC e ProtConn com o Makurhini quando ele esta instalado (fora do CRAN).

### Contexto espacial ampliado: focal e connectivity_context

O efeito de borda e tratado separando a area focal (a de estudo) do contexto
(a area focal mais um buffer). `load_rasters(context_m = )` amplia recortes,
corte e mascara e guarda a area original em `focal`; o buffer e calculado na
UTM local (`.context_buffer()`), e `source` registra a origem dos mapas para
recargas. `focal` segue o mesmo caminho de `boundary` ate os poligonos.

`land_connectivity(focal = )` nao cria motor novo: troca as areas dos
fragmentos pelo atributo focal (area dentro da area focal, zero fora) e A_L pela
area focal. O motor de decomposicao ja aceita atributos zero, entao fragmentos
do contexto viram trampolins com importancia so de conector (definicao das
areas transfronteiricas de Saura et al. 2017). As distancias continuam do
fragmento inteiro.

`connectivity_context()` (arquivo proprio) e um orquestrador sobre funcoes
publicas: obtem os mapas do maior contexto (source, mapas que ja o cobrem ou
`load_rasters()` com a origem registrada), reclassifica como `lulc_metrics()`
e vetoriza com `reclass_to_polygons(save_shp = FALSE)` uma vez por ano, roda
`land_connectivity()` no maior raio e reaproveita sua matriz (ou a de
`cost_distance()`) recortada para os menores, com os fragmentos inteiros que
tocam cada faixa. O raio 0 vetoriza o habitat mascarado pela area focal e
reproduz a analise sem contexto. Com A_L fixo e o contexto como trampolim, os
indices nao decrescem com o raio, o que torna a curva um diagnostico de
convergencia. Nada e gravado em disco. Os testes usam mapas sinteticos,
inclusive uma biblioteca local de GeoTIFF para o modo `library` de
`load_rasters()` e uma raiz local de tiles para `load_lulc()`, sem download.

A recarga nao depende de colecao: `source$loader` registra `load_rasters` ou
`load_lulc`, e `source` pode ser uma funcao `function(area, years)` para
qualquer outra fonte de mapas no mesmo formato. Colecoes sem dicionario em
`dict_build()` seguem com codigos numericos (`.context_dictionary()` devolve
NULL em vez de erro). Alvos (`targets`) sao convertidos em geometrias e, em
cada raio, reunem os fragmentos cujo interior as intersecta; a remocao conjunta
usa `.set_importance()` no grafo sem poda (a poda so e exata para remocoes
unitarias) e e comparada a soma das importancias individuais.

### Mudancas temporais: land_change

`land_change(data, years)` recebe diretamente o objeto de load_rasters e
compara dois ou tres momentos. Reutiliza os contratos internos de colecao e
dicionario; nao recebe paletas, rotulos, CRS ou resolucao duplicados. Dois ou
tres anos totais sao herdados quando years e NULL; intervalos maiores exigem
escolha explicita. Grades diferentes sao recusadas, sem reamostragem implicita.

Os resultados usam uma unica mascara de pixels validos em todos os anos
selecionados. zero e classe, NA e ausencia. Areas geograficas sao estimadas por
celula e faixa de latitude com sf; areas projetadas representam a grade com
conversao explicita das unidades do CRS. A convencao de area, o motor geografico,
o CRS, resolucao, anos e cobertura constam no resultado serializavel.

O contrato `biomastats_land_change` retorna trajectories (caminhos completos
observados), transitions, matrices (pixels, area_ha, probability), class_metrics,
interval_metrics, trajectory_metrics, coverage, node_metrics, graph, plot_data,
plot e change_plot, alem de years, class_dictionary e metadata. Com tres anos,
inclui comparacoes consecutivas e primeiro-ultimo na mesma mascara. Categorias
de trajetoria distinguem persistencia, mudanca unica, retorno e duas mudancas.
Nao inferir trajetorias multiplicando matrizes de pares.

Persistencia, ganhos, perdas, saldo, troca e componentes de quantidade e
alocacao sao medidas descritivas, nao testes de causalidade, previsoes ou
estimativas de erro de classificacao. Linhas de probability sem origem sao NA.
Saldo anual e uma media aritmetica sobre o intervalo, sem inferir eventos anuais.

O grafico bipartite/tripartite usa faixas proporcionais a area de cada trajetoria,
coloridas pela classe inicial, e blocos pela classe de cada ano. Cores e nomes
vem do dicionario; legendas usam codigos e nomes sem hexadecimais impressos.
Os ggplots aceitam labs, temas e escalas. A rede temporal e um igraph dirigido,
com atributos de classes/anos e pesos em hectares; plot_data torna os dados do
desenho acessiveis. Nenhum arquivo e escrito pela funcao. saveRDS/readRDS,
ggsave, write.csv e write_graph atuam nos objetos retornados.

O exemplo de build e analise esta em
`testes-manuais/modulos/teste-modulo-mudancas.Rmd`, com HTML na mesma pasta
ignorada pelo Git. Os testes automatizados cobrem matrizes conhecidas,
conservacao de areas e fluxos, trajetorias de retorno, mascara comum, grade,
unidades projetadas/geograficas, paleta, serializacao e recorte real do pacote.
Validacao em 14/10/2026: 328 verificacoes na suite completa, incluindo 87 para
land_change, sem falhas, erros, avisos ou testes pulados. O Rmd foi executado
com build/instalacao temporaria e gerou HTML, RDS, PNG, CSV e GraphML pelos
metodos padrao dos objetos. A rede registra partition por ano; com dois anos,
inclui tambem o atributo type usado pelas rotinas bipartites do igraph.

### Intensidade das mudancas: land_intensity

`land_intensity(data, years)` implementa a analise de intensidade de Aldwaik e
Pontius (2012) em tres niveis (intervalo, categoria e transicao) para dois ou
mais anos. Compartilha com `land_change()` a validacao, a mascara comum e as
areas (`.land_change_cells()`) e as matrizes (`.land_change_interval()`); as
equacoes ficam em `.intensity_levels()`, que recebe so matrizes e anos e pode ser
conferida contra tabelas publicadas, sem rasters.

Nomes de colunas e codigos nao mudam com `language`; as colunas `*_label` sao a
leitura no idioma escolhido, e os graficos usam os mesmos termos
(`.intensity_terms()`). Numeros dos graficos seguem o separador do idioma.

As tabelas sao longas: `process` distingue ganho e perda, e `behaviour` da o lado
da referencia (fast/slow, active/dormant, targeted/avoided). A igualdade usa
tolerancia relativa de 1e-6, por causa do ruido das areas geodesicas. Conversoes
possiveis com area zero entram como evitadas; sem ganho (ou perda) a distribuir,
`behaviour` e NA. Os desvios em hectares somam zero em cada conjunto comparado.

`tolerated_error_percent` e o erro minimo hipotetico de Aldwaik e Pontius (2013),
em % da area mapeada da classe (inclusao, acima da referencia) ou da area corrigida
(omissao, abaixo dela); no intervalo, em % da area total. Difere da "error
intensity" do artigo, relativa a area convertida: aqui a base e a dos erros de
inclusao e omissao publicados por classe. Os testes reproduzem seis valores do
artigo a partir da tabela de contingencia publicada em 2012.

Validacao: o CSV `tests/testthat/fixtures/openland-reference.csv` traz 192 valores
calculados com o OpenLand 1.0.5 (`development/gerar_referencia_openland.R`) sobre
os mapas de exemplo; a diferenca maxima foi de 1e-15. Com os dados SL_2002_2014 do
OpenLand (4 intervalos, 11 classes, 228 linhas), foi de 7e-15. O OpenLand nao e
dependencia do pacote e nenhum codigo dele foi incorporado. Duas diferencas de
contrato: ele usa a area nominal do pixel e omite o que nao ocorreu; e sua legenda
automatica ignora classes presentes so na ultima data, cujas transicoes saem das
somas, razao pela qual o script informa a legenda completa.

### Demais etapas

O projeto e um pacote R: `R/` implementa as funcoes, `NAMESPACE` publica a
API, `man/` documenta os contratos e `tests/testthat/` valida o comportamento.
`inst/` distribui mapas de exemplo, dicionarios e shapefiles.

O fluxo principal baixa/carrega mapas (`download_*`, `load_rasters*`), calcula
areas e visualizacoes (`get_area`, `land_vis`, `land_dist`) e analisa a paisagem
com `biomastats_metrics`. Esta ultima organiza os anos e chama `lulc_metrics`
para cada raster. `lulc_metrics` seleciona classes, projeta uma copia para UTM
para as metricas e devolve o raster reclassificado no CRS original.
`biomastats_metrics` agrupa esses rasters em `rec_map`, na ordem start:end.
Herda start/end de time_range quando omitidos e repassa collection,
class_dictionary e metadata, com CRS/resolucao de origem por ano. Quando ha
recorte temporal, seleciona os rasters pelos indices do intervalo original.
`reclass_map` apenas desenha esse resultado; nao realiza a reclassificacao.

Para uma classe, `lulc_metrics` preserva seu codigo (por exemplo, floresta = 3);
para varias classes, substitui os codigos selecionados por 1. A nova funcao
`reclass_to_polygons` aceita ambos os contratos e normaliza a presenca para 1
sem alterar o objeto original. Usa terra para poligonizar e sf para geometria,
reprojecao e escrita. units garante hectares mesmo quando o CRS usa pes.
O padrao `crs = NULL` conserva o CRS de cada raster. Os objetos sf incluem
code, classe, class, color, collection e classes alem das medidas geometricas;
class_dictionary e metadata ficam em atributos do sf e da lista temporal.
Uma unica classe selecionada identifica a presenca; varias classes fundidas
conservam seus codigos em classes/dicionario e deixam a identidade individual
como NA. SHP conserva as colunas; RDS conserva tambem os atributos completos.
Com `dissolve = TRUE`, os fragmentos usam `directions = 8` por padrao, como as
metricas de paisagem: pixels em contato diagonal formam um unico MULTIPOLYGON,
de modo que fragmentos distintos nao se tocam (recomendacao do Conefor).
`directions = 4` reproduz a vetorizacao anterior, por aresta.

O antigo ramo de consultas ao Overpass (`load_osm_data`, `rasterize_osm`,
`distance_to_feature`, `density_of_feature`, `integrate_feature`) foi removido
do pacote em 2026-10-18. Feicoes do OpenStreetMap vem de `load_features()`, por
extratos regionais; nenhuma consulta externa e necessaria para testar ou
executar o exemplo de floresta.

Execute `devtools::test(filter = "reclass-to-polygons")` para testar.
O exemplo executavel de build, analise e visualizacao esta em
`testes-manuais/modulos/teste-modulo-poligonos.Rmd`; ele e mantido fora do
pacote porque serve como verificacao local e nao como interface distribuida.

Validacao em 14/10/2026: `testthat::test_local(".")` passou com 90 verificacoes,
sem falhas, avisos ou testes pulados (o grupo OSM esta comentado). Dessas,
38 verificam vetorizacao, topologia, area, selecao temporal, entradas invalidas,
shapefiles e recuperacao dos pixels originais de floresta por rasterizacao.
O exemplo executado gerou 26 fragmentos e 99,81147 hectares em 1985.

Validacao dos contratos de heranca em 14/10/2026: suite completa com 254
verificacoes aprovadas, sem falhas, erros, avisos ou testes pulados. Inclui
selecao temporal correta nas metricas, paleta/dicionario compartilhados,
CRS herdado e reprojecao explicita, presenca/fundo, classes fundidas,
preservacao de partes geometricas e recuperacao por SHP/RDS. Os dois exemplos
locais (poligonos e adjacencias) sao renderizados pelo Rmd com build e
instalacao temporaria do pacote.

## Series anuais de uso e ocupacao: land_time_series

### Etapas separadas de inferencia serial

Os gráficos seriais avaliam a curva do modelo em uma malha interior densa,
sem alterar nem imputar observações. Diagnósticos e projeções mantêm um gráfico
de referência do ajuste. Densidade do limiar probabilístico, faixa de transição
(quantis 10%–90%) e IC bootstrap do centro são objetos distintos e identificados.
As tabelas `curve`, `kernels` e `transition_bands` são retornos nativos.
A correlação permite níveis, diferenças e resíduos de tendências lineares;
Pearson retorna separadamente o p-valor convencional e a aproximação serial
AR(1).

`land_time_series()` prepara exclusivamente o objeto temporal nativo, mantendo
`data`, `class_dictionary` e `metadata` herdados de `get_area()`. Nenhuma
seleção de modelo, correlação ou projeção deve ser executada implicitamente nessa
etapa. A API analítica é composta por objetos serializáveis e interoperáveis:

- `series_correlation()` recebe duas classes escolhidas, plota as duas séries e
  retorna uma medida de associação com significância. Com várias classes (ou
  nenhuma indicada), testa todos os pares pedidos como uma única família e
  acrescenta o p-valor ajustado para testes múltiplos (`p_adjust`: Holm ou
  Benjamini-Yekutieli, válidos sob dependência).
- `series_fit_regime()` recebe uma classe e um modelo explícito. `segmented`,
  `bent_cable`, `prob_bent_uniform` e `prob_bent_logistic` mantêm continuidade;
  os dois últimos são bent-cables probabilísticos com limiar aleatório.
- `series_diagnostics()` recebe o ajuste e concentra qualidade, ACF/PACF
  residual e Ljung--Box.
- `series_adequacy()` recebe o ajuste e indica se ele é válido: linearidade dos
  regimes, sobreposição de transições, resíduos e valores discrepantes. A
  inferência com autocorrelação fica em `R/series_inference.R`, compartilhada com
  `series_fit_regime()`.

Cada etapa devolve tabelas, metadados, dicionário e ggplots editáveis. Arquivos
devem ser salvos pelo usuário a partir desses retornos, preservando a gramática
do ggplot2 e evitando scripts externos ao pacote.

`get_area()` preserva a API preexistente (Years, Occupied area, aggregate_data,
time_series, collection), acrescentando atributos metadata/class_dictionary no
resultado, na tabela e no ggplot. A tabela conserva area para apresentacao e
area_raw sem arredondamento para inferencia. Areas sao km2 calculadas por
terra::cellSize, incluindo correcao de projecao. Classes ausentes recebem zero
apenas em anos com pixels observados; anos inteiramente sem dados permanecem NA.
Metadados registram cobertura e se a grade/mascara espacial e identica entre anos.
Variacao de suporte espacial gera aviso na analise; nao deve ser confundida com
mudanca de uso. Colecao, nomes e cores continuam derivados de dict_build.

`land_time_series(get_area(mapas)$time_series)` aceita diretamente o grafico,
o resultado completo de get_area ou sua tabela. Atributos sao recuperados da
tabela se a manipulacao de um ggplot os remover. Tabelas externas sem metadados
usam unidade desconhecida e rotulos neutros: nao presumir colecao. Anos faltantes
viram NA; nao interpolar nem transformar ausencia de observacao em ausencia de
classe. Series incompletas ou com menos de oito anos nao recebem modelos, mas
mantem estatisticas descritivas e status explicitos. Series constantes recebem
projecoes constantes sem intervalos inferenciais.

O projeto de IC de Beatriz Munari (2022), secoes 4.2-4.3, fundamenta o modelo
quadratico bent-cable. A implementacao atual usa maxima verossimilhanca Gaussiana
estacionaria completa, erros independentes ou AR(1), selecao AICc/AIC/BIC e de zero
a cinco transicoes conforme suporte amostral (padrao maximo dois). Nao implementa
MCMC, Stan, AR(k) geral ou toda a familia de limiares aleatorios do projeto.
A otimizacao multistart e deterministica e sujeita a otimos locais. Cada regime
externo requer min_segment observacoes, transicoes nao se sobrepoem, gamma >=
0.05 ano e |rho| <= 0.98. Criterios contam coeficientes, centros, larguras, rho
e variancia; convergencia e solucoes na fronteira sao registradas.

As tabelas retornam resumo descritivo, inclinacao robusta de Sen, variacoes
anuais, candidatos, modelos completos, coeficientes/covariancia condicional,
transicoes, residuos/inovacoes, diagnosticos, correlacoes e projecoes. A faixa
q20-q80 e a regiao transiente do limiar uniforme (tau +/- 0.6*gamma), nao um
intervalo de confianca do centro. Pearson/Spearman incluem niveis, diferencas e
residuos; p-valores e ajuste (Holm ou BY) sao exploratorios diante da autocorrelacao,
selecao e natureza composicional das areas. Diferencas de area nao substituem
as matrizes de transicao espacial de land_change.

Validacao reserva anos finais e refaz selecao/ajuste somente no prefixo de treino,
comparando RMSE/MAE com referencia ingenua. Projecoes extrapolam o regime final
com decaimento do residuo AR. Intervalos condicionais incluem inovacao e
covariancia dos coeficientes, mas excluem incerteza de transicoes, rho e selecao.
Nao truncar previsoes negativas nem impor conservacao por normalizacao silenciosa;
retornar flags e totais para inspecao. Ljung-Box e diagnostico indicativo.

Graficos de perfis, transicoes, variacoes, diagnostico e projecoes herdam cores
e legendas codigo/nome; a matriz de correlacoes usa escala numerica propria e
rotulos completos. Todas as saidas sao serializaveis por saveRDS/readRDS e os
graficos personalizaveis via ggplot2. Sem funcao de exportacao ou scripts auxiliares
no fluxo do usuario. Exemplo local: testes-manuais/modulos/teste-modulo-series-temporais.Rmd
com HTML na mesma pasta, ignorado pelo Git. Documentacao Rd deve ser gerada de
forma restrita aos arquivos alterados, evitando reformatar outras paginas.

### Regimes com múltiplas transições e correlação por objetivo

- `series_fit_regime()` ajusta de 0 a `max_breaks` transições (padrão 3) e
  usa o número sustentado por um teste por simulação com erros autocorrelacionados
  (`criterion = "test"`, padrão), ou o de menor AICc/AIC/BIC; `breaks = k` fixa o
  número. O bootstrap recomendado é `"ar1"`. Mínimos quadrados
  perfilados: coeficientes lineares exatos dados centros e escalas, refinados por
  L-BFGS-B a partir de uma grade, com separação mínima entre centros. Todos os
  candidatos ficam em `model_table`.
- Para U-BC e L-BC, `kernels` contém a densidade/CDF do limiar de cada transição e
  `transition_bands` os quantis 10%–90%. Os gráficos sempre mostram a curva
  ajustada avaliada em malha interior densa, sem criar observações.
- `change_points` traz estimativa pontual, IC bootstrap percentil (residual ou em
  blocos), escala, faixa e inclinações antes/depois de cada centro.
- Textos não ASCII nos gráficos usam escapes `\u` no código-fonte. Cores do
  dicionário ficam nos preenchimentos; cores muito claras são escurecidas apenas
  em linhas e contornos.

### Regras de organização e apresentação (obrigatórias)

- **Um arquivo por função exportada.** Cada função pública fica em
  `R/<nome_da_funcao>.R`, com seu bloco roxygen e os auxiliares internos que só
  ela usa; o Rd correspondente aponta para esse arquivo. Auxiliares
  compartilhados por várias funções ficam em arquivos internos nomeados pelo
  tema (por exemplo, `R/series_presentation.R`). No módulo temporal:
  `land_time_series.R`, `series_correlation.R`, `series_fit_regime.R`,
  `series_diagnostics.R` e `series_adequacy.R`.
- **Legendas sempre em pt e en.** Toda função que gera gráficos recebe
  `language = c("pt", "en")`, e todos os textos (eixos, legendas, subtítulos,
  notas) passam pelo seletor interno `.tr()`. Funções que recebem um objeto
  ajustado herdam o idioma dele, mas aceitam `language` explícito.
- **Associação enxuta.** `series_correlation()` apenas representa as duas séries
  e uma medida de associação com significância (Pearson, Spearman ou Kendall
  sobre níveis, diferenças ou resíduos sem tendência; `p_serial` AR(1) para
  Pearson). O ajuste para testes múltiplos só existe para vários pares na mesma
  chamada, porque depende do número de testes; o contrato de um único par não
  muda. Análises adicionais ficam a cargo do usuário, a partir de `data`.
- **Somente R.** Edições, testes, documentação e renderização usam R e
  ferramentas do pacote; não introduzir scripts em outras linguagens.

## Diversidade das classes: class_diversity

`class_diversity()` (arquivo `R/class_diversity.R`) recebe a saída de
`get_area()` — resultado completo, `time_series` ou `aggregate_data` — pelo
mesmo contrato de entrada das séries (`.series_input`), herdando dicionário,
cores, unidade e metadados. Classes são tratadas como espécies e áreas
(`area_raw`, sem arredondamento) como abundâncias. Por ano, retorna riqueza,
entropia de Shannon e seu máximo, equitabilidade de Pielou, entropia relativa ao
total de classes da série, números de Hill (q = 0, 1, 2), Simpson (D, 1 − D,
1/D e equitabilidade), Berger-Parker com a classe dominante e a dominância
log(S) − H'. A tabela `contributions` decompõe a entropia em −p log p por classe
e soma exatamente `shannon`. `base` define a unidade das entropias (nats, bits
ou dits); números de Hill são sempre em classes efetivas. `min_area` descarta
classes residuais e `classes` restringe o conjunto antes do cálculo das
proporções. Anos sem pixels válidos ficam NA. Gráficos (`indices`, `hill`,
`contribution`, `dominance`) seguem as cores do dicionário e têm legendas pt/en.
Teste manual: `testes-manuais/modulos/teste-modulo-diversidade.Rmd`.

## Métricas de fragmentos na grade nativa: fragment_metrics

Regra obrigatória: **métricas espaciais são calculadas na grade de origem, sem
reprojetar rasters.** Reprojetar reamostra pixels e altera área e topologia dos
fragmentos (no recorte de exemplo, floresta 1985: 99,58 ha e 20 fragmentos na
grade nativa contra 97,71 ha e 21 fragmentos após reprojeção para UTM).

- Motor interno em `R/landscape_geometry.R`: área de cada pixel por
  `terra::cellSize` (geodésica em grades geográficas; área verdadeira em grades
  projetadas); bordas medidas no elipsoide WGS84 (arcos de paralelo e meridiano
  de cada linha) em grades geográficas e, em grades projetadas, pelo tamanho do
  pixel em metros corrigido pelo fator de escala local (exato em projeções
  conformes). Unidades lineares do CRS (pés, metros) são convertidas a metros.
- Zona UTM e hemisfério são detectados do centro da grade (`.utm_from_raster`),
  apenas para registro em `metadata`. Os argumentos `zone` e `hemisphere` de
  `lulc_metrics()` e `biomastats_metrics()` ficam obsoletos e são ignorados.
- `fragment_metrics()` (arquivo próprio) identifica fragmentos com
  `landscapemetrics::get_patches` (8 vizinhos por padrão; mesma partição de
  `terra::patches`, muito mais rápida em grades grandes) e retorna, por fragmento, área,
  perímetro, área núcleo, índices de forma (incluindo o `shape` do
  landscapemetrics, 0,25 P/√A), dimensão fractal, centroide ponderado pela área
  (CRS herdado e lon/lat), raio de giração, alongamento e orientação do eixo
  principal, extensão e distância borda a borda ao vizinho mais próximo; e, por
  classe e ano, estatísticas distribucionais (quantis, assimetria, Gini, LPI,
  mesh, densidades). Métricas do landscapemetrics podem ser anexadas na mesma
  grade; as padrão (AI, coesão, clumpy) não dependem de unidade.
- A vetorização usa a rotina compartilhada `.vectorize_raster()` (a mesma de
  `reclass_to_polygons()`), apenas quando necessária: distância entre
  fragmentos (geodésica via s2 em grades geográficas) e geometrias de saída.
- `lulc_metrics()` usa o mesmo motor e mantém o formato de tabela do
  landscapemetrics; `biomastats_metrics()` herda as melhorias sem mudar a API.
- Transformações de coordenadas ficam restritas a pontos (centroides para
  lon/lat; centro da grade para a zona UTM).

## Camadas externas: lulc, feições e meio físico

Funções (um arquivo cada): `layer_catalog()`, `load_lulc()`, `load_features()`,
`load_physical()`, `feature_raster()` e `distance_to_nearest()`. Infraestrutura
interna compartilhada em `R/layer_sources.R`.

- **Mesma área de referência.** Todas recebem o objeto de mapas (ou o mesmo
  shapefile) e herdam limite, grade, CRS e ano. `load_lulc()` devolve o mesmo
  objeto de `load_rasters()` (`shape`, `time_range`, `raster` com
  `RasterLayer` em memória, `collection`), com `collection = "esa_worldcover"`
  reconhecida por `dict_build()` e pelo contrato de coleção; as funções de
  análise de uso e ocupação funcionam sem adaptação.
- **Fontes gratuitas, sem chave, mundiais:** ESA WorldCover e Copernicus DEM
  (COG com leitura só da janela), SoilGrids (WCS com recorte), OSM por extrato
  regional `.osm.pbf` (Geofabrik ou openstreetmap.fr, escolha automática do
  menor extrato que contém a área, cache local, sem Overpass) e Overture
  (índice STAC por release em cache, leitura só dos arquivos que cruzam a área).
- **Ano de catálogo acessível:** `layer_catalog()` lista versão e ano de cada
  fonte; cada carregamento registra a versão e o ano efetivamente lidos
  (`metadata$status` ou `status`): ano do WorldCover, data do extrato OSM
  (cabeçalho HTTP), release do Overture, versão do DEM e do SoilGrids.
- **Regra de 5 s (H).** Cada requisição que não responde em `timeout` segundos
  (padrão 5, opção `biomastats.timeout`), falha ou sofre limitação faz pular só
  o seu bloco: valor `NULL`, status `skipped` e mensagem; a análise continua.
  Leituras remotas pelo GDAL são precedidas por checagem rápida (`curl`, HEAD),
  pois o GDAL faz novas tentativas internas. Downloads grandes continuam
  enquanto há fluxo de dados e são abortados se pararem por `timeout` segundos;
  nenhum arquivo parcial fica no cache e as configurações do GDAL são
  restauradas. `load_features(max_extract_mb)` evita downloads de extratos
  muito grandes.
- **Covariáveis externas** são reamostradas para a grade dos mapas (bilinear;
  vizinho mais próximo para aspecto). Os mapas de uso não são reprojetados.
- **Superfícies por tipo de geometria** (`feature_raster`): pontos (distância,
  contagem, densidade), linhas (distância, comprimento, densidade) e polígonos
  (distância, cobertura, área, densidade), calculadas numa grade estendida até
  as feições do buffer e recortadas à grade de referência; densidade por janela
  quadrada com tabela de somas acumuladas e área geodésica da janela.
- **Distância a partir de coordenadas** (`distance_to_nearest`): índice
  espacial s2 até a feição ou até a área de uma classe (vetorizada com a rotina
  compartilhada), em metros geodésicos.
- Testes automatizados leves e offline (`test-external-layers.R`); teste manual
  com dados reais em `testes-manuais/teste-manual-camadas.Rmd`.

### Colecoes locais: load_local_rasters e class_dictionary

`load_local_rasters()` e o terceiro carregador, ao lado de `load_rasters()`
(MapBiomas) e `load_lulc()` (ESA WorldCover), e devolve o mesmo objeto de mapas.
Le GeoTIFFs `<prefixo>_<ano>.tif` de uma pasta, recorta apenas a janela da area
(leitura parcial pelo GDAL), harmoniza cada ano pela grade de referencia com
vizinho mais proximo (os codigos nao sao interpolados), mascara pelo centro das
celulas e devolve RasterLayer em memoria. As acoes de harmonizacao ficam em
`metadata$harmonization`; `source` registra pasta, prefixo, colecao, dicionario,
nodata, grade e contexto para recargas.

O dicionario de uma colecao local viaja no objeto (`class_dictionary`, formato de
`dict_build()`). `.biomastats_dictionary(collection, codes, dictionary)` prefere
esse dicionario, depois `dict_build()` e, para colecoes desconhecidas, nomes
genericos; `.biomastats_collection()` aceita nomes de colecoes locais. Assim as
funcoes de analise nao precisam saber a origem dos mapas. `class_dictionary()`
monta modelos e confere CSVs (colunas por alias, cores em hexadecimal), sem
gravar arquivos.

Os testes usam uma colecao sintetica de poucos KB em `inst/extdata/local_maps`,
com grades diferentes por ano, regenerada por `development/make_local_fixtures.R`.
O teste com dados reais (`test-local-mapbiomas-10m.R`) segue a convencao
`test-local-*`, fora do pacote construido e do CI.

### Aquisicao seletiva por HTTP e catalogo

`load_rasters(method = "http")` nao tem rotina propria de recorte: monta um
caminho GDAL por ano (`/vsicurl/` + modelo com `{year}`, de `raster_catalog()` ou
de `url`) e chama o mesmo nucleo de `load_local_rasters()`
(`.load_raster_paths()`), de modo que conferencia, harmonizacao, mascara e
dicionario sao identicos nas duas vias. A leitura parcial depende de GeoTIFFs em
blocos e de servidores com range requests; `.with_gdal_network()` fixa tempo
limite e desliga a listagem de diretorios remotos. `export_folder_path` grava as
janelas no formato de pasta local, o que torna a portabilidade uma releitura
pela via local. O catalogo (`.raster_registry()`) e uma tabela estatica,
verificada contra o bucket do MapBiomas; mudancas de endereco exigem atualiza-la.

A area de estudo passa sempre por `.read_study_area()` e `.study_area_file()`:
deteccao de GeoPackage, shapefile ou GeoJSON por extensao, nome sem extensao ou
pasta, preferencia pelo `.gpkg` e erro explicito para shapefile sem `.prj`. A
cobertura minima (99% da area de estudo, nao do contexto) evita mascaras
silenciosamente incompletas.
