# gpc.gerais 0.1.0

* Primeira versão como pacote. Junta as funções de `predictive_factory/gpc.gerais`,
  `ingestion/gpc.gerais` e `ingestion/docker/gerais`; nos arquivos repetidos, vale a
  versão do `predictive_factory`.
* Chamadas a funções de outros pacotes passam a usar `pacote::funcao`.
* `TemplateRead()` lê os templates de `inst/templates` do pacote instalado.
* Nova função `BuildPackage()`, que grava a versão, compila e instala o pacote.
* Templates de `ingestion` e `predictive_factory` reunidos em `inst/templates`, com os
  nomes no padrão `<software>_<comando>_<especificação>.<extensão>.template`.
* Novos templates vindos do projeto hpc: `oracle_query_foreign_keys`,
  `oracle_query_table_size`, `oracle_query_active_sessions`,
  `oracle_query_unique_key_candidate`, `oracle_alter_table_inmemory_last_n_months`,
  `oracle_alter_table_columns_inmemory`, `oracle_insert_table_copy_by_DATA_REFERENCIA`
  e `oracle_query_table_ddl_tuning`.
* `DbTableConstraintForeignKey()` lê `oracle_query_foreign_keys.sql` do pacote, e não
  mais do caminho fixo `/soft/bdq/link/ufrgs/gpc.hpc`.
* `ConexaoDB()` configura a sessão com o perfil padrão `CONFIG_SESSION_OLAP_READ`, em vez
  do script apontado por `R_ORACLE_OLAP_SESSION`.
* `ResolveFunctionNameConflict.R` passa a dar preferência às funções do `gpc.gerais`
  (`conflicted::conflict_prefer_all()`), como quando eram carregadas no ambiente global.
  Sem isso, `collect()` falhava por existir também no `dplyr`.
* Chamadas restantes sem `pacote::` em funções usadas pelos projetos: `is.POSIXct`,
  `NA_integer64_`, `INFO`, `log_info` e `object_to_bin`.
* `Db()` funciona sem o objeto `metadadosDatabase`: o nome recebido é tratado como nome
  físico.
