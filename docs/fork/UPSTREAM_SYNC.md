# Mettre à jour le fork depuis upstream

Objectif : récupérer les évolutions de `fluxerapp/fluxer` sans casser le code propre au fork.
Rappel : un push sur `main` déploie en production, donc on ne synchronise **jamais** directement dessus.

## Procédure

1. `tools/fork/sync-upstream.sh --report` : état d'écart et liste des fichiers modifiés des deux côtés.
2. `tools/fork/sync-upstream.sh` : crée `sync/upstream-<date>` depuis `main` et y merge upstream.
   `git rerere` est activé : une résolution de conflit n'est faite qu'une fois.
3. Résoudre les conflits en gardant les deux comportements, puis lancer les vérifs de `AGENTS.md`.
4. Pousser la branche, ouvrir une PR, attendre la CI, puis seulement merger.

## Règles pour limiter les conflits

- Le code neuf du fork va dans des **dossiers/fichiers dédiés** (ex. `soundboard/`), pas dans des fichiers upstream.
- Dans un fichier partagé (registre de contrôleurs, `Tables.ts`, schémas), ne faire que de **petits ajouts isolés** (une ligne), pas de reformatage.
- Éviter de renommer ou déplacer des fichiers upstream.
- Merger upstream souvent (petits écarts = petits conflits), pas une fois par an.
- Fichiers regénérés (`openapi.json`, `pnpm-lock.yaml`) : prendre la version upstream puis les regénérer.

## État mesuré le 2026-12-12 (essai de merge à blanc, `git merge-tree`)

- 36 commits d'avance, 271 de retard sur upstream.
- Conflits réels : `MessageDataRepository.ts`, `CdcRecords.ts`, `GuildsLayout.tsx`, `AppLayoutHooks.ts`,
  `AppLayoutTypes.ts`, `NagbarContainer.tsx`, `metrics.gleam`, `UserRequestSchemas.ts`,
  `tools/dev/cassandra_target_schema.json`.
- Plus ~130 fichiers `locales/*/messages.po` (générés) : prendre la version upstream puis régénérer
  avec la commande d'extraction i18n.
- Attention aux migrations Cassandra : après le merge, vérifier `pnpm dev:cassandra:verify` pour que les tables
  du fork et d'upstream restent cohérentes.
