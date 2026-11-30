# Changelog

All notable changes to this project are documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com).

## Unreleased

- Support ghostel as terminal backend.
- Add ghostel container shell entries.
- Add support for `docker exec`.
- Add `--runtime` argument selection to `docker image run`.
- Remove obsolete `docker-run-default-args` (use `docker-image-run-default-args`).
- Fix `docker image rm` transient keys to match the bare-letter convention (`f`, `n`).

## [2.5.0] - 2026-01-26

- Switch to terminal backend selector.
- Support eat as terminal backend.
- Add read-only buffer support for Docker commands.
- Add streaming logs feature for Docker containers.
- Add support for `docker history`.
- Fix docker compose project detection.

## [2.4.0] - 2025-10-28

- Bump requirements to Emacs 28.1 because of transient.
- Add option to disable docker-show-status in remote buffers.
- Add docker-container-shell-command.
- Add customizable TRAMP method for container connections across shells.
- Support custom docker inspect buffer major mode.
- Support eat terminal.
- Move "docker compose pause" to "Z".
- Update default docker compose command.
- Replace ElDev with Eask.

## [2.3.1] - 2023-11-10

- Fix empty listings bug.

## [2.3.0] - 2023-11-10

- Add support for contexts.
- Add `--link` option to docker-image-run.
- Add ability to use vterm with environment and workdir set.
- Add support for `docker-compose pause/unpause`.
- Provide default list of Docker Compose projects.
- Separate docker container pause from unpause.
- Fix byte-comp error with vterm.
- Fix `docker-volume-dired` bug with newlines.
- Remove docker-tramp dependency.

## [2.2.0] - 2022-06-27

- Add `--profile` flag to docker-compose.
- Add option to hide docker messages.
- Add option to disable docker status.
- Improve documentation.
- Various bugfixes.

## [2.1.2] - 2021-02-22

- Fix vterm byte-compile issues.
- Prettify changelog.

## [2.1.1] - 2021-02-22

- Fix forgotten function renames from previous refactorings.
- Allow docker inspect to be used on multiple items.
- Improve docstrings.

## [2.1.0] - 2021-02-21

- Fix cyclic dependencies issues.
- Refactor buffer generation functions.
- Ensure default value is used in transient arguments helpers.
- Make `docker-run-default-args` obsolete.
- Fix typos & various bugfixes.

## [2.0.0] - 2021-02-16

- Run commands asynchronously.
- Add ability to choose which columns are displayed and in which order.
- Add `vterm` support.
- Add `--env-file` option to `docker-compose`.
- Add filters for dangling items.
- Show statistics in docker transient.
- Remove deprecated `docker-machine`.
- Various bugfixes.

## [1.4.0] - 2020-09-14

- Add colors to various listings.
- docker:
  - Add TLS flags.
- images:
  - Add ability to pull specific image.
  - Add `--network` to image run.
- containers:
  - Add ability to run shell with environment.
  - Add ability to open directories.
  - Add since/tail/until to container logs.
- compose:
  - Make command customizable.
  - Add `--quiet-pull` option to "docker-compose up".
  - Support "docker-compose config".
- Switch from `magit-popup` to `transient`.
- Revert podman support due to complications.
- Various interface tweaks / better completion.
- Various bugfixes (windows, broken API/keybindings).

## [1.3.0] - 2019-04-07

- Support podman.
- Add ability to choose shell in `docker-container-shell`.
- Allow customizable buffer names for `docker-compose`.
- Make `shell` and `eshell` work with multi-hop tramp.
- Add `--parallel` flag for "docker-compose build".

## [1.2.0] - 2018-10-24

- Add docker-container-attach.
- Use better keybinding for docker-compose exec.

## [1.1.1] - 2018-10-03

- Fix docker-compose restart binding.

## [1.1.0] - 2018-09-25

- Add docker-compose exec.
- Add docker-compose down.
- Add docker-compose create.
- Add separate docker-compose action for all services.
- Add tail option to docker-compose logs.

## [1.0.0] - 2018-09-14

- Support `docker-compose`.
- Configurable listings.
- Add options to the docker popup.
- Browse volumes with dired.
- Add default sort key for machine, networks and volumes.
- Various improvements.

## [0.7.0] - 2018-07-02

- Improve navigation.
- Singularize resources like in docker.
- Refactor code.

## [0.6.0] - 2018-05-24

- Improve documentation.
- Use lexical binding.
- Allow customization of tabulated list sort key.
- Support eshell to containers.
- Add flag to toggle if docker command will run as root.
- Customize which shell to use when entering containers.

## [0.5.3] - 2017-11-21

- Add changelog.
- Handle JSON errors.
- Rename `docker-rename-entry` to `docker-containers-rename`.
- TRAMP support for remote containers shells.
- Add docker kill support (#55).
- Make docker command customizable.
- Various bugfixes.
- Update documentation.

## [0.5.2] - 2016-10-31

- Fix `docker-images` unable to remove "repo:<none>" images.
- Add `docker-machine-create`.

## [0.5.1] - 2016-10-18

- Improve `docker-machine-env` parsing.

## [0.5.0] - 2016-10-18

- Show all containers by default.
- Add missing variable customization types.
- Add customization for showing all/only-running containers.
- Add docker inspect support (#45).
- Add docker tag support (#41).
- Add docker rename support (#40).
- Add shell and dired support.
- Add docker inspect support.
- Add docker diff support.
- Add docker cp support.
- Various bugfixes.

## [0.4.0] - 2016-10-18

- Preserve marks when refreshing.
- Replace `tabulated-list-extensions` by `tablist`.
- Implement `docker-logs`.
- Implement `docker-inspect`.
- Improve documentation.

## [0.3.1] - 2016-04-08

- Bugfixes for `docker-rmi`.
- Add flag to sync time between host & containers.
- Add "web ports" flag to `docker-run`.
- Add docker-machine.el.

## [0.3.0] - 2016-04-03

- Select current row if selection is empty.
- Specify command from popup.
- Add lots of new docker-run options.
- Add `docker-networks`.
- Add volumes switch on docker rm.
- Improve documentation.

## [0.2.0] - 2015-11-26

- Add `docker-volume` support.
- Refactor documentation.

## [0.1.0] - 2015-10-01

- Fix `docker-unpause` bindings & documentation.
- Add `-d` flag for `docker-run-popup`.
- Make an error when there's nothing selected.
- Add `docker-ps` alias.
- Add `docker-unpause`.
- Allow calling M-x `docker-pull`/`docker-rm`.
- Implement containers manipulation.
- Add `docker-images`.
- Initial commit.
