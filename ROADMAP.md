# Roadmap

## Tasks

- **Build images**: a `docker build` transient (tag, `--build-arg`, `--target`, `--no-cache`,
  `--pull`) started from a `Dockerfile` buffer or a directory, its output streamed into a live
  buffer like the other long-running commands.
- **Show disk usage and prune**: `docker system df` from the `docker` transient, and `prune`
  actions in the container, image, volume and network lists, which today only mark dangling
  entries for deletion by hand.
