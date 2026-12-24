# Contributing

Contributions to framework implementations, correctness checks, benchmark
methodology, and documentation are welcome.

## Benchmark API

Every implementation listens on port `3000`. The v1 contract checks
`GET /`, `GET /user/0`, and `POST /user`. The six-route stateless v2 workload
and exact responses are defined in [SCENARIO.md](SCENARIO.md). The default is
v2; set a top-level `specs: v1` in the framework's `config.yaml` to select the
legacy contract. Each framework runs the selected contract suite.
Run `bundle exec rake config` to generate commands.
The generated test target runs `bundle exec ruby .spec/run.rb`; it reads the
framework config and runs the selected Gherkin features with Cucumber.
Repository unit tests live in `.spec/` and run with `bundle exec rspec .spec`.
V2 fixture mounts are included when the selected contract is v2. Both versions
currently use the same measured workloads.
Route definitions live in [`.tasks/workloads.rb`](.tasks/workloads.rb), and
request fixtures live at the repository root.
Warmup and collection run every selected route separately. Compare frameworks
on the same scenario version and keep their results separate.

### Dart workspace

Each framework has one package in the [Dart workspace](dart/pubspec.yaml).
Its engines run the same `server.dart`. Keep routing, body parsing and responses
in that file. The [shared package](dart/benchmark/lib/benchmark_v2.dart)
validates inputs, builds the serialization payload and computes checksums.
To run Shelf locally with the locked dependencies, use

```sh
cd dart
dart pub get --enforce-lockfile
dart run shelf/server.dart
```

When adding a framework, list its package in `dart/pubspec.yaml`, set
`resolution: workspace` in its pubspec and update `dart/pubspec.lock` with
`dart pub get`.

### Rails reference

Rails implements v2 through API controllers, callbacks, and small response
services. It parses the supplied JSON and multipart bodies, hashes uploaded
tempfiles in chunks, and cleans up temporary uploads after each request. The
Rails application does not configure a 64 KiB request-body limit. See
[SCENARIO.md](SCENARIO.md) for validation and load payloads.

### Spring deployment

The Spring implementation uses Spring Boot 4.2 on Java 27 by default and validates
numeric user IDs, compute inputs, and upload filenames. JSON bodies for
`/deserialization` and `/compute` are limited to 64 KiB, including requests
sent with chunked transfer encoding;
multipart requests are limited to 64 KiB. Invalid input receives an HTTP error
with Spring's Problem Details response. The generated container runs as UID
10001, and the server allows up to 20 seconds for graceful shutdown.

The benchmark requests are unauthenticated. Deploy the benchmark service on a
private network; a public deployment needs TLS, access control, and rate limits
at its ingress. These controls are outside the fixed endpoint workload.

Keep responses and request fixtures deterministic. Parse values through the
framework's ordinary HTTP and JSON facilities, then perform the specified
work. Load scripts vary the POST bodies at a fixed size while specs retain the
shared fixtures. Avoid caching completed responses or replacing parsing with a
fixed answer. Return errors for malformed input as defined by the selected contract.

## Adding a framework

Add the implementation under `<language>/<framework>/` and its `config.yaml`.
The root, language, and framework configs are merged in that order. Define
`bootstrap` as a YAML list of shell commands. Dockerfile generation applies
root commands, language commands, selected engine commands, framework commands,
then inline framework engine commands. Their order and repetitions are kept.

For packages that share a workspace, set `language.build_context` to
`language` in the language config to build from the parent directory.
The default context is the framework directory. List language-relative
globs in `language.shared_files` to run all frameworks in CI when a shared
input changes. See [dart/config.yaml](dart/config.yaml).

Renovate synchronizes language metadata after updating Dockerfiles and checks
that build and runtime pins agree before running. In the Renovate container,
run `ruby .github/scripts/sync-language-versions.rb --check` to verify the pins,
or omit `--check` to synchronize metadata.

Set `reviewers` as a top-level list of GitHub usernames in
`<language>/config.yaml` for language defaults or
`<language>/<framework>/config.yaml` for framework-specific reviewers:

```yaml
reviewers:
  - your-github-username
```

Framework reviewers override language reviewers. Renovate uses `@waghanza`
when neither config defines reviewers. An empty list disables reviewer requests
for that language or framework. Reviewer requests apply to Renovate PRs.
The reviewer workflow runs only when an original PR targeting `develop` is opened.
Release PRs and `master`-to-`develop` sync PRs do not trigger reviewer requests.

Define `environment` as YAML key/value pairs when needed:

```yaml
environment:
  NODE_ENV: production
  NEXT_TELEMETRY_DISABLED: 1
```

Later config layers override earlier values. Each resulting pair becomes an
`ENV KEY=value` instruction in the Dockerfile. The root config adds
`COPY test.bin /test.bin` immediately after every `FROM` in generated
Dockerfiles, before framework files. `bundle exec rake config` copies the
fixture into each Docker build context.

Add a target for the implementation in `Makefile` and `neph.yaml`, and its
repository metadata in `benchmarker.cr`. New implementations must implement the
default v2 contract. Verify every route over HTTP against the framework's Docker
container.

## Source checks

CI checks each added, renamed or modified source file in full. Deleted and
untouched files are skipped. A mixed PR runs one job per affected language.
Use Bash 4.4 or newer from the repository root and stage new files first.

| Job | Files | Checks | Local setup |
| --- | --- | --- | --- |
| `go` | `.go` | Formatting and simplifications with `gofmt -s` | Go 1.27 |
| `javascript` | JavaScript and TypeScript, including JSX, TSX, CommonJS and ES modules | Oxlint with warnings treated as failures and Prettier using `javascript/.prettierrc` | Node 26 and `npm install --prefix .spec/javascript --no-package-lock --ignore-scripts` |
| `python` | `.py`, `.pyi` | Ruff lint and format checks, mypy | Python 3.15 virtual environment and `pip install -r .spec/python/requirements.txt` |
| `ruby` | `.rb`, `.ru`, `.rake`, `.gemspec`, Gemfile and Rakefile | RuboCop using `.rubocop.yml` and the Rake and RSpec plugins | Ruby 4.0 and `bundle install` |
| `rust` | `.rs` | rustfmt with edition 2024, skipping unchanged child modules | Rust 1.100 with the rustfmt component |

List the matching jobs with `jq` installed, then run a job by name.

```bash
bash .spec/source_checks.sh origin/develop
bash .spec/source_checks.sh origin/develop ruby
```

To add a language, list one Git path pattern per line in
`.spec/<language>/paths` and add `.spec/<language>/check.sh`. The Bash script
receives each matching file as a separate argument and must exit with a nonzero
status on failure. Scope setup steps in the `source-checks` job to that language.

### Python

Ruff checks formatting, 79-column lines, imports, naming, docstrings,
annotations and modern Python syntax. Use built-in generics, `X | Y` unions,
`type` aliases and native deferred annotations. The formatter omits parentheses
around multiple exceptions when there is no `as` clause.

Mypy checks each file separately because frameworks share module names.
It checks local types without installing framework dependencies. Run the
framework tests as well to verify routing and responses.

## Running in Docker

Install Docker, Ruby and Bundler, `jq`, and
[`zrk`](https://github.com/zoxy-io/zrk) 3.0.0 or newer for Lua support. Generate the manifests:

```bash
bundle install
bundle exec rake config
```

Then use the generated `.Makefile` for one framework. For example:

```bash
make -f java/spring/.Makefile build
make -f java/spring/.Makefile test
make -f java/spring/.Makefile warmup
mkdir -p java/spring/.results/{64,256,512}
make -f java/spring/.Makefile collect
make -f java/spring/.Makefile unbuild
```

`CONCURRENCIES`, `DURATION`, `THREADS`, `SERVER_CPUS`, `LOAD_CPUS`, and
`LATENCY_RATE` control the run. The selected spec suite validates the full
contract even when `ROUTES` limits the measured workloads. Compare measurements made
with the same benchmark revision, hardware, runtime variant, and workload.
