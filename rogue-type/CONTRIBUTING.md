# Contributing

Thank you for your interest in contributing!

## Getting Started

1. Fork the repository
2. Clone your fork with `--recurse-submodules`
3. Install [Bazelisk](https://github.com/bazelbuild/bazelisk)
4. Create a feature branch (`git checkout -b feature/my-feature`)

## Development

- Run the game: `bazel run //rogue-type`
- Run tests: `bazel test //rogue-type:all`

## Submitting Changes

1. Ensure all tests pass (`bazel test //...`)
2. Commit your changes with a descriptive message
3. Push to your fork
4. Open a Pull Request against `main`

## Code Style

- Follow existing code conventions
- Keep lines under 120 characters
- Keep engine (`km/*`) calls in `main.scm`, and game rules in `lib/rogue-type/`
