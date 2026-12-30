# oneliner

<!-- One sentence: what this is, written for someone who has never heard of it. -->

Format a POSIX shell script as a single line that does the same thing.

<!-- Hero screenshot / GIF / photo of the project in action. -->

![screenshot](docs/screenshot.png)

**[Try it here](https://example.com)** <!-- Live demo link: not the repo, not localhost. -->

## About

<!--
- What is it and what does it do?
- Why did you make it? What problem does it solve for you?
-->

## Features

<!-- 3–7 specific bullets a reviewer could verify in the demo. -->

- Joins commands, loops, conditions, `case` and functions, and drops comments
- Keeps line breaks inside quotes, through a small helper variable
- Keeps here-documents, by passing their command to `eval`
- Reports non-POSIX syntax such as arrays and `[[ ]]` instead of guessing

## Usage

<!-- How someone uses the project once it's running. Include controls for games. -->

```console
$ cat hello.sh
#!/bin/sh
# Greet everyone
for name in "$@"
do
  echo "Hello, $name"
done
$ oneliner hello.sh
for name in "$@"; do echo "Hello, $name"; done
```

Use `-` as the path to read standard input. The shebang is dropped, since on a
single line it would turn the whole script into a comment. Run the result with
`sh`. Scripts that read their own file or use `$LINENO` will notice the change.

## Running locally

This project uses [devenv](https://devenv.sh) for its development environment.

```bash
git clone https://github.com/first-uninteresting-username/<repo>
cd <repo>
devenv shell
```

<!-- Add the exact commands to build/run, required env vars (with example values), and any system dependencies. -->

```bash
cabal run oneliner -- script.sh
cabal test
```

## Built with

<!-- Languages, frameworks, libraries, tools. -->

- Haskell
- [ShellCheck](https://www.shellcheck.net), used as a library for its parser

## How it works

<!-- A paragraph or two on interesting technical decisions and trade-offs, problems you hit and how you fixed them. -->

## AI usage

<!-- Be honest: what (if anything) AI was used for, and roughly how much. -->

- `AGENTS.md` is AI written
- The formatter (`src/Oneliner.hs`), its tests and most of this README were
  written by Claude

## Credits

<!-- People who helped, libraries you leaned on, asset packs you used. -->

## License

This project is licensed under the [GNU GPL v3.0](LICENSE).
