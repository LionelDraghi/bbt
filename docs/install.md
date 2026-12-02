# Installing bbt

*bbt* runs on Linux, macOS and Windows. The simplest path depends on
how you work: let your AI coding agent do it, or follow one of the
manual routes below.

## Let your coding agent do it

The bbt skill teaches AI coding agents how to install, run, debug and
integrate bbt — installation included. Install the skill:

```sh
npx skills add LionelDraghi/bbt --skill bbt-skill
```

then just ask your agent to install bbt: it will check for
[Alire](https://alire.ada.dev/), run the recommended installation, and
check that `bbt` is in your `PATH`.

## Install it yourself

### Stable version (recommended)

[![Alire](https://img.shields.io/endpoint?url=https://alire.ada.dev/badges/bbt.json)](https://alire.ada.dev/crates/bbt.html)

Install [Alire](https://alire.ada.dev/), then:

```sh
alr install bbt
```

The executable lands in `~/.alire/bin` — make sure it is in your
`PATH`. To install somewhere else:

```sh
alr install --prefix=/path/to/installation bbt
```

### Latest development version

[![Version](https://img.shields.io/badge/dynamic/toml?url=https%3A%2F%2Fraw.githubusercontent.com%2FLionelDraghi%2Fbbt%2Fmain%2Falire.toml&query=%24.version&label=latest&style=flat-square)](https://github.com/LionelDraghi/bbt/blob/main/docs/changelog.md) ![](metrics/loc.svg) ![](metrics/complexity.svg)

[![](tests_results/CI/badge.svg)](https://github.com/LionelDraghi/bbt/actions/workflows/build-test.yml)
[![](tests_results/Linux/validation/badge.svg)](tests_results/Linux/validation/features_results.md)
[![](tests_results/Darwin/validation/badge.svg)](tests_results/Darwin/validation/features_results.md)
[![](tests_results/Windows/validation/badge.svg)](tests_results/Windows/validation/features_results.md)

#### Linux packages

Download the [AppImage](https://github.com/LionelDraghi/bbt/releases/download/continuous/bbt-0.7.0-dev-x86_64.AppImage), the [deb](https://github.com/LionelDraghi/bbt/releases/download/continuous/bbt-0.7.0-dev-amd64.deb) or the [rpm](https://github.com/LionelDraghi/bbt/releases/download/continuous/bbt-0.7.0.x86_64.rpm) from the
[continuous release](https://github.com/LionelDraghi/bbt/releases/tag/continuous)
(refreshed at each push on `main`; the file names carry the current
version), then:

```sh
chmod +x bbt-0.7.0-dev-x86_64.AppImage
ln -s bbt-0.7.0-dev-x86_64.AppImage bbt
```

or, for the deb and rpm packages:

```sh
sudo dpkg -i bbt-0.7.0-dev-amd64.deb
sudo rpm -i bbt-0.7.0.x86_64.rpm
```

Thanks to [@mgrojo](https://github.com/mgrojo) and
[Alr2appimage](https://github.com/mgrojo/alr2appimage).

#### Building from sources

```sh
git clone https://github.com/LionelDraghi/bbt
cd bbt
alr build
```

## Notes

- The project is still under development: interface and behavior may
  change. Check the [changelog](changelog.md) before updating.
- On older macOS versions, you may need to set
  `GNAT_FILE_NAME_CASE_SENSITIVE=1` to avoid file name casing
  glitches — see this
  [forum discussion](https://forum.ada-lang.io/t/name-file-casing-error-on-darwin/1795).
