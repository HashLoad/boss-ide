# Boss IDE

Delphi IDE plugin for [Boss](https://github.com/HashLoad/boss), the Delphi package manager.

When you open a project in the Delphi IDE, Boss IDE loads the packages Boss installed for that project: the BPLs go onto the tool palette as components, and the executables get a shortcut on the Delphi **Tools** menu.

## Requirements

- Delphi 12 (the project targets Delphi 12 Athens, Win32)
- [Boss CLI](https://github.com/HashLoad/boss) installed
- Windows

## Install

### With Boss (recommended)

```sh
boss install -g boss-ide
```

This installs the plugin only — Boss itself is installed separately (see Requirements above). Boss resolves the `doscommand` dependency for you.

### Manual install

1. Clone this repository.
2. Open `boss_ide.dproj` in Delphi 12.
3. Build the project and install the package (right-click the project in the Project Manager → **Install**).

## Features

- Loads the BPLs installed in the project by Boss when the project is opened, and makes their components available on the tool palette.
- Loads the executables installed in the project by Boss and adds a shortcut for each one on the Delphi **Tools** menu.

## Troubleshooting

- **"Required package 'DOSCommandDD' not found" (E2202)** or **"Cannot load package 'DOSCommandDR260'"**: the DOSCommand package was built for a different Delphi version than the one you are using. Rebuild DOSCommand for your Delphi version (the project uses the [doscommand fork](https://github.com/HashLoad/doscommand)) or reinstall via Boss so the dependency is resolved for your compiler. See [#20](https://github.com/HashLoad/boss-ide/issues/20) and [#24](https://github.com/HashLoad/boss-ide/issues/24).
- **Compile errors against the original TurboPack DOSCommand (e.g. E2010)**: build against the HashLoad fork of DOSCommand instead. See [#14](https://github.com/HashLoad/boss-ide/issues/14).

## License

MIT — see [LICENSE](LICENSE).
