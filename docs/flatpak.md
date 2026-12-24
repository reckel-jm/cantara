# Building the Flatpak

The manifest is in the [Flathub repository](https://github.com/flathub/app.cantara.cantara).
Since Cantara contains the cantara-songlib, which is written in Rust, it needs three
additions.

1. The Rust compiler:

   ```yaml
   sdk-extensions:
     - org.freedesktop.Sdk.Extension.freepascal
     - org.freedesktop.Sdk.Extension.rust-stable
   ```

2. The Rust crates, because Flathub builds without internet access. Their list is created
   with the [flatpak-cargo-generator](https://github.com/flatpak/flatpak-builder-tools/tree/master/cargo)
   and has to be renewed whenever the submodule `src/cantara-songlib` changes:

   ```bash
   python3 flatpak-cargo-generator.py src/cantara-songlib/Cargo.lock -o cargo-sources.json
   ```

   The file is put next to the manifest and added to the sources of the module `cantara`:

   ```yaml
   sources:
     - type: git
       url: https://github.com/reckel-jm/cantara.git
       commit: …
     - cargo-sources.json
   build-options:
     append-path: /usr/lib/sdk/rust-stable/bin
     env:
       CARGO_HOME: /run/build/cantara/cargo
       CARGO_NET_OFFLINE: 'true'
   ```

3. The build of the library, before the first call of `lazbuild`:

   ```bash
   . /usr/lib/sdk/freepascal/enable.sh
   ./build-songlib.sh
   cd src
   ```

The library is linked statically. There is nothing to install in addition to `cantara`.
