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

## FPC and Lazarus

The SDK extension `org.freedesktop.Sdk.Extension.freepascal` only has FPC 3.2.2 and
Lazarus 4.4, even in its branch 26.08. To build with the same versions as the CI and
the Snap (FPC 3.2.4, Lazarus 4.8, see [install-fpc-lazarus.sh](../install-fpc-lazarus.sh)),
the manifest builds them as modules of its own, in front of `qt6pas`. `cleanup` keeps
them out of the finished app.

```yaml
sdk-extensions:
  - org.freedesktop.Sdk.Extension.rust-stable   # freepascal is not needed any more

modules:
  - name: fpc
    buildsystem: simple
    cleanup: ['*']
    build-commands:
      - rm -f doc-pdf.tar.gz demo.tar.gz
      - printf '%s\nn\nn\nn\nn\n' /app/fpc | ./install.sh
      - /app/fpc/lib/fpc/3.2.4/samplecfg /app/fpc/lib/fpc/3.2.4 /app/fpc/etc
      # The Makefiles of Lazarus only accept an FPCDIR with an "rtl" directory.
      - mkdir -p /app/fpc/lib/fpc/3.2.4/rtl
    sources:
      - type: archive
        only-arches: [x86_64]
        url: https://downloads.sourceforge.net/project/freepascal/Linux/3.2.4/fpc-3.2.4.x86_64-linux.tar
        sha256: 7f46704ed33f53e087a3ed8dcbfeb62281059b6c17fdee385cbd39b0dc8fae3e
      - type: archive
        only-arches: [aarch64]
        url: https://downloads.sourceforge.net/project/freepascal/Linux/3.2.4/fpc-3.2.4.aarch64-linux.tar
        sha256: aeb265a58156fb8122d5183d327ad00607b31360069b78affecc2c0750deca58

  - name: lazarus
    buildsystem: simple
    cleanup: ['*']
    build-options:
      append-path: /app/fpc/bin
      env:
        FPCDIR: /app/fpc/lib/fpc/3.2.4
        PPC_CONFIG_PATH: /app/fpc/etc
    build-commands:
      - make lazbuild
      - mkdir -p /app/lazarus
      - cp -r . /app/lazarus
    sources:
      - type: archive
        url: https://downloads.sourceforge.net/project/lazarus/Lazarus%20Zip%20_%20GZip/Lazarus%204.8/lazarus-4.8-0.tar.gz
        sha256: 6b4c9ec94fe79fe4e58027dd7bf10d9b6c35c9cb2f91db5930b7580b4a201a99

  - name: qt6pas
    # as before, but copied from /app/lazarus/lcl/interfaces/qt6/cbindings/.
```

In the module `cantara`, `. /usr/lib/sdk/freepascal/enable.sh` is replaced by:

```bash
export PATH="/app/fpc/bin:/app/lazarus:$PATH" PPC_CONFIG_PATH=/app/fpc/etc
lazbuild --lazarusdir=/app/lazarus --compiler=/app/fpc/bin/fpc \
    /app/lazarus/components/lazutils/lazutils.lpk
```

`lazbuild` keeps the Lazarus directory and the compiler for the later calls.
