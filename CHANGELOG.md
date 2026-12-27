# Changelog

## [2.8.1] - 2026-12-26

### Highlights

- Cantara 2 now reads songs with the same library as Cantara 3, so both programs show a song in the same way.
- SongBeamer files and YAML songs can be used directly from the song repository.
- Meta data are formatted with Handlebars templates.
- Many crashes, memory leaks and cases of possible data loss have been fixed, as well as a security issue when importing song selections.

### New Features

- **More song formats** ([#63](https://github.com/reckel-jm/cantara/pull/63)): Besides `.song`, `.ccli` and `.txt`, the song repository now lists SongBeamer files (`.sng`), YAML songs (`.song.yml`, `.yml`, `.yaml`) and `.cssf` files.
  - Musical notes are not shown.
  - Songs in several languages are shown in two of them: the main language, and a second one in place of the spoiler.
  - `.cssf` support is limited: the files can be opened in the song editor, but their lyrics cannot be presented yet.
- **SongSelect exports as `.txt`** ([#61](https://github.com/reckel-jm/cantara/pull/61)): Text files exported from CCLI SongSelect are recognised as CCLI files.
- **Handlebars templates for meta data** ([#61](https://github.com/reckel-jm/cantara/pull/61)): Use [Handlebars](https://handlebarsjs.com) syntax such as `{{#if author}}Author: {{author}}{{/if}}` instead of `{%author%}Author: {author}`. Existing settings are converted automatically, and the settings dialog highlights invalid templates in red.
- **Hide the mouse cursor** ([#57](https://github.com/reckel-jm/cantara/pull/57)): A new setting hides the mouse cursor in the presentation window. It is turned off by default.

### Changes

- **Shared song library** ([#61](https://github.com/reckel-jm/cantara/pull/61), [#62](https://github.com/reckel-jm/cantara/pull/62)): Song files are read and slides are created by the [cantara-songlib](https://github.com/CantaraProject/cantara-songlib) (v0.8.3). This changes some details:
  - Several authors in a CCLI file are separated by commas.
  - The copyright of a CCLI file is available as `copyright`, and its numbers as `ccli_song_number` and `ccli_license_number`. The former names `ccli-songnumber` and `ccli-licensenumber` still work.
  - Several empty lines in a row no longer create empty slides.
  - LilyPond commands in the lyrics of YAML songs are not shown, even if they stand inside a word.
- Copying a song in the song editor keeps its file format.

### Bug Fixes

#### Security

- Importing a `.json` or `.songtex` selection could write files outside the song repository if it contained manipulated file names ([#60](https://github.com/reckel-jm/cantara/pull/60)).

#### Songs and text encoding

- Files encoded in Windows-1252 or UTF-16 are read correctly, also in the song editor and in SongTeX exports ([#61](https://github.com/reckel-jm/cantara/pull/61), [#63](https://github.com/reckel-jm/cantara/pull/63)).
- Pasted text no longer leaves escape sequences like `\u00e4` in the song, and the song editor always saves files as UTF-8 ([#52](https://github.com/reckel-jm/cantara/pull/52)).

#### Song repository

- **Snap**: The song repository can be selected in the setup assistant again. The Snap had lost the permission to access the home directory. For folders on other drives, run `sudo snap connect cantara:removable-media` ([#64](https://github.com/reckel-jm/cantara/pull/64)).
- If a selected song repository cannot be accessed, Cantara shows a message instead of doing nothing ([#64](https://github.com/reckel-jm/cantara/pull/64)).

The following fixes are all part of [#60](https://github.com/reckel-jm/cantara/pull/60).

#### Song import

- Fixed crashes with empty or malformed CCLI files and with CCLI files that do not end with an empty line.
- Fixed wrong song names if a folder in the path contains a dot.
- File extensions in upper case are recognised.

#### Presentation

- Fixed a crash if there are no slides to show.
- The black screen stays active when the window is resized or full screen is toggled, and ends properly when navigating on the first or last slide.
- Songs that have been renamed, archived or deleted are skipped with a message instead of making the presentation fail.
- Exporting images during a presentation no longer duplicates the slides.
- Fixed moving the presentation to another screen.

#### Song selection

- Fixed possible crashes after reloading the song repository.
- "Open in Editor" works repeatedly for the same selected song.
- Songs can be dropped onto an empty selection, and the selection can be reordered without a song being highlighted in the repository.
- Song styles from imported JSON selections are applied reliably.
- Fixed loading old `.csswc` selections and a crash in the SongTeX export.

#### Song editor

- Changes made with the Delete key or by cutting and pasting through the menu are recognised as unsaved.
- Renaming a song no longer discards unsaved changes or moves songs out of their subfolder.
- Archiving works if the archive folder does not exist yet, asks about unsaved changes first and no longer overwrites archived files.
- Converting a CCLI file no longer overwrites an existing song.
- Song names are checked more thoroughly, regardless of upper and lower case.
- Fixed a crash when clicking the empty area of the song list.

#### Full-text search

- The search ignores case for all letters, so "ä" also finds "Ä".
- Results containing a colon and excerpts with special characters are displayed correctly.
- Fixed a crash when double-clicking without a selected result.

#### Memory leaks

- Fixed several memory leaks in the song selection, the full-text search, the CCLI conversion and the SongTeX export.

### For Developers and Packagers

- Building Cantara now requires [Rust](https://rustup.rs) and the `cantara-songlib` submodule. Run `./build-songlib.sh` first, or use `make`; see the README.
- The library is linked statically on Linux and macOS. On Windows, `cantara_songlib.dll` has to be next to `cantara.exe`; the installer and the zip file contain it.
- The CI and the Snap build with Free Pascal 3.2.4 and Lazarus 4.8, installed by `install-fpc-lazarus.sh` ([#62](https://github.com/reckel-jm/cantara/pull/62)). BGRABitmap has been updated to 11.8.
- `docs/flatpak.md` describes the changes needed for the Flatpak.
- The test suite has grown considerably and now also runs on macOS.
- Fixed a typo in the AppStream metadata, thanks to @AsciiWolf ([#51](https://github.com/reckel-jm/cantara/pull/51)).

**Full Changelog**: https://github.com/reckel-jm/cantara/compare/v2.7.1...v2.8.1

---

## [2.7.1] - 2026-02-27

### New Features

- **Toggle black screen during presentation**: A new button in the presentation control bar lets you instantly blank the screen to black and restore it again. The keyboard shortcut `B` has the same effect.

### Bug Fixes

- Fixed memory leaks: `DestroyPresentationStyleSettings` was a no-op and never freed the owned `TFont`, causing fonts to leak on every presentation start, style preview refresh, and image export.
- Fixed a SIGSEGV crash when closing Cantara while a presentation was active: `FormHide` was firing during form destruction (after `FormDestroy` had already freed objects), leading to null pointer dereferences via `PresentationCanvas` and invalid window handle accesses.
- Replaced all bare `.Destroy` calls in destructors and `FormDestroy` handlers with `FreeAndNil` to guard against nil pointer crashes during teardown.
- Fixed a memory leak in `TLoadImageThread`: the stored `TPresentationStyleSettings.Font` was never freed when overwritten by a new `LoadData` call.
- Fixed a memory leak in `TfrmSettings.gbPresentationClick`: the existing preview canvas was not freed before creating a new one.

---

## [2.7.0] - 2026-02-21

### New Features

- **Per-song style overrides**: Each song in the selection can now have its own background image, background colour, text colour, font, transparency, and horizontal alignment — independent of the global presentation settings. A dedicated "Song Style" dialog is accessible via the right-click context menu on any song.
- **Per-song PPTX masters**: When exporting to PowerPoint, each song can use its own custom master slide.
- **Fade transition between slides**: A smooth cross-fade effect between slides can be enabled in the settings. The fade duration is configurable (default: 150 ms).
- **Black screen on empty slide**: A new setting causes Cantara to show a pure black screen instead of the background when an empty slide is displayed.
- **JSON song selection export/import**: Song selections can now be saved and loaded as `.json` files. The format bundles song content, per-song style overrides, and background images into a single portable file, enabling full round-trip export/import across machines.
- **Windows dark mode**: Cantara now follows the system dark mode setting on Windows.
- **Windows installer**: An Inno Setup installer is now available for Windows.
- **Third-party libraries dialog**: A new dialog lists all third-party libraries used by Cantara along with their licences.

### Improvements

- Improved Flatpak permissions handling: Cantara now uses the XDG portal for file access in sandboxed environments and provides a standard open dialog for selecting background images.
- Improved text rendering with a custom word-wrap function for more accurate line breaking.
- Improved font rendering quality settings.
- Updated and extended translations.
- The main window title has been simplified to "Cantara".

### Bug Fixes

- Fixed a crash (SIGSEGV) when starting a presentation after songs were added via "Select All" or drag-and-drop, or after using the search filter — the `TRepoFile` object reference was not attached to list entries in those code paths.
- Fixed the song editor not opening the correct song when invoked from the context menu (wrong file lookup and a form initialisation timing issue).
- Fixed background colour and transparency changes not being reflected in the song style preview dialog.
- Fixed background colour and transparency changes not being applied in the presentation window and image export when two songs share the same background image but use different colours.
- Fixed metadata parsing truncating field values that contained a colon character.
- Fixed a layout overlap of the background colour panel and an incorrect sign on the transparency value in the song style dialog.
- Fixed a type cast error in the PPTX custom master slide lookup.
- Fixed an exception when closing the application under certain conditions.
- Fixed `.txt` files not being recognised as valid song files.
- Fixed several text sizing and line-length calculation issues in the presentation canvas.
- Fixed a content-area layout bug affecting Cantara running as a Flatpak.

---

## [2.6.0] - 2024-05-31

Initial baseline for this changelog.
