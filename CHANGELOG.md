# Changelog

## [2.8.1] - 2026-12-26

### New Features

- **Hide the mouse cursor in presentation mode**: A new option in the settings hides the mouse cursor while a presentation is shown, which is useful with a single screen. It is off by default.

### Changes

- **Songs are read by the cantara-songlib**: Cantara 2 now uses the same library as Cantara 3 to read song files and to create the slides, so both show a song in the same way. Differences to former versions:
  - CCLI files: several authors are separated by commas, the copyright is available as `copyright`, and the numbers are called `ccli_song_number` and `ccli_license_number`. The former names `ccli-songnumber` and `ccli-licensenumber` still work in templates and song files.
  - Several empty lines in a row do not create empty slides anymore.
  - `.txt` files exported from SongSelect are recognised as CCLI files, and files encoded in Windows-1252 are read correctly.
- **All song formats of the cantara-songlib**: Besides `.song`, `.ccli` and `.txt`, the song repository now contains `.song.yml` (also `.yml` and `.yaml`), SongBeamer (`.sng`) and `.cssf` files. Notes are not shown. Of a song in several languages, the main one and a second one are used; the second one is shown in place of the spoiler. The cantara-songlib only reads the meta data of `.cssf` files so far, so they can be edited, but not be presented yet.
- The song editor and the exports read files encoded in UTF-16 and Windows-1252 correctly.
- **Handlebars templates for the meta data**: The meta data are now formatted by a [Handlebars](https://handlebarsjs.com) template like in Cantara 3, e.g. `{{#if author}}Author: {{author}}{{/if}}` instead of `{%author%}Author: {author}`. Existing settings are converted automatically. The settings show an invalid template in red.
- Building Cantara requires Rust, see the README.

### Bug Fixes

- **Snap**: The song repository can be selected in the setup assistant again. The Snap had lost the permission to access the home directory. For folders on other drives, run `sudo snap connect cantara:removable-media`.
- If a selected song repository can not be accessed, Cantara now shows a message instead of doing nothing.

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
