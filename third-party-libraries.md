# Used Projects and Third Party Libraries in Cantara

The open source project Cantara would not exist without a list of amazing other software projects and libraries.
This file provides a list of all projects and libraries which have been used to **build** Cantara or which are used as **libraries or packages**
in Cantara itself.

## Built with Lazarus, FPC and GIT

Cantara has been built with the [Lazarus IDE](https://www.lazarus-ide.org/) and the Free Pascal Compiler [FPC](https://www.freepascal.org/). See [licening in the FPC wiki](https://wiki.lazarus.freepascal.org/licensing) for detailed license information.

[GIT](https://git-scm.com/) has been used or version control.

## Used Lazarus/Pascal packages and libraries

Cantara uses the [LCL](https://wiki.freepascal.org/LCL) released under a modified LGPL. See [licening in the FPC wiki](https://wiki.lazarus.freepascal.org/licensing) for detailed license information.
Beside the standard libraries of Lazarus, the following packages have been used:

* [bgrabitmap](https://github.com/bgrabitmap/bgrabitmap): released under a [modified LGPL](https://github.com/bgrabitmap/bgrabitmap/blob/master/COPYING.modifiedLGPL.txt)
* [MetaDarkStyle](https://github.com/zamtmn/metadarkstyle): released under LGPL 2.1 or later

## The cantara-songlib

* [cantara-songlib](https://github.com/CantaraProject/cantara-songlib): released under AGPL 3.0. It reads the song files and creates the slides. The binaries of Cantara are a combined work according to section 13 of the GPL 3.0 and the AGPL 3.0.

The cantara-songlib uses these Rust crates, among others:

* [handlebars](https://github.com/sunng87/handlebars-rust): released under MIT
* [pest](https://github.com/pest-parser/pest): released under MIT or Apache 2.0
* [serde](https://github.com/serde-rs/serde), [serde_json](https://github.com/serde-rs/json) and [serde_yaml](https://github.com/dtolnay/serde-yaml): released under MIT or Apache 2.0

## Other used libaries inside the project

* [pptxgenjs](https://github.com/gitbrent/pptxgenjs): released under MIT
