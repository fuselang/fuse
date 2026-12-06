# Changelog

## [0.5.2](https://github.com/fuselang/fuse/compare/v0.5.1...v0.5.2) (2026-12-06)


### Bug Fixes

* build the macOS release on macos-15 ([#25](https://github.com/fuselang/fuse/issues/25)) ([bcb2b47](https://github.com/fuselang/fuse/commit/bcb2b47cd13b7422a9600644c4c7e81f40ea44a5))

## [0.5.1](https://github.com/fuselang/fuse/compare/v0.5.0...v0.5.1) (2026-12-06)


### Bug Fixes

* trait method calls that type-check but fail to build ([#23](https://github.com/fuselang/fuse/issues/23)) ([f1035cf](https://github.com/fuselang/fuse/commit/f1035cfd83c649a6f46d3ebb4c8f48a9af75f6ab))

## [0.5.0](https://github.com/fuselang/fuse/compare/v0.4.2...v0.5.0) (2026-12-06)


### ⚠ BREAKING CHANGES

* infer trait Self kind and check instances against it ([#22](https://github.com/fuselang/fuse/issues/22))

### Features

* infer trait Self kind and check instances against it ([#22](https://github.com/fuselang/fuse/issues/22)) ([36348ba](https://github.com/fuselang/fuse/commit/36348ba12f88f29b617daa21f987bd55be9aec65))
* support partial application (currying) ([#20](https://github.com/fuselang/fuse/issues/20)) ([64fed57](https://github.com/fuselang/fuse/commit/64fed57d1204cb5c590b3d7a07cfe16f5fdc280e))

## [0.4.2](https://github.com/fuselang/fuse/compare/v0.4.1...v0.4.2) (2026-07-29)


### Bug Fixes

* resolve run output path and propagate main's exit code ([#18](https://github.com/fuselang/fuse/issues/18)) ([ea29874](https://github.com/fuselang/fuse/commit/ea29874c9369ebda6e020b54aecf27c67b302b4a))

## [0.4.1](https://github.com/fuselang/fuse/compare/v0.4.0...v0.4.1) (2026-07-26)


### Bug Fixes

* release toolchain binary lookup and installer error handling ([32d4d52](https://github.com/fuselang/fuse/commit/32d4d526adabd98efacccda07878490e5a0f0bd3))

## [0.4.0](https://github.com/fuselang/fuse/compare/v0.3.4...v0.4.0) (2026-05-16)


### Features

* add stdlib monad/io types ([#15](https://github.com/fuselang/fuse/issues/15)) ([68aa177](https://github.com/fuselang/fuse/commit/68aa177adc88a55597b4d61931ad892904b22091))
* fusefmt tool ([#16](https://github.com/fuselang/fuse/issues/16)) ([d7579e2](https://github.com/fuselang/fuse/commit/d7579e2152928389f14f41ef7fcff76442af624f))


### Bug Fixes

* monomorphization advanced type constructs ([2b4ac3e](https://github.com/fuselang/fuse/commit/2b4ac3e1878793a1554ba0116219bd4968712aed))

## [0.3.4](https://github.com/fuselang/fuse/compare/v0.3.3...v0.3.4) (2026-03-29)


### Bug Fixes

* pin nix to 2.33.0 for macOS release build ([b1630a2](https://github.com/fuselang/fuse/commit/b1630a24134b95201fb5cbd0b39f61f11f913728))

## [0.3.3](https://github.com/fuselang/fuse/compare/v0.3.2...v0.3.3) (2026-03-14)


### Bug Fixes

* mac os release job with caching ([8bd49ce](https://github.com/fuselang/fuse/commit/8bd49ce03a046acd6e4208ec4b33be7f7937d7aa))

## [0.3.2](https://github.com/fuselang/fuse/compare/v0.3.1...v0.3.2) (2026-03-14)


### Bug Fixes

* support call chain method execution with unit functions ([#10](https://github.com/fuselang/fuse/issues/10)) ([2262776](https://github.com/fuselang/fuse/commit/22627767eec2bfd3cee4de32686f5fdf688ed858))

## [0.3.1](https://github.com/fuselang/fuse/compare/v0.3.0...v0.3.1) (2026-01-25)


### Bug Fixes

* mac os release build ([83ceb8a](https://github.com/fuselang/fuse/commit/83ceb8a47eed1783453660baf5f876141b9829e6))

## [0.3.0](https://github.com/fuselang/fuse/compare/v0.2.0...v0.3.0) (2026-01-18)


### Features

* add beohm garbage collection using grin ([#5](https://github.com/fuselang/fuse/issues/5)) ([067748c](https://github.com/fuselang/fuse/commit/067748cfeb2389e52f0e7ba01a183a7c303313c4))


### Bug Fixes

* macos release linking mode ([d808c64](https://github.com/fuselang/fuse/commit/d808c647cb3acee2228e1165099c2d0546239209))

## [0.2.0](https://github.com/fuselang/fuse/compare/v0.1.0...v0.2.0) (2025-12-14)


### Features

* add monomorphization ([#2](https://github.com/fuselang/fuse/issues/2)) ([131d731](https://github.com/fuselang/fuse/commit/131d731f8ed13e80eb6a5e1a834420708ee55697))
