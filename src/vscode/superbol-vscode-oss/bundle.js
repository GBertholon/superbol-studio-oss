// -----------------------------------------------------------------------
//
//                        SuperBOL OSS Studio
//
//
//  Copyright (c) 2023 OCamlPro SAS
//
//  All rights reserved.
//  This source code is licensed under the MIT license found in the
//  LICENSE.md file in the root directory of this source tree.
//
// -----------------------------------------------------------------------
//
// This file is copied as `_out/superbol-vscode-oss-bundle.js`
// before bundling the VS Code extension.  Its sole purpose is to
// provide the entry point of the "main" extension.
//
import * as main from "./superbol_vscode_oss.bc";
export function activate (context) {
  main.activate (context);
}
export function deactivate (context) {
  main.deactivate (context);
}

