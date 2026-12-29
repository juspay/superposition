/**
 * The built package loads through both `import` and `require`, with the same exports.
 *
 * Run standalone (from clients/javascript/provider-sdk-tests): node unit/test-package-formats.mjs
 */

import assert from "node:assert";
import { createRequire } from "node:module";
import * as esm from "superposition-provider";

const cjs = createRequire(import.meta.url)("superposition-provider");

assert.strictEqual(typeof cjs.LocalResolutionProvider, "function");
assert.deepStrictEqual(Object.keys(cjs).sort(), Object.keys(esm).sort());
console.log("ok  package loads via import and require");
