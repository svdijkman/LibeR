import test from 'node:test';
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import fs from 'node:fs';
import path from 'node:path';
import {parse} from 'acorn';
import {compile, root, workbenches} from '../build.mjs';
import {sizes} from '../sizes.mjs';

// Compare builds of the same current modules. Ignore source offsets and numeric
// spelling (e.g. 0.1 versus .1), retaining the parsed values and identifiers.
function programDigest(source) {
  const ast = parse(source, {ecmaVersion: 'latest', sourceType: 'script'});
  assert.equal(ast.body[0].directive, 'use strict');
  const program = JSON.stringify(ast, function(key, value) {
    if (key === 'start' || key === 'end') return undefined;
    if (key === 'raw' && this.type === 'Literal' && typeof this.value === 'number')
      return undefined;
    return value;
  });
  return createHash('sha256').update(program).digest('hex');
}

for (const [pkg, widget] of Object.entries(workbenches)) {
  test(pkg + ': production preserves the program and reduces transfer size', async () => {
    const file = path.join(root, pkg, 'inst/htmlwidgets', widget + '.js');
    const packaged = fs.readFileSync(file, 'utf8').replaceAll('\r\n', '\n');
    assert.equal(fs.existsSync(file + '.map'), false);
    assert.doesNotMatch(packaged, /\/\/[#@]\s*sourceMappingURL=/);
    const {outputFiles: [reference]} = await compile(pkg, {
      minifyWhitespace: false, minifySyntax: false, minifyIdentifiers: false, keepNames: true
    });
    assert.equal(programDigest(packaged), programDigest(reference.text));
    const before = sizes(reference.contents);
    const after = sizes(Buffer.from(packaged));
    for (const key of Object.keys(before)) {
      assert(after[key] < before[key], key + ': expected a smaller production bundle');
    }
  });
}
