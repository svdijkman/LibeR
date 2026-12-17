import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {brotliCompressSync, constants, gzipSync} from 'node:zlib';
import {compile, workbenches} from './build.mjs';

// Compress each asset independently, as it would be transferred over HTTP.
export function sizes(contents) {
  return {
    bytes: contents.length,
    gzip9: gzipSync(contents, {level: 9, mtime: 0}).length,
    brotli11: brotliCompressSync(contents, {params: {
      [constants.BROTLI_PARAM_MODE]: constants.BROTLI_MODE_TEXT,
      [constants.BROTLI_PARAM_QUALITY]: 11
    }}).length
  };
}

const profiles = {
  unminified: {minifyWhitespace: false},
  production: {},
  'whitespace-and-syntax': {minifySyntax: true},
  'external-map-only': {sourcemap: 'external'},
  'external-map-only-no-sources': {sourcemap: 'external', sourcesContent: false},
  'bundle-with-inline-map': {sourcemap: 'inline'}
};

async function report() {
  console.error('Node %s, zlib %s, Brotli %s', process.versions.node,
    process.versions.zlib, process.versions.brotli);
  console.log('profile,workbench,bytes,gzip9,brotli11');
  for (const [profile, options] of Object.entries(profiles)) {
    const total = {bytes: 0, gzip9: 0, brotli11: 0};
    for (const [pkg, widget] of Object.entries(workbenches)) {
      const outfile = pkg + '/inst/htmlwidgets/' + widget + '.js';
      const {outputFiles} = await compile(pkg, {outfile, ...options});
      const suffix = options.sourcemap === 'external' ? '.js.map' : '.js';
      const asset = outputFiles.find(file => file.path.endsWith(suffix));
      const measured = sizes(asset.contents);
      for (const key of Object.keys(total)) total[key] += measured[key];
      console.log([profile, pkg, ...Object.values(measured)].join(','));
    }
    console.log([profile, 'total', ...Object.values(total)].join(','));
  }
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url))
  await report();
