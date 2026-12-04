#!/usr/bin/env node
// Computes the canonical SHA-256 staleness digest for Bucktracker's
// TypeScript/CSS frontend sources (MOD-4b §3.1 item 4) and writes it,
// as lowercase hex plus a trailing newline, to static/frontend.sha256
// — committed alongside the built static/app.min.{js,css} themselves.
//
// test/Api/AssetsSpec.hs recomputes this exact same digest in pure
// Haskell (cryptohash-sha256 + base16-bytestring, via the already-
// shared Domain.Import.sha256Hex — zero Node required at test time)
// and asserts it still matches: any edit to frontend/ or package*.json
// without a following `npm run build` fails `stack test` immediately.
// Keep the two implementations in lock-step if this file ever changes.
//
// Canonical hash input: package.json, this file, package-lock.json
// (if present), and every *.ts under frontend/ts/ plus *.css under
// frontend/css/ — each path normalized to POSIX forward slashes and
// the whole list sorted by ASCII byte order, then fed into one
// SHA-256 as
//   posixPath + "\0" + decimalByteLength + "\0" + normalizedBytes + "\0"
// where normalizedBytes is the file's own UTF-8 bytes with every
// "\r\n" replaced by "\n" first, and decimalByteLength is that
// normalized byte length, as decimal ASCII text — unambiguous
// framing, so nothing a path or a file's own bytes could ever contain
// is mistakable for the boundary between entries.
import { createHash } from 'node:crypto';
import { readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { join, relative } from 'node:path';
import { fileURLToPath } from 'node:url';

const repoRoot = join(fileURLToPath(new URL('.', import.meta.url)), '..');

function toPosix(path) {
  return path.split('\\').join('/');
}

function listFilesRecursive(dir) {
  const files = [];
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    const full = join(dir, entry.name);
    if (entry.isDirectory()) {
      files.push(...listFilesRecursive(full));
    } else if (entry.isFile()) {
      files.push(full);
    }
  }
  return files;
}

function fileExists(path) {
  try {
    statSync(path);
    return true;
  } catch {
    return false;
  }
}

function collectInputPaths() {
  const lockPath = join(repoRoot, 'package-lock.json');
  return [
    join(repoRoot, 'package.json'),
    join(repoRoot, 'frontend', 'stamp.mjs'),
    ...listFilesRecursive(join(repoRoot, 'frontend', 'ts')).filter((p) => p.endsWith('.ts')),
    ...listFilesRecursive(join(repoRoot, 'frontend', 'css')).filter((p) => p.endsWith('.css')),
    ...(fileExists(lockPath) ? [lockPath] : []),
  ];
}

function canonicalDigest() {
  const posixPaths = collectInputPaths()
    .map((absolute) => toPosix(relative(repoRoot, absolute)))
    .sort();
  const hash = createHash('sha256');
  for (const posixPath of posixPaths) {
    const raw = readFileSync(join(repoRoot, posixPath));
    const normalized = Buffer.from(raw.toString('utf8').replace(/\r\n/g, '\n'), 'utf8');
    hash.update(posixPath, 'utf8');
    hash.update('\0', 'utf8');
    hash.update(String(normalized.length), 'utf8');
    hash.update('\0', 'utf8');
    hash.update(normalized);
    hash.update('\0', 'utf8');
  }
  return hash.digest('hex');
}

writeFileSync(join(repoRoot, 'static', 'frontend.sha256'), canonicalDigest() + '\n');
console.log('Wrote static/frontend.sha256');
