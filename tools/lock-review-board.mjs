// Encrypts the IRT Review Board questions so they stay hidden until class.
// The plain questions are NOT in this repository. Keep them privately.
//
// Usage: node tools/lock-review-board.mjs <questions.json> <passcode>
// Rewrites the LOCKED block in assets/review-board.js.
// The page asks for the passcode and decrypts in the browser
// (PBKDF2-SHA256, 200,000 rounds -> AES-GCM 256).
import { readFileSync, writeFileSync } from 'node:fs';
import { webcrypto as crypto } from 'node:crypto';

const [src, pass] = process.argv.slice(2);
if (!src || !pass) { console.error('Usage: node tools/lock-review-board.mjs <questions.json> <passcode>'); process.exit(1); }
const plain = JSON.stringify(JSON.parse(readFileSync(src, 'utf8')));
const enc = new TextEncoder();
const salt = crypto.getRandomValues(new Uint8Array(16)), iv = crypto.getRandomValues(new Uint8Array(12));
const base = await crypto.subtle.importKey('raw', enc.encode(pass.trim().toLowerCase()), 'PBKDF2', false, ['deriveKey']);
const key = await crypto.subtle.deriveKey({ name: 'PBKDF2', salt, iterations: 200000, hash: 'SHA-256' }, base, { name: 'AES-GCM', length: 256 }, false, ['encrypt']);
const data = new Uint8Array(await crypto.subtle.encrypt({ name: 'AES-GCM', iv }, key, enc.encode(plain)));
const b64 = (u) => Buffer.from(u).toString('base64');
const block = `  const LOCKED = { salt: '${b64(salt)}', iv: '${b64(iv)}', data:\n    '${b64(data).replace(/(.{100})/g, "$1' +\n    '")}' };`;
const file = 'assets/review-board.js';
const js = readFileSync(file, 'utf8');
const a = js.indexOf('  const LOCKED = {'), b = js.indexOf('};', a) + 2;
if (a < 0) { console.error('No LOCKED block found in ' + file); process.exit(1); }
writeFileSync(file, js.slice(0, a) + block + js.slice(b));
console.log('Locked ' + JSON.parse(plain).flat().length + ' questions into ' + file);
