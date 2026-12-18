// Authenticated encryption of a compact seed. Never print keys or plaintext.
const crypto = require('node:crypto');
const fs = require('node:fs');
const [mode, input, output] = process.argv.slice(2);
const key = Buffer.from(process.env.CHESS_SEED_KEY || '', 'base64');
if (key.length !== 32) throw Error('Missing or invalid CHESS_SEED_KEY');
const data = fs.readFileSync(input);
const magic = Buffer.from('JRCHESS1');
let bytes;
if (mode === 'pack') {
  const iv = crypto.randomBytes(12);
  const cipher = crypto.createCipheriv('aes-256-gcm', key, iv);
  cipher.setAAD(magic);
  const ciphertext = Buffer.concat([cipher.update(data), cipher.final()]);
  bytes = Buffer.concat([magic, iv, cipher.getAuthTag(), ciphertext]);
} else if (mode === 'restore') {
  if (!data.subarray(0,8).equals(magic)) throw Error('Invalid seed format');
  const cipher = crypto.createDecipheriv('aes-256-gcm', key, data.subarray(8,20));
  cipher.setAAD(magic);
  cipher.setAuthTag(data.subarray(20,36));
  bytes = Buffer.concat([cipher.update(data.subarray(36)), cipher.final()]);
} else throw Error('Unknown mode');
fs.writeFileSync(output, bytes, {flag:'wx', mode:0o600});
