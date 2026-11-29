/* CLI export helper: retain the old complete file while Windows readers close. */
const fs = require('node:fs');
const crypto = require('node:crypto');
function atomicWrite(file, text) {
  const temporary = `${file}.${process.pid}.${crypto.randomBytes(6).toString('hex')}.part`;
  let written = false;
  for (let attempt = 0; attempt < 6; attempt++) {
    try {
      if (!written) { fs.writeFileSync(temporary, text, 'utf8'); written = true; }
      fs.renameSync(temporary, file);
      return;
    } catch (error) {
      if (attempt === 5 || !['EACCES', 'EBUSY', 'EPERM', 'EINVAL'].includes(error.code)) throw error;
      Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, Math.min(200 * 2 ** attempt, 2000));
    }
  }
}
module.exports = {atomicWrite};
