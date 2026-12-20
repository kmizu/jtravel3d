// Blender 5.3. Preserve block offsets and remove workstation paths from the public copies.
const fs = require('node:fs'), z = require('node:zlib');
fs.mkdirSync('models', { recursive: true });
for (const file of fs.readdirSync('maps').filter(n => n.endsWith('.blend'))) {
  const data = z.zstdDecompressSync(fs.readFileSync('maps/' + file));
  const paths = /[A-Za-z]:[\\/]Users[\\/][^\0\r\n]{1,512}(?=\0)/gi;
  for (const match of data.toString('latin1').matchAll(paths)) {
    const path = match[0], i = match.index;
    const replacement = /[\\/]reports[\\/]/i.test(path) ? '//../reports/' + path.split(/[\\/]/).pop() : '//';
    if (replacement.length > path.length) throw new Error('Address too long');
    data.fill(0, i, i + path.length);
    data.write(replacement, i, 'latin1');
  }
  const packed = z.zstdCompressSync(data);
  if (!z.zstdDecompressSync(packed).equals(data)) throw new Error('Round trip failed');
  fs.writeFileSync('models/' + file, packed);
}
