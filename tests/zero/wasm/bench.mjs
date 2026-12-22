// node bench.mjs <module.wasm built by fsz>  →  "<printed checksum> <best ms of 7 runs after one warm-up>"
import { readFileSync } from 'node:fs';
import { performance } from 'node:perf_hooks';

let memory;
let printed = '';

const wasi = {
    fd_write(_fd, vectors, count, written) {
        const view = new DataView(memory.buffer);
        let total = 0;
        for (let i = 0; i < count; i++) {
            const [at, length] = [view.getUint32(vectors + 8 * i, true), view.getUint32(vectors + 8 * i + 4, true)];
            printed += new TextDecoder().decode(new Uint8Array(memory.buffer, at, length));
            total += length;
        }
        view.setUint32(written, total, true);
        return 0;
    },
};

const imports = new Proxy(wasi, { get: (implemented, name) => implemented[name] ?? (() => 0) });
const { instance } = await WebAssembly.instantiate(readFileSync(process.argv[2]), { wasi_snapshot_preview1: imports });
memory = instance.exports.memory;

instance.exports._start();
const checksum = printed.trim();
let best = Infinity;

for (let i = 0; i < 7; i++) {
    const from = performance.now();
    instance.exports._start();
    best = Math.min(best, performance.now() - from);
}

console.log(`${checksum} ${best.toFixed(3)}`);
