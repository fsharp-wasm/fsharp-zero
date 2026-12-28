// runs a WASI module built by fsz; the exit code is the program's
//   node wasi.mjs [--dir <directory>]... <module> [argument]...
import { lstatSync, readFileSync, readlinkSync, realpathSync } from 'node:fs';
import { basename, dirname, join, resolve, sep } from 'node:path';
import { WASI } from 'node:wasi';

const rest = process.argv.slice(2);
const preopens = {};
while (rest[0] === '--dir') {
    const [, directory] = rest.splice(0, 2);
    preopens[directory] = directory;
}

const wasi = new WASI({ version: 'preview1', returnOnExit: true, env: process.env, args: rest, preopens });
const imports = wasi.getImportObject();
let instance;

// node:wasi follows a symbolic link out of a preopened directory (Wasmtime does not), so where a path really leads is
// checked here: it stays in the directory it was opened through.  Its own documentation says it is no boundary for untrusted code: run that on Wasmtime.
const opened = Object.keys(preopens); // descriptors 3, 4, … in this order
const roots = opened.map((directory) => realpathSync(directory));
const within = (path, root) => path === root || path.startsWith(root.endsWith(sep) ? root : root + sep);

// where a path leads; of what does not exist yet, where it would be made
function real(path, hops = 40) {
    if (hops === 0) return undefined;
    try {
        return realpathSync(path);
    } catch {}
    try {
        if (lstatSync(path).isSymbolicLink()) return real(resolve(dirname(path), readlinkSync(path)), hops - 1);
    } catch {}
    const parent = dirname(path);
    if (parent === path) return path;
    const above = real(parent, hops - 1);
    return above && join(above, basename(path));
}

// each path argument of a call: [descriptor, address, length, whether a link as the last name is followed]
const open = [[0, 2, 3, true]];
const entry = [[0, 1, 2, false]];
const guarded = {
    path_open: open,
    path_filestat_get: open,
    path_create_directory: entry,
    path_remove_directory: entry,
    path_unlink_file: entry,
    path_rename: [...entry, [3, 4, 5, false]],
};

const notCapable = 76;
const text = (address, length) => Buffer.from(instance.exports.memory.buffer, address, length).toString('utf8');

for (const [name, paths] of Object.entries(guarded)) {
    const call = imports.wasi_snapshot_preview1[name];
    imports.wasi_snapshot_preview1[name] = (...args) => {
        const allowed = paths.every(([fd, address, length, followed]) => {
            const directory = opened[args[fd] - 3];
            if (directory === undefined) return true; // not a preopened one: node answers
            const path = resolve(directory, text(args[address], args[length]));
            const root = roots[args[fd] - 3];
            const target = followed || path === root ? real(path) : real(dirname(path));
            return target !== undefined && within(target, root);
        });
        return allowed ? call(...args) : notCapable;
    };
}

const module = await WebAssembly.compile(readFileSync(rest[0]));
instance = await WebAssembly.instantiate(module, imports);

try {
    process.exitCode = wasi.start(instance);
} catch (error) {
    if (!(error instanceof WebAssembly.RuntimeError)) throw error;
    // a trap is an abort, as an unhandled exception is under .NET
    console.error(error.message);
    process.exitCode = 134;
}
