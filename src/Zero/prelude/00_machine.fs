/// The instructions of the machine.  Their bodies are never compiled: the back end knows these functions by name.
module FSharp.Zero.Prelude.Wasm

let private instruction () = failwith "a machine instruction"

let store8 (address: int) (value: int) : unit = instruction ()
let store32 (address: int) (value: int) : unit = instruction ()
let load32 (address: int) : int = instruction ()
let load8 (address: int) : int = instruction ()
let memorySize () : int = instruction ()
let memoryGrow (pages: int) : int = instruction ()
let fdWrite (fd: int) (iovs: int) (count: int) (written: int) : int = instruction ()
let procExit (code: int) : unit = instruction ()
let environSizesGet (count: int) (size: int) : int = instruction ()
let environGet (pointers: int) (block: int) : int = instruction ()
let argsSizesGet (count: int) (size: int) : int = instruction ()
let argsGet (pointers: int) (block: int) : int = instruction ()
let fdRead (fd: int) (iovs: int) (count: int) (read: int) : int = instruction ()
let fdClose (fd: int) : int = instruction ()

/// a number for the identity of a value: what `obj.ReferenceEquals` can find equal has the same
let identityHash (value: 'T) : int = instruction ()

/// a curried function of the type `'T` that hands all its arguments to `finish`: what reflection does for a format
/// whose text is only known when the program runs
let collected (finish: obj[] -> string) : 'T = instruction ()
let fdReaddir (fd: int) (buffer: int) (length: int) (cookie: int64) (used: int) : int = instruction ()
let fdPrestatGet (fd: int) (result: int) : int = instruction ()
let fdPrestatDirName (fd: int) (name: int) (length: int) : int = instruction ()

let pathOpen
    (fd: int)
    (lookup: int)
    (path: int)
    (length: int)
    (openFlags: int)
    (rights: int64)
    (inherited: int64)
    (fdFlags: int)
    (opened: int)
    : int =
    instruction ()

let pathFilestatGet (fd: int) (lookup: int) (path: int) (length: int) (result: int) : int = instruction ()
let pathCreateDirectory (fd: int) (path: int) (length: int) : int = instruction ()
let pathRemoveDirectory (fd: int) (path: int) (length: int) : int = instruction ()
let pathUnlinkFile (fd: int) (path: int) (length: int) : int = instruction ()
let pathRename (fd: int) (path: int) (length: int) (toFd: int) (toPath: int) (toLength: int) : int = instruction ()
let pollOneoff (subscriptions: int) (events: int) (count: int) (written: int) : int = instruction ()
/// nanoseconds of the clock (1: monotonic), 8 bytes at `result`
let clockTimeGet (clock: int) (precision: int64) (result: int) : int = instruction ()
/// a trap: the host reports the program as aborted
let abort () : unit = instruction ()

/// a string and a `char[]` are the same array: these two do not copy, so the array must not be changed afterwards
let asString (chars: char[]) : string = instruction ()
let asChars (text: string) : char[] = instruction ()
let copyChars (source: char[]) (sourceIndex: int) (target: char[]) (targetIndex: int) (count: int) : unit = instruction ()

let float64Bits (value: float) : int64 = instruction ()
let float64OfBits (bits: int64) : float = instruction ()
/// to the nearest integer, halves to even
let nearest (value: float) : float = instruction ()

/// `value / count` in the type of the value, which `average` needs
let divideByInt<'T> (value: 'T) (count: int) : 'T = instruction ()

/// the zero of a number type
let zero<'T> () : 'T = instruction ()

/// the kind of an exception, and the construction of the one kind F# code cannot name without System types
let exceptionKind (error: exn) : int = instruction ()
let keyNotFound<'T> (message: string) : 'T = instruction ()

/// replaces the tail of a cell, for a list that nobody else has seen yet
let setTail<'T> (cell: 'T list) (tail: 'T list) : unit = instruction ()

/// the value one above, for the types `..` counts in steps of one
let successor<'T> (value: 'T) : 'T = instruction ()
