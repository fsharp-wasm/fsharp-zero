/// The instructions of the machine.  Their bodies are never compiled: the back end knows these functions by name.
module FSharp.Zero.Prelude.Wasm

let private instruction () = failwith "a machine instruction"

let store8 (address: int) (value: int) : unit = instruction ()
let store32 (address: int) (value: int) : unit = instruction ()
let load32 (address: int) : int = instruction ()
let memorySize () : int = instruction ()
let memoryGrow (pages: int) : int = instruction ()
let fdWrite (fd: int) (iovs: int) (count: int) (written: int) : int = instruction ()
let procExit (code: int) : unit = instruction ()

/// a string and a `char[]` are the same array: these two do not copy, so the array must not be changed afterwards
let asString (chars: char[]) : string = instruction ()
let asChars (text: string) : char[] = instruction ()
let copyChars (source: char[]) (sourceIndex: int) (target: char[]) (targetIndex: int) (count: int) : unit = instruction ()

let float64Bits (value: float) : int64 = instruction ()
