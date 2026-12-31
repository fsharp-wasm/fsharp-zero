; The native runtime of fsharp-zero: the heap, reference counting, the linear memory and the few calls of WASI
; preview 1 that compiled programs make.  What depends on the program's types (`fs_children`, `fs_size`,
; `fs_drop_globals`) is emitted with it.
;
; An object starts with a header of 8 bytes: its reference count and the number of its type.
; One thread: the counts are not atomic.

declare noalias ptr @malloc(i64)
declare i32 @clock_gettime(i32, ptr)
declare i32 @nanosleep(ptr, ptr)
declare void @free(ptr)
declare ptr @realloc(ptr, i64)
declare i64 @write(i32, ptr, i64)
declare i64 @read(i32, ptr, i64)
@environ = external global ptr
declare void @exit(i32) noreturn
declare ptr @getenv(ptr)
declare ptr @mmap(ptr, i64, i32, i32, i32, i64)
declare i64 @strlen(ptr)
declare i32 @dprintf(i32, ptr, ...)
declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)

; ── the heap: free lists of 16-byte size classes up to 512 bytes, cut from chunks of 256 KiB ────────────────────────
; A freed cell is the first one handed out again, so what is taken apart and rebuilt stays in place and in cache.

; with `FSZ_RC_CHECK` every cell is one of `malloc`'s, so that a memory checker sees a use after it was freed
@heap.pooled = internal constant i1 true
@heap.lists = internal global [33 x ptr] zeroinitializer
@heap.next = internal global ptr null
@heap.left = internal global i64 0
@rc.allocations = internal global i64 0
@rc.frees = internal global i64 0
@rc.reuses = internal global i64 0

define internal fastcc noalias ptr @heap_alloc(i64 %size) {
  call void @fs_safepoint()
  %count = load i64, ptr @rc.allocations
  %more = add i64 %count, 1
  store i64 %more, ptr @rc.allocations
  %over = icmp ugt i64 %size, 512
  %pooled = load i1, ptr @heap.pooled
  %unpooled = xor i1 %pooled, true
  %large = or i1 %over, %unpooled
  br i1 %large, label %big, label %small
big:
  %m = call ptr @malloc(i64 %size)
  %none = icmp eq ptr %m, null
  br i1 %none, label %oom, label %given
given:
  ret ptr %m
small:
  %up = add i64 %size, 15
  %class = lshr i64 %up, 4
  %slot = getelementptr [33 x ptr], ptr @heap.lists, i64 0, i64 %class
  %head = load ptr, ptr %slot
  %empty = icmp eq ptr %head, null
  br i1 %empty, label %cut, label %reuse
reuse:
  %following = load ptr, ptr %head
  store ptr %following, ptr %slot
  ret ptr %head
cut:
  %bytes = shl i64 %class, 4
  %left = load i64, ptr @heap.left
  %short = icmp ult i64 %left, %bytes
  br i1 %short, label %chunk, label %take
chunk:
  %c = call ptr @malloc(i64 262144)
  %nochunk = icmp eq ptr %c, null
  br i1 %nochunk, label %oom, label %fresh
fresh:
  store ptr %c, ptr @heap.next
  store i64 262144, ptr @heap.left
  br label %take
take:
  %at = load ptr, ptr @heap.next
  %rest = load i64, ptr @heap.left
  %after = getelementptr i8, ptr %at, i64 %bytes
  %remaining = sub i64 %rest, %bytes
  store ptr %after, ptr @heap.next
  store i64 %remaining, ptr @heap.left
  ret ptr %at
oom:
  call void @rt_trap(ptr @.oom)
  unreachable
}

; a cell was built into where another was taken apart
define internal void @rc_reused() alwaysinline {
  %count = load i64, ptr @rc.reuses
  %more = add i64 %count, 1
  store i64 %more, ptr @rc.reuses
  ret void
}

; a cell that was kept for reuse and not needed
define internal void @rc_discard(ptr %p, i64 %size) {
  %none = icmp eq ptr %p, null
  br i1 %none, label %done, label %give
give:
  call fastcc void @heap_free(ptr %p, i64 %size)
  br label %done
done:
  ret void
}

define internal fastcc void @heap_free(ptr %p, i64 %size) {
  %count = load i64, ptr @rc.frees
  %more = add i64 %count, 1
  store i64 %more, ptr @rc.frees
  %over = icmp ugt i64 %size, 512
  %pooled = load i1, ptr @heap.pooled
  %unpooled = xor i1 %pooled, true
  %large = or i1 %over, %unpooled
  br i1 %large, label %big, label %small
big:
  call void @free(ptr %p)
  ret void
small:
  %up = add i64 %size, 15
  %class = lshr i64 %up, 4
  %slot = getelementptr [33 x ptr], ptr @heap.lists, i64 0, i64 %class
  %head = load ptr, ptr %slot
  store ptr %head, ptr %p
  store ptr %p, ptr %slot
  ret void
}

; ── reference counting ──────────────────────────────────────────────────────────────────────────────────────────────

define internal void @rc_dup(ptr %p) alwaysinline {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %count
count:
  %rc = load i32, ptr %p
  %more = add i32 %rc, 1
  store i32 %more, ptr %p
  br label %done
done:
  ret void
}

define internal void @rc_drop(ptr %p) alwaysinline {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %count
count:
  %rc = load i32, ptr %p
  %less = sub i32 %rc, 1
  store i32 %less, ptr %p
  %dead = icmp eq i32 %less, 0
  br i1 %dead, label %release, label %done
release:
  call fastcc void @rc_release(ptr %p)
  br label %done
done:
  ret void
}

; What dies with an object is kept on a stack of its own, so that a long list is freed without recursion.
@dead.items = internal global ptr null
@dead.count = internal global i64 0
@dead.room = internal global i64 0

define internal fastcc void @dead_push(ptr %p) {
  %count = load i64, ptr @dead.count
  %room = load i64, ptr @dead.room
  %full = icmp eq i64 %count, %room
  br i1 %full, label %grow, label %store
grow:
  %twice = shl i64 %room, 1
  %wanted = add i64 %twice, 64
  %bytes = shl i64 %wanted, 3
  %old = load ptr, ptr @dead.items
  %new = call ptr @realloc(ptr %old, i64 %bytes)
  %failed = icmp eq ptr %new, null
  br i1 %failed, label %oom, label %grown
oom:
  call void @rt_trap(ptr @.oom)
  unreachable
grown:
  store ptr %new, ptr @dead.items
  store i64 %wanted, ptr @dead.room
  br label %store
store:
  %items = load ptr, ptr @dead.items
  %slot = getelementptr ptr, ptr %items, i64 %count
  store ptr %p, ptr %slot
  %more = add i64 %count, 1
  store i64 %more, ptr @dead.count
  ret void
}

; a reference held by an object that is being freed
define internal fastcc void @rc_child(ptr %p) {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %count
count:
  %rc = load i32, ptr %p
  %less = sub i32 %rc, 1
  store i32 %less, ptr %p
  %dead = icmp eq i32 %less, 0
  br i1 %dead, label %push, label %done
push:
  call fastcc void @dead_push(ptr %p)
  br label %done
done:
  ret void
}

define internal fastcc void @rc_release(ptr %first) noinline {
entry:
  br label %free
free:
  %p = phi ptr [ %first, %entry ], [ %next, %pop ]
  call fastcc void @fs_children(ptr %p)
  ; an object the collector has noted stays until it looks, its count zero
  %word = load i32, ptr %p
  %noted = and i32 %word, 1073741824
  %unnoted = icmp eq i32 %noted, 0
  br i1 %unnoted, label %give, label %next.dead
give:
  %size = call fastcc i64 @fs_size(ptr %p)
  call fastcc void @heap_free(ptr %p, i64 %size)
  br label %next.dead
next.dead:
  %count = load i64, ptr @dead.count
  %none = icmp eq i64 %count, 0
  br i1 %none, label %done, label %pop
pop:
  %less = sub i64 %count, 1
  store i64 %less, ptr @dead.count
  %items = load ptr, ptr @dead.items
  %slot = getelementptr ptr, ptr %items, i64 %less
  %next = load ptr, ptr %slot
  br label %free
done:
  ret void
}

; ── cycles: trial deletion (Bacon and Rajan), for the types that can form one only ──────────────────────────────────
; The word of the count carries, above the count (bits 0-27), the colour (28-29) and whether the object is noted (30).
; black 0: in use; gray 1: its counts are being taken away on trial; white 2: garbage; purple 3: may be a root of it.
; The reference reuse asks for a count of exactly 1, so a noted object is never built over.

%vec = type { ptr, i64, i64 }
@cyc.roots = internal global %vec zeroinitializer
@cyc.work = internal global %vec zeroinitializer
@cyc.black = internal global %vec zeroinitializer
@cyc.white = internal global %vec zeroinitializer
@cyc.threshold = internal global i64 10000
@cyc.walked = internal global i64 0
@cyc.total = internal global i64 0
@.walked = private unnamed_addr constant [21 x i8] c"cycles: %lld walked\0A\00"

define internal fastcc void @cyc_walk() alwaysinline {
  %walked = load i64, ptr @cyc.walked
  %more = add i64 %walked, 1
  store i64 %more, ptr @cyc.walked
  ret void
}

define internal fastcc void @vec_push(ptr %v, ptr %p) {
  %countAt = getelementptr %vec, ptr %v, i32 0, i32 1
  %roomAt = getelementptr %vec, ptr %v, i32 0, i32 2
  %count = load i64, ptr %countAt
  %room = load i64, ptr %roomAt
  %full = icmp eq i64 %count, %room
  br i1 %full, label %grow, label %store
grow:
  %twice = shl i64 %room, 1
  %wanted = add i64 %twice, 64
  %bytes = shl i64 %wanted, 3
  %old = load ptr, ptr %v
  %new = call ptr @realloc(ptr %old, i64 %bytes)
  %failed = icmp eq ptr %new, null
  br i1 %failed, label %oom, label %grown
oom:
  call void @rt_trap(ptr @.oom)
  unreachable
grown:
  store ptr %new, ptr %v
  store i64 %wanted, ptr %roomAt
  br label %store
store:
  %items = load ptr, ptr %v
  %slot = getelementptr ptr, ptr %items, i64 %count
  store ptr %p, ptr %slot
  %more = add i64 %count, 1
  store i64 %more, ptr %countAt
  ret void
}

; the last one, or null
define internal fastcc ptr @vec_pop(ptr %v) {
  %countAt = getelementptr %vec, ptr %v, i32 0, i32 1
  %count = load i64, ptr %countAt
  %none = icmp eq i64 %count, 0
  br i1 %none, label %empty, label %take
empty:
  ret ptr null
take:
  %less = sub i64 %count, 1
  store i64 %less, ptr %countAt
  %items = load ptr, ptr %v
  %slot = getelementptr ptr, ptr %items, i64 %less
  %p = load ptr, ptr %slot
  ret ptr %p
}

; a count went down and did not reach zero: what is left may be held by a cycle only
define internal fastcc void @cyc_suspect(ptr %p, i32 %word) {
  %watched = call fastcc i1 @fs_watched(ptr %p)
  br i1 %watched, label %mine, label %done
mine:
  ; purple and noted
  %marked = or i32 %word, 1879048192
  store i32 %marked, ptr %p
  %noted = and i32 %word, 1073741824
  %new = icmp eq i32 %noted, 0
  br i1 %new, label %note, label %done
note:
  call fastcc void @vec_push(ptr @cyc.roots, ptr %p)
  br label %done
done:
  ret void
}

define internal void @rc_drop_cyclic(ptr %p) {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %count
count:
  %rc = load i32, ptr %p
  %less = sub i32 %rc, 1
  store i32 %less, ptr %p
  %left = and i32 %less, 268435455
  %dead = icmp eq i32 %left, 0
  br i1 %dead, label %release, label %suspect
release:
  call fastcc void @rc_release(ptr %p)
  br label %done
suspect:
  call fastcc void @cyc_suspect(ptr %p, i32 %less)
  br label %done
done:
  ret void
}

define internal fastcc void @rc_child_cyclic(ptr %p) {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %count
count:
  %rc = load i32, ptr %p
  %less = sub i32 %rc, 1
  store i32 %less, ptr %p
  %left = and i32 %less, 268435455
  %dead = icmp eq i32 %left, 0
  br i1 %dead, label %push, label %suspect
push:
  call fastcc void @dead_push(ptr %p)
  br label %done
suspect:
  call fastcc void @cyc_suspect(ptr %p, i32 %less)
  br label %done
done:
  ret void
}

; one reference out of a candidate, seen by the phase of `mode`: 0 takes it away on trial, 1 looks at its target,
; 2 gives it back, 3 gathers what is white, 4 lets go of what the trial never touched
define internal fastcc void @cyc_edge(ptr %p, i32 %mode) {
  %null = icmp eq ptr %p, null
  br i1 %null, label %done, label %go
go:
  %watched = call fastcc i1 @fs_watched(ptr %p)
  br i1 %watched, label %mine, label %other
other:
  %letting = icmp eq i32 %mode, 4
  br i1 %letting, label %release, label %done
release:
  call fastcc void @rc_child(ptr %p)
  br label %done
mine:
  %word = load i32, ptr %p
  %colour = and i32 %word, 805306368
  switch i32 %mode, label %done [ i32 0, label %trial
                                  i32 1, label %look
                                  i32 2, label %back
                                  i32 3, label %gather ]
trial:
  %less = sub i32 %word, 1
  %gray = icmp eq i32 %colour, 268435456
  %cleared = and i32 %less, -805306369
  %grayed = or i32 %cleared, 268435456
  %after = select i1 %gray, i32 %less, i32 %grayed
  store i32 %after, ptr %p
  br i1 %gray, label %done, label %follow
follow:
  call fastcc void @cyc_walk()
  call fastcc void @vec_push(ptr @cyc.work, ptr %p)
  br label %done
look:
  call fastcc void @vec_push(ptr @cyc.work, ptr %p)
  br label %done
back:
  %more = add i32 %word, 1
  %blackened = and i32 %more, -805306369
  store i32 %blackened, ptr %p
  %black = icmp eq i32 %colour, 0
  br i1 %black, label %done, label %restore
restore:
  call fastcc void @vec_push(ptr @cyc.black, ptr %p)
  br label %done
gather:
  ; white and not noted: a noted one is gathered when its turn as a root comes
  %both = and i32 %word, 1879048192
  %white = icmp eq i32 %both, 536870912
  br i1 %white, label %taken, label %done
taken:
  %freed = and i32 %word, -805306369
  store i32 %freed, ptr %p
  call fastcc void @vec_push(ptr @cyc.work, ptr %p)
  br label %done
done:
  ret void
}

define internal fastcc void @cyc_scan_black(ptr %first) {
entry:
  %word = load i32, ptr %first
  %cleared = and i32 %word, -805306369
  store i32 %cleared, ptr %first
  br label %visit
visit:
  %p = phi ptr [ %first, %entry ], [ %next, %pop ]
  call fastcc void @fs_visit(ptr %p, i32 2)
  br label %pop
pop:
  %next = call fastcc ptr @vec_pop(ptr @cyc.black)
  %none = icmp eq ptr %next, null
  br i1 %none, label %done, label %visit
done:
  ret void
}

define internal fastcc void @cyc_collect() noinline {
entry:
  %countAt = getelementptr %vec, ptr @cyc.roots, i32 0, i32 1
  %count = load i64, ptr %countAt
  %items = load ptr, ptr @cyc.roots
  br label %mark
; take the counts of everything behind the roots away, keeping the roots that are still suspect
mark:
  %i = phi i64 [ 0, %entry ], [ %i.next, %mark.on ]
  %kept = phi i64 [ 0, %entry ], [ %kept.next, %mark.on ]
  %mark.more = icmp ult i64 %i, %count
  br i1 %mark.more, label %mark.root, label %scan.start
mark.root:
  %at = getelementptr ptr, ptr %items, i64 %i
  %s = load ptr, ptr %at
  %word = load i32, ptr %s
  %colour = and i32 %word, 805306368
  %purple = icmp eq i32 %colour, 805306368
  %held = and i32 %word, 268435455
  %alive = icmp ne i32 %held, 0
  %suspect = and i1 %purple, %alive
  br i1 %suspect, label %mark.gray, label %mark.drop
mark.gray:
  %cleared = and i32 %word, -805306369
  %grayed = or i32 %cleared, 268435456
  store i32 %grayed, ptr %s
  %keepAt = getelementptr ptr, ptr %items, i64 %kept
  store ptr %s, ptr %keepAt
  call fastcc void @cyc_walk()
  call fastcc void @fs_visit(ptr %s, i32 0)
  br label %mark.drain
mark.drain:
  %x = call fastcc ptr @vec_pop(ptr @cyc.work)
  %drained = icmp eq ptr %x, null
  br i1 %drained, label %mark.kept, label %mark.visit
mark.visit:
  call fastcc void @fs_visit(ptr %x, i32 0)
  br label %mark.drain
mark.kept:
  %kept.more = add i64 %kept, 1
  br label %mark.on
mark.drop:
  %unnoted = and i32 %word, -1073741825
  store i32 %unnoted, ptr %s
  ; a gray one that counts nothing is being tried from an earlier root; only one outside that is truly dead
  %gray = icmp eq i32 %colour, 268435456
  %kept.on = or i1 %alive, %gray
  br i1 %kept.on, label %mark.on, label %mark.free
mark.free:
  ; it died while noted: its references are gone already, its memory goes now
  %size = call fastcc i64 @fs_size(ptr %s)
  call fastcc void @heap_free(ptr %s, i64 %size)
  br label %mark.on
mark.on:
  %kept.next = phi i64 [ %kept.more, %mark.kept ], [ %kept, %mark.drop ], [ %kept, %mark.free ]
  %i.next = add i64 %i, 1
  br label %mark
; what something outside still holds gets its counts back, with all behind it; the rest is white
scan.start:
  br label %scan
scan:
  %j = phi i64 [ 0, %scan.start ], [ %j.next, %scan.on ]
  %scan.more = icmp ult i64 %j, %kept
  br i1 %scan.more, label %scan.root, label %gather.start
scan.root:
  %at2 = getelementptr ptr, ptr %items, i64 %j
  %r = load ptr, ptr %at2
  call fastcc void @vec_push(ptr @cyc.work, ptr %r)
  br label %scan.drain
scan.drain:
  %y = call fastcc ptr @vec_pop(ptr @cyc.work)
  %scanned = icmp eq ptr %y, null
  br i1 %scanned, label %scan.on, label %scan.one
scan.one:
  %wy = load i32, ptr %y
  %cy = and i32 %wy, 805306368
  %isgray = icmp eq i32 %cy, 268435456
  br i1 %isgray, label %scan.gray, label %scan.drain
scan.gray:
  %hy = and i32 %wy, 268435455
  %external = icmp ne i32 %hy, 0
  br i1 %external, label %scan.live, label %scan.dead
scan.live:
  call fastcc void @cyc_scan_black(ptr %y)
  br label %scan.drain
scan.dead:
  %wc = and i32 %wy, -805306369
  %whited = or i32 %wc, 536870912
  store i32 %whited, ptr %y
  call fastcc void @fs_visit(ptr %y, i32 1)
  br label %scan.drain
scan.on:
  %j.next = add i64 %j, 1
  br label %scan
; all the garbage is found before any of it is freed, since white objects refer to each other
gather.start:
  br label %gather
gather:
  %k = phi i64 [ 0, %gather.start ], [ %k.next, %gather.on ]
  %gather.more = icmp ult i64 %k, %kept
  br i1 %gather.more, label %gather.root, label %free.start
gather.root:
  %at3 = getelementptr ptr, ptr %items, i64 %k
  %g = load ptr, ptr %at3
  %wg = load i32, ptr %g
  %ug = and i32 %wg, -1073741825
  store i32 %ug, ptr %g
  call fastcc void @cyc_edge(ptr %g, i32 3)
  br label %gather.drain
gather.drain:
  %z = call fastcc ptr @vec_pop(ptr @cyc.work)
  %gathered = icmp eq ptr %z, null
  br i1 %gathered, label %gather.on, label %gather.one
gather.one:
  call fastcc void @vec_push(ptr @cyc.white, ptr %z)
  call fastcc void @fs_visit(ptr %z, i32 3)
  br label %gather.drain
gather.on:
  %k.next = add i64 %k, 1
  br label %gather
free.start:
  ; what freeing the garbage suspects anew is for the next collection
  store i64 0, ptr %countAt
  %whiteAt = getelementptr %vec, ptr @cyc.white, i32 0, i32 1
  %garbage = load i64, ptr %whiteAt
  %white = load ptr, ptr @cyc.white
  br label %release
; first every piece of garbage lets go of what it holds, while all of it can still be read: what dies of that waits
release:
  %m = phi i64 [ 0, %free.start ], [ %m.next, %release.one ]
  %release.more = icmp ult i64 %m, %garbage
  br i1 %release.more, label %release.one, label %released
release.one:
  %at4 = getelementptr ptr, ptr %white, i64 %m
  %w = load ptr, ptr %at4
  call fastcc void @fs_release_garbage(ptr %w)
  %m.next = add i64 %m, 1
  br label %release
released:
  %d = call fastcc ptr @vec_dead()
  %nodead = icmp eq ptr %d, null
  br i1 %nodead, label %free, label %free.dead
free.dead:
  call fastcc void @rc_release(ptr %d)
  br label %free
free:
  %f = call fastcc ptr @vec_pop(ptr @cyc.white)
  %freedAll = icmp eq ptr %f, null
  br i1 %freedAll, label %adapt, label %free.one
free.one:
  %fsize = call fastcc i64 @fs_size(ptr %f)
  call fastcc void @heap_free(ptr %f, i64 %fsize)
  br label %free
adapt:
  ; the next collection waits for as many suspects as this one walked through objects that lived: however large what is
  ; held, a noted object costs a bounded walk
  %walked = load i64, ptr @cyc.walked
  store i64 0, ptr @cyc.walked
  %total = load i64, ptr @cyc.total
  %total.more = add i64 %total, %walked
  store i64 %total.more, ptr @cyc.total
  ; a quarter of them: four visits to a noted object at most, and less garbage waiting than a whole would leave
  %survived = sub i64 %walked, %garbage
  %part = ashr i64 %survived, 2
  %large = icmp sgt i64 %part, 10000
  %next.limit = select i1 %large, i64 %part, i64 10000
  store i64 %next.limit, ptr @cyc.threshold
  ret void
}

; what `rc_child` left to be released, or null
define internal fastcc ptr @vec_dead() {
  %count = load i64, ptr @dead.count
  %none = icmp eq i64 %count, 0
  br i1 %none, label %empty, label %take
empty:
  ret ptr null
take:
  %less = sub i64 %count, 1
  store i64 %less, ptr @dead.count
  %items = load ptr, ptr @dead.items
  %slot = getelementptr ptr, ptr %items, i64 %less
  %p = load ptr, ptr %slot
  ret ptr %p
}

; at the end of a run: until nothing is suspect
define internal void @cyc_finish() {
entry:
  br label %again
again:
  %count = load i64, ptr getelementptr (%vec, ptr @cyc.roots, i32 0, i32 1)
  %none = icmp eq i64 %count, 0
  br i1 %none, label %done, label %collect
collect:
  call fastcc void @cyc_collect()
  br label %again
done:
  ret void
}

; ── traps ───────────────────────────────────────────────────────────────────────────────────────────────────────────

@.oom = private unnamed_addr constant [14 x i8] c"out of memory\00"
@.trap = private unnamed_addr constant [10 x i8] c"trap: %s\0A\00"

define internal void @rt_trap(ptr %what) noreturn cold noinline {
  call i32 (i32, ptr, ...) @dprintf(i32 2, ptr @.trap, ptr %what)
  call void @exit(i32 134)
  unreachable
}

; ── linear memory: what compiled programs use to talk to the host.  Reserved at once, handed out in pages of 64 KiB ─

@mem = internal global ptr null
@mem.pages = internal global i32 0

define internal void @mem_init() {
  ; PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS | MAP_NORESERVE
  %m = call ptr @mmap(ptr null, i64 1073741824, i32 3, i32 16418, i32 -1, i64 0)
  %failed = icmp eq ptr %m, inttoptr (i64 -1 to ptr)
  br i1 %failed, label %oom, label %ok
oom:
  call void @rt_trap(ptr @.oom)
  unreachable
ok:
  store ptr %m, ptr @mem
  ret void
}

define internal i32 @mem_grow(i32 %pages) {
  %old = load i32, ptr @mem.pages
  %new = add i32 %old, %pages
  %over = icmp ugt i32 %new, 16384
  br i1 %over, label %no, label %yes
no:
  ret i32 -1
yes:
  store i32 %new, ptr @mem.pages
  ret i32 %old
}

define internal ptr @mem_at(i32 %address) alwaysinline {
  %base = load ptr, ptr @mem
  %offset = zext i32 %address to i64
  %p = getelementptr i8, ptr %base, i64 %offset
  ret ptr %p
}

; ── WASI preview 1 ──────────────────────────────────────────────────────────────────────────────────────────────────

@.stats.name = private unnamed_addr constant [13 x i8] c"FSZ_RC_STATS\00"
@.stats = private unnamed_addr constant [56 x i8] c"rc: %lld allocated, %lld reused, %lld freed, %lld live\0A\00"
@argc = internal global i32 0
@argv = internal global ptr null

; at the end of a run, when asked: what was never freed is a leak, or a cycle
define internal void @rc_report() {
  %wanted = call ptr @getenv(ptr @.stats.name)
  %no = icmp eq ptr %wanted, null
  br i1 %no, label %done, label %report
report:
  %a = load i64, ptr @rc.allocations
  %f = load i64, ptr @rc.frees
  %u = load i64, ptr @rc.reuses
  %live = sub i64 %a, %f
  call i32 (i32, ptr, ...) @dprintf(i32 2, ptr @.stats, i64 %a, i64 %u, i64 %f, i64 %live)
  %walked = load i64, ptr @cyc.total
  %collected = icmp ne i64 %walked, 0
  br i1 %collected, label %cycles, label %done
cycles:
  call i32 (i32, ptr, ...) @dprintf(i32 2, ptr @.walked, i64 %walked)
  br label %done
done:
  ret void
}

define internal tailcc void @"wasi.proc_exit"(i32 %code) {
  call void @fs_drop_globals()
  call void @cyc_finish()
  call void @rc_report()
  call void @exit(i32 %code)
  unreachable
}

define internal tailcc i32 @"wasi.fd_write"(i32 %fd, i32 %iovs, i32 %count, i32 %written) {
entry:
  br label %each
each:
  %i = phi i32 [ 0, %entry ], [ %following, %sent ]
  %total = phi i32 [ 0, %entry ], [ %sum, %sent ]
  %more = icmp slt i32 %i, %count
  br i1 %more, label %send, label %done
send:
  %at = shl i32 %i, 3
  %entryAt = add i32 %iovs, %at
  %p = call ptr @mem_at(i32 %entryAt)
  %start = load i32, ptr %p, align 1
  %lengthAt = getelementptr i8, ptr %p, i64 4
  %length = load i32, ptr %lengthAt, align 1
  %data = call ptr @mem_at(i32 %start)
  %n = zext i32 %length to i64
  br label %writing
writing:
  %offset = phi i64 [ 0, %send ], [ %moved, %wrote ]
  %rest = sub i64 %n, %offset
  %left = icmp sgt i64 %rest, 0
  br i1 %left, label %call, label %sent
call:
  %from = getelementptr i8, ptr %data, i64 %offset
  %r = call i64 @write(i32 %fd, ptr %from, i64 %rest)
  %bad = icmp slt i64 %r, 0
  br i1 %bad, label %failed, label %wrote
wrote:
  %moved = add i64 %offset, %r
  br label %writing
failed:
  ret i32 29
sent:
  %sum = add i32 %total, %length
  %following = add i32 %i, 1
  br label %each
done:
  %out = call ptr @mem_at(i32 %written)
  store i32 %total, ptr %out, align 1
  ret i32 0
}

; the arguments and the environment are both lists of C strings, which WASI hands over in two steps
define internal i32 @strings_sizes(ptr %list, i32 %count, i32 %countAt, i32 %sizeAt) {
entry:
  br label %each
each:
  %i = phi i32 [ 0, %entry ], [ %following, %measure ]
  %size = phi i32 [ 0, %entry ], [ %sum, %measure ]
  %more = icmp slt i32 %i, %count
  br i1 %more, label %measure, label %done
measure:
  %slot = getelementptr ptr, ptr %list, i32 %i
  %s = load ptr, ptr %slot
  %n = call i64 @strlen(ptr %s)
  %short = trunc i64 %n to i32
  %with = add i32 %short, 1
  %sum = add i32 %size, %with
  %following = add i32 %i, 1
  br label %each
done:
  %c = call ptr @mem_at(i32 %countAt)
  store i32 %count, ptr %c, align 1
  %z = call ptr @mem_at(i32 %sizeAt)
  store i32 %size, ptr %z, align 1
  ret i32 0
}

define internal i32 @strings_get(ptr %list, i32 %count, i32 %pointers, i32 %buffer) {
entry:
  br label %each
each:
  %i = phi i32 [ 0, %entry ], [ %following, %copy ]
  %at = phi i32 [ %buffer, %entry ], [ %next, %copy ]
  %more = icmp slt i32 %i, %count
  br i1 %more, label %copy, label %done
copy:
  %slot = getelementptr ptr, ptr %list, i32 %i
  %s = load ptr, ptr %slot
  %n = call i64 @strlen(ptr %s)
  %with = add i64 %n, 1
  %offset = shl i32 %i, 2
  %pointerAt = add i32 %pointers, %offset
  %p = call ptr @mem_at(i32 %pointerAt)
  store i32 %at, ptr %p, align 1
  %to = call ptr @mem_at(i32 %at)
  call void @llvm.memcpy.p0.p0.i64(ptr %to, ptr %s, i64 %with, i1 false)
  %short = trunc i64 %with to i32
  %next = add i32 %at, %short
  %following = add i32 %i, 1
  br label %each
done:
  ret i32 0
}

define internal tailcc i32 @"wasi.args_sizes_get"(i32 %countAt, i32 %sizeAt) {
  %count = load i32, ptr @argc
  %list = load ptr, ptr @argv
  %r = call i32 @strings_sizes(ptr %list, i32 %count, i32 %countAt, i32 %sizeAt)
  ret i32 %r
}

define internal tailcc i32 @"wasi.args_get"(i32 %pointers, i32 %buffer) {
  %count = load i32, ptr @argc
  %list = load ptr, ptr @argv
  %r = call i32 @strings_get(ptr %list, i32 %count, i32 %pointers, i32 %buffer)
  ret i32 %r
}

define internal i32 @environ_count() {
entry:
  %list = load ptr, ptr @environ
  br label %each
each:
  %i = phi i32 [ 0, %entry ], [ %following, %next ]
  %slot = getelementptr ptr, ptr %list, i32 %i
  %s = load ptr, ptr %slot
  %end = icmp eq ptr %s, null
  br i1 %end, label %done, label %next
next:
  %following = add i32 %i, 1
  br label %each
done:
  ret i32 %i
}

define internal tailcc i32 @"wasi.environ_sizes_get"(i32 %countAt, i32 %sizeAt) {
  %count = call i32 @environ_count()
  %list = load ptr, ptr @environ
  %r = call i32 @strings_sizes(ptr %list, i32 %count, i32 %countAt, i32 %sizeAt)
  ret i32 %r
}

; CLOCK_MONOTONIC (1), as nanoseconds: WASI and Linux count the clocks alike
define internal tailcc i32 @"wasi.clock_time_get"(i32 %clock, i64 %precision, i32 %result) {
  %time = alloca [2 x i64]
  %failed = call i32 @clock_gettime(i32 %clock, ptr %time)
  %seconds = load i64, ptr %time
  %at = getelementptr i64, ptr %time, i32 1
  %part = load i64, ptr %at
  %billions = mul i64 %seconds, 1000000000
  %nanoseconds = add i64 %billions, %part
  %out = call ptr @mem_at(i32 %result)
  store i64 %nanoseconds, ptr %out, align 1
  ret i32 %failed
}

; the one subscription a program makes is a sleep: its nanoseconds are at byte 24, the event it gets back is all zero
define internal tailcc i32 @"wasi.poll_oneoff"(i32 %subscriptions, i32 %events, i32 %count, i32 %written) {
entry:
  %time = alloca [2 x i64]
  %at = add i32 %subscriptions, 24
  %p = call ptr @mem_at(i32 %at)
  %wanted = load i64, ptr %p, align 1
  %seconds = udiv i64 %wanted, 1000000000
  store i64 %seconds, ptr %time
  %rest = urem i64 %wanted, 1000000000
  %part = getelementptr i64, ptr %time, i32 1
  store i64 %rest, ptr %part
  br label %sleep
sleep:
  ; an interrupted sleep leaves what is left of it
  %interrupted = call i32 @nanosleep(ptr %time, ptr %time)
  %again = icmp ne i32 %interrupted, 0
  br i1 %again, label %sleep, label %woken
woken:
  %event = call ptr @mem_at(i32 %events)
  call void @llvm.memset.p0.i64(ptr %event, i8 0, i64 32, i1 false)
  %n = call ptr @mem_at(i32 %written)
  store i32 1, ptr %n, align 1
  ret i32 0
}

define internal tailcc i32 @"wasi.environ_get"(i32 %pointers, i32 %buffer) {
  %count = call i32 @environ_count()
  %list = load ptr, ptr @environ
  %r = call i32 @strings_get(ptr %list, i32 %count, i32 %pointers, i32 %buffer)
  ret i32 %r
}

; one read into the first buffer that has room: WASI allows fewer bytes than asked for
define internal tailcc i32 @"wasi.fd_read"(i32 %fd, i32 %iovs, i32 %count, i32 %read) {
entry:
  br label %each
each:
  %i = phi i32 [ 0, %entry ], [ %following, %next ]
  %more = icmp slt i32 %i, %count
  br i1 %more, label %look, label %none
look:
  %at = shl i32 %i, 3
  %entryAt = add i32 %iovs, %at
  %p = call ptr @mem_at(i32 %entryAt)
  %start = load i32, ptr %p, align 1
  %lengthAt = getelementptr i8, ptr %p, i64 4
  %length = load i32, ptr %lengthAt, align 1
  %empty = icmp eq i32 %length, 0
  br i1 %empty, label %next, label %fill
next:
  %following = add i32 %i, 1
  br label %each
fill:
  %data = call ptr @mem_at(i32 %start)
  %n = zext i32 %length to i64
  %r = call i64 @read(i32 %fd, ptr %data, i64 %n)
  %bad = icmp slt i64 %r, 0
  br i1 %bad, label %failed, label %got
failed:
  ret i32 29
got:
  %short = trunc i64 %r to i32
  br label %done
none:
  br label %done
done:
  %total = phi i32 [ %short, %got ], [ 0, %none ]
  %out = call ptr @mem_at(i32 %read)
  store i32 %total, ptr %out, align 1
  ret i32 0
}

define i32 @main(i32 %argc, ptr %argv) {
  store i32 %argc, ptr @argc
  store ptr %argv, ptr @argv
  call void @mem_init()
  call void @fs_init_globals()
  call tailcc void @"f._start"()
  call void @fs_drop_globals()
  call void @cyc_finish()
  call void @rc_report()
  ret i32 0
}
