; The native runtime of fsharp-zero: the heap, reference counting, the linear memory and the few calls of WASI
; preview 1 that compiled programs make.  What depends on the program's types (`fs_children`, `fs_size`,
; `fs_drop_globals`) is emitted with it.
;
; An object starts with a header of 8 bytes: its reference count and the number of its type.
; One thread: the counts are not atomic.

declare noalias ptr @malloc(i64)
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
  %size = call fastcc i64 @fs_size(ptr %p)
  call fastcc void @heap_free(ptr %p, i64 %size)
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
  br label %done
done:
  ret void
}

define internal tailcc void @"wasi.proc_exit"(i32 %code) {
  call void @fs_drop_globals()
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
  call void @rc_report()
  ret i32 0
}
