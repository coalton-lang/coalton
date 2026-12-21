# Coalton collection matrix

Start with `Seq` for an immutable sequence, `Vector` for a growable buffer,
`HashMap` for an immutable dictionary, or `HashTable` for a mutable one.
Choose `OrdMap` instead when you need sorted keys or neighboring entries.

[Choosing a collection](#choosing-a-collection) /
[Generic operations](#generic-operations) /
[Sequences](#sequences) / [Maps and sets](#maps-and-sets) /
[Iteration and conversion](#iteration-and-conversion)

## Choosing a collection

The type names link to the [standard library](../library) implementations.
A positional lookup uses a valid zero-based index $i$. A dash means there
is no corresponding direct operation or instance.

**Reading the costs.** $O(f)$ bounds growth from above. $\Theta(f)$ bounds
it from both above and below. Both ignore constant factors as inputs grow.
Costs are worst-case times unless otherwise stated. Assume constant-time
array access, arithmetic, callbacks, element comparisons and hashing, and
linear time to copy a block of elements.

| Type | Representation | Good for | Size | Lookup by position or key |
|---|---|---|---|---|
| [`Seq`](../library/seq.ct) | Persistent relaxed radix balanced tree with $n$ elements and height $h = \Theta(\log n)$ | Keeping old versions while editing or concatenating | `size` $O(1)$ | `get xs i` $\Theta(h)$ |
| [`List`](../library/list.ct) | Immutable singly linked list of $n$ elements | Pattern matching, prepending and sharing tails | `length` $\Theta(n)$ | `index i xs` $\Theta(i+1)$ |
| [`Vector`](../library/vector.ct) | Mutable, adjustable vector with $C$ slots and a fill pointer marking $n$ live elements | Building a buffer, a stack or an indexed work area | `length` $O(1)$ | `index i v` $O(1)$ |
| [`Queue`](../library/queue.ct) | Mutable linked FIFO of $n$ elements with both ends and length cached | Processing a worklist in arrival order | `length` $O(1)$ | `index i q` $\Theta(i+1)$ |
| [`Slice`](../library/slice.ct) | Live view of a bounded vector range with $n$ currently visible elements | Processing overlapping windows without copying elements | `length` $O(1)$ | `index i s` $O(1)$ |
| [`LispArray`](../library/lisparray.ct) | Mutable simple array of fixed length $n$, possibly specialized | Numeric storage and Common Lisp interop | `length` $O(1)$ | `aref a i` $O(1)$ |
| [`String`](../library/string.ct) | Host string of $n$ characters; no character setter in `coalton/string` | Text and character processing | `length` $O(1)$ | `ref s i` $O(1)$ |
| [`OrdTree`](../library/ordtree.ct) | Persistent balanced 1-2 brother tree of $n$ elements | A set of distinct, ordered elements | `count` $O(1)$ | `lookup tree x` $O(\log n)$ |
| [`OrdMap`](../library/ordmap.ct) | Persistent `OrdTree` of $n$ entries ordered by key | Sorted reports, minimum/maximum keys, neighbors | `count` $O(1)$ | `lookup map key` $O(\log n)$ |
| [`HashMap`](../library/hashmap.ct) | Persistent hash array mapped trie (HAMT) of $n$ entries | Sharing versions of a dictionary without sorting keys | `count` $O(1)$ | `lookup map key` $O(d+b)$ for a path of $d$ nodes and a collision chain of $b$ entries |
| [`HashTable`](../library/hashtable.ct) | Mutable hash table with $n$ live entries and capacity $C$ | Updating counters, caches and indexes in place | `count` $O(1)$ | `get table key` expected $O(1)$ |
| [`Iterator`](../library/iterator.ct) | Single-pass cursor over $n$ items or an infinite stream | Streaming, early exit and lazy transformations | `size-hint` is not a count | `next!` advances the source |

- `Seq` counts [height](../library/seq.ct#L620-L624) in levels. Even an empty
  sequence has one leaf and height $1$. Leaves hold up to 32 elements and
  internal nodes up to 32 children. Nodes need not be full, so $n$ alone
  does not determine $h$. A successful lookup visits one node per level;
  there is no separate tail.
- `List` and `Queue` follow $i$ links from the head, then read one element.
  An out-of-range index costs a full traversal of the list, but the queue
  rejects it in constant time using its cached length.
- A `HashMap` lookup follows at most [12 child links](../library/hashmap.ct#L137-L148).
  If there is no collision chain, $b=0$. If all $n$ keys collide, a lookup
  can examine all $n$ entries. Either way, `count` reads the
  [entry count at the root](../library/hashmap.ct#L53-L72).
- `OrdTree` and `OrdMap` share [cached subtree counts](../library/ordtree.ct#L80-L99).
  `HashTable` uses [SBCL's native table](../src/hashtable-shim/impl-sbcl.lisp)
  or a [portable table](../src/hashtable-shim/hash-table.lisp#L135-L206) that
  counts live entries separately from occupied slots and reuses deleted slots.
  Expected table costs assume independent, uniformly distributed hashes
  and a bounded load factor. The portable table rebuilds when live and
  deleted slots together reach 70% of capacity.

Persistent updates leave the original collection available and may share
unchanged structure. Copying a container does not recursively copy its elements.

## Generic operations

The two builder columns cover both itemized syntax and comprehensions.
`IntoIterator` supplies `into-iter` and `FromIterator` supplies `collect!`.
[`Foldable` and `Functor`](../library/classes.ct#L261-L368) supply `fold`/`foldr`
and `map`, respectively. The last column shows how `Semigroup` combines
values with `<>` and whether `Monoid` supplies an identity, `mempty`.

| Type | `[]` | `[=>]` | `into-iter` | `collect!` | `fold` | `map` | `RandomAccess` | `<>` / `mempty` |
|---|---|---|---|---|---|---|---|---|
| `Seq` | yes | pairs | yes | yes | yes | elements | - | concatenate / yes |
| `List` | yes | pairs | yes | yes | yes | elements | - | concatenate / yes |
| `Vector` | yes | - | yes | yes | yes | elements | yes | concatenate / yes |
| `Queue` | yes | - | yes | yes | yes | elements | - | concatenate / no |
| `Slice` | - | - | yes | yes | yes | - | - | - |
| `LispArray` | `RuntimeRepr` | - | yes | `RuntimeRepr` | yes | - | `RuntimeRepr` | - |
| `String` | - | - | `Char` | `Char` | - | - | - | concatenate / yes |
| `OrdTree` | - | - | ascending | `Ord` | yes | - | - | - |
| `OrdMap` | - | `Ord` | entries | `Ord` | - | values | - | left-biased union / yes |
| `HashMap` | - | `Hash` | entries | `Hash` | - | values | - | left-biased union / yes |
| `HashTable` | - | `Hash` | entries | `Hash` | - | - | - | - |
| `Iterator` | - | - | self | - | `fold!` only | lazy | - | - |

- [`[a b ...]`](manual/site/operators/collection-builder.md) defaults to `Seq`.
  [`[k => v ...]`](manual/site/operators/association-builder.md) defaults to a
  `Seq` of pairs, **not** a map. `List` and `Seq` preserve every pair in source
  order. See [duplicate keys](#duplicate-keys) for map construction.
- `Ord` and `Hash` in the table constrain the key, or the element for `OrdTree`.
  Building a `LispArray` or using its `RandomAccess` instance requires
  `RuntimeRepr` for the element type. Iterating an existing array does not.
  A `Slice` can be a comprehension's `:in` source but not its output.
- Among these types, only `List` has `Traversable`. `ordtree:transform-elements`
  is **not** unrestricted `map`: it must preserve strict ordering. Map iteration
  yields key-value pairs, whereas `map` on `OrdMap` and `HashMap` changes
  only values.
- A complete `fold` or eager `map` over $n$ elements calls its function $n$ times.
  Mapping an `Iterator` constructs a lazy adapter in $O(1)$.
- All the stored collections have `Eq` given appropriate element, key and
  value instances. `List`, `Seq` and `String` support lexicographic `Ord`.
  `List`, `String`, `OrdTree`, `OrdMap`, `HashMap` and `HashTable` can
  themselves be hashed. Do not mutate a key in a way that changes its hash,
  equality or ordering while it is stored.

## Sequences

Names in a type's row come from its package, e.g. `index` in the `Vector` row
means `coalton/vector:index`. Short prefixes such as `vector:` stand for the
corresponding `coalton/` package. Call fragments show the actual argument order.
`Optional` results represent absence with `None`. A direct or unchecked
operation requires a valid index or a nonempty input as appropriate.

### Construction and storage

| Type | Create | Test empty | Storage behavior |
|---|---|---|---|
| `Seq` | `new`, `singleton x`, `make`, `[]` | `empty?` | Building a tree bottom-up from $n$ elements takes $O(n)$. |
| `List` | `Nil`, `singleton x`, `repeat n x`, `range start end`, `[]` | `null?` or negate `cons?` | For integer endpoints without overflow, `range` includes both ends, ascending or descending. `repeat` and `range` take $\Theta(n)$ for $n$ results. |
| `Vector` | `new`, `singleton x`, `with-capacity c`, `with-initial-element n x`, `make`, `[]` | `empty?` | Reserving $C$ slots leaves length zero; initializing sets length to $n$. `copy` preserves capacity and costs $O(C)$. |
| `Queue` | `new`, `[]` | `empty?` | `copy` allocates $n$ list cells. `clear!` drops the list in $O(1)$. |
| `Slice` | `new start len v` | Compare `length` to zero | A view takes $O(1)$. The range must fit; an empty range may start at the end. |
| `LispArray` | `make n x`, `make-uninitialized n`, `[]` | Compare `length` to zero | `make` fills $n$ slots; write every uninitialized slot before reading it. `copy` takes $O(n)$. |
| `String` | String literal, `into` or `iter:collect!` from characters | Compare `length` to zero | Converting a list or vector of $n$ characters takes $O(n)$. |

Empty tests and `singleton?` (on `List`, `Seq` and `Vector`) take $O(1)$.
`vector:set-capacity!` can truncate; `vector:clear!` requests zero capacity.
`vector:extend!` and `queue:extend!` append from any `IntoIterator` source.
Extending either with itself appends the original elements once. For a vector
of length $n$, if a hint of $m$ more elements exceeds the spare capacity,
`vector:extend!` requests capacity $\max(n+m,2n)$ subject to host array limits.

`vector:push!` uses the host Lisp's `vector-push-extend`. Bounds for repeated
pushes assume geometric growth: over $n$ pushes from empty, resizing copies
$O(n)$ elements in total. The amortized cost is $O(1)$ per push, not a bound
on the cost of an individual push.

A [slice](../library/slice.ct#L34-L83) shares writes with its backing vector.
Its original range is fixed, but its visible length is not. For example,
`(slice:new 1 2 v)` on a vector containing `[10 20 30]` shows `[20 30]`.
After `(vector:pop! v)` it shows `[20]`; after `(vector:push! 40 v)` it
shows `[20 40]`. Nested slices follow the same rule. Check `slice:length`
before using `slice:index-unsafe`. For Lisp interop, convert a slice to a
`Vector` to get a copy of its visible elements; a slice is not a Lisp array.

### Reading and replacing elements

In a sequence of $n$ elements, a valid index $i$ satisfies $0 \le i < n$.
For `Seq`, the cost of following a tree path depends on the tree's height $h$.

| Type | Checked read | Direct read | Replace an existing element | First / last |
|---|---|---|---|---|
| `Seq` | `get xs i` | - | `put xs i x`, `modify xs i f` return `Optional (Seq :a)`, $O(h)$ | `head`, `last` return `Optional`, $O(h)$ |
| `List` | `index i xs` | `nth i xs` errors on a miss | - | `head` $O(1)$, `last` $O(n)$, both `Optional`; `car` is partial |
| `Vector` | `index i v` | `index-unsafe i v` | `set! i x v` in place, $O(1)$ | `head`, `last`, `head-unsafe`, `last-unsafe`, $O(1)$ |
| `Queue` | `index i q` | `index-unsafe i q` | - | `peek`, `peek-unsafe` at the front, $O(1)$ |
| `Slice` | `index i s` | `index-unsafe i s` | `set! i x s` writes through to the backing store, $O(1)$ | Use `index` |
| `LispArray` | `randomaccess:aref a i` | `aref a i` | `set! a i x` in place, $O(1)$ | Use `aref` |
| `String` | `ref s i` | `ref-unchecked s i` | - | Use `ref` |

[`coalton/randomaccess`](../library/randomaccess.ct) provides checked `aref`,
`set!` and `rotate!` on `Vector` and `LispArray`, with the store **first**.
The checked mutations return `Optional Unit`; the package-specific setters
above return `Void`. `unsafe-aref`, `unsafe-set!` and `unsafe-rotate!` skip
the bounds and `readable?`/`writable?` checks. `make-uninitialized` reserves
capacity on a `Vector` but establishes length on a `LispArray`.

### Adding and removing elements

| Type | Add | Remove | Time and result |
|---|---|---|---|
| `List` | `Cons x xs` at front | `tail xs` or `cdr xs` | $O(1)$, shared suffix. `tail` returns `None` on empty; `cdr` returns `Nil`. |
| [`Cell (List :a)`](../library/cell.ct#L107-L123) | `cell:push! c x` at front | `cell:pop! c` at front | $O(1)$; updates the cell, returning the new list or the optional removed element, respectively. |
| `Seq` | `push xs x` at back | `pop xs` at back | $O(h)$; new sequence or optional pair of element and remaining sequence. |
| `Seq` | `push-front xs x` | `pop-front xs` | Same results as at the back; uses indexed insertion/removal. |
| `Seq` | `insert xs i x` | `remove xs i` | Path edit and local rebalancing; both return `Optional (Seq :a)`. Only insertion accepts the index equal to `size`. |
| `Vector` | `push! x v` at back | `pop! v` at back | Push returns the inserted index, $O(1)$ with spare capacity, $O(n)$ if it copies $n$ elements. Pop returns an optional element, $O(1)$. |
| `Vector` | - | `swap-remove! i v` | $O(1)$; returns the optional removed element. Moves the last element into the hole, losing order. |
| `Queue` | `push! x q` at back | `pop! q` at front | $O(1)$; push returns `Void`, pop an optional element. |

`list:insert` and `insertBy` insert **in sorted order**, not at an index,
and take $O(n)$. `list:remove` and `remove-if` remove the **first** match
and rebuild the list in $O(n)$. `Vector` and `Queue` have `pop-unsafe!`;
`Vector` also has `swap-remove-unsafe!`. Both kinds of vector removal
release the vacated slot. Neither `Slice` nor `LispArray` has a resize operation.

### Ranges, concatenation and bulk work

The first input has $n$ elements and the second, if any, has $m$. For `Seq`,
use the tree height $h$ or, for concatenation, the taller tree's height.
The boundary $i$ specifies a prefix length or split position. A selected
range contains $k$ elements.

| Operation | `List` | `Seq` | `Vector` | `String` |
|---|---|---|---|---|
| Concatenate | `append` copies $n$ list cells | `conc` follows one boundary path, then rebalances | `append` copies $n+m$ elements | `concat` copies $n+m$ characters |
| Prefix / suffix | `take i xs`, `drop i xs` follow $\min(i,n)$ input links | `take xs i`, `drop xs i`, `take-last`, `drop-last` | `subseq v start end` copies $k$ elements | `substring s start end` copies $k$ characters |
| Split at a boundary | `split-at i xs` copies the first $\min(i,n)$ elements, tuple | `split-at xs i`, two values | - | `split-at i s` copies $n$ characters, tuple |
| Extract / delete a range | Compose `drop` and `take` | `subseq`, `resect` return sequences | `subseq` copies; `resect!` shifts the suffix and sets capacity to $n-k$ | `substring` copies |
| Reverse | `reverse` $O(n)$ | `reverse` $O(n)$ | `reverse` fresh, `reverse!` destructive, $O(n)$ | `reverse` $O(n)$ |
| Keep matching elements | `filter` $O(n)$ | `filter` $O(n)$ | Comprehension | Collect filtered characters |
| Find a position | `elemIndex`, `findIndex` $O(n)$ | Iterator search | `find-elem` $O(n)$ | `substring-index` uses host `search` |
| Sort | `sort`, `sortBy` on a copy | - | `sort!`, `sort-by!` in place | - |
| Zip | `zip`, `zipWith` produce $\min(n,m)$ results | Iterator zip | Iterator zip | Iterator zip |

- `split-at` preserves every element: the right part starts at the boundary.
  [`list:split-around`](../library/list.ct#L223-L240) separates the middle
  element. `string:split` instead discards a delimiter. Ranges include the
  start and exclude the end. `subseq` and `resect` (or `resect!`) on `Seq`
  and `Vector` normalize reversed endpoints and clip to length.
- [`list:append`](../library/list.ct#L332-L359) copies the left spine and shares the right list.
  `drop` shares its suffix; `take` copies its prefix. Repeatedly appending
  singletons is quadratic. `concat` and `concatMap` take time proportional
  to the outer length plus total output.
- [`Seq` edits](../library/seq.ct#L884-L999) follow a path of $h$ levels and
  redistribute neighboring branches when needed. [`conc`](../library/seq.ct#L372-L408)
  descends one boundary path through the taller tree and rebalances on
  return. [Range operations](../library/seq.ct#L235-L347) can join at each
  level. The paths alone account for $O(h^2)$ node visits, not counting
  [repairs to underfull branches](../library/seq.ct#L1306-L1377).
  `fold-range f init xs start end` visits $k$ elements in $O(h+k)$ time
  without constructing a sequence. It visits none if `start` is at or past
  `end`. `map-with` lets a caller schedule disjoint chunks.
- Both sorts delegate to Common Lisp `sort`, which guarantees neither
  stability nor a particular time bound. `list:sortBy` expects an
  `Ordering`; `vector:sort-by!` expects a Boolean less-than predicate.

### Specialized list and string operations

| Task | Operations | Semantics and cost |
|---|---|---|
| List prefix and suffix | `init`, `nth-cdr i xs` | Given $n$ elements, `init` copies all but the last in $O(n)$. `nth-cdr` follows $\min(i,n)$ links and shares the rest. |
| List search | `member`, `any`, `all`, `find`, `countBy` | At most $n$ tests. All except `countBy` stop as soon as the answer is known. |
| List reductions | `sum`, `product`, `minimum`, `maximum`, `optimumBy` | One pass over $n$ elements. Extrema and `optimumBy` return `None` on an empty list. |
| List grouping | `partition`, `equivalence-classes`, `equivalence-classes-by` | `partition` tests each element once and reverses each group's encounter order. Finding equivalence classes takes at most $n(n-1)/2$ comparisons, attained when each element forms its own class. |
| Combine lists | `zipWith3`, `zipWith4`, `zipWith5`, `transpose` | Zip stops at the shortest input. Transposing a rectangular list of lists is linear in the number of cells plus rows. |
| Add separators | `intersperse`, `intercalate` | Insert an element or concatenate with a separator list. Linear in input plus output size. |
| Enumerate lists | `insertions`, `perms`, `combs`, `combsOf k xs` | For $n$ input positions, the first three produce $n+1$, $n!$ and $2^n$ lists, respectively. `combsOf` chooses $k$ positions, producing $\binom{n}{k}$ lists. Equal values can give repeated results. |
| Search text | `substring?`, `substring-index`, `strip-prefix`, `strip-suffix` | Substring search delegates to the host. Stripping a matching end returns `Some` of a copied remainder, otherwise `None`. |
| Transform text | `chars`, `upcase`, `downcase` | `chars` creates an iterator in $O(1)$; converting the case of $n$ characters takes $O(n)$. |

## Maps and sets

`OrdTree` searches by element. The three dictionaries search by key.
All four checked lookups return `Optional`; absence is not an error.
Persistent operations below return a collection unless otherwise noted.

| Operation | `OrdTree` | `OrdMap` | `HashMap` | `HashTable` |
|---|---|---|---|---|
| Empty | `empty` | `empty` | `empty` | `new`, `with-capacity` |
| Test empty | `empty?` | `empty?` | `empty?` | Compare `count` to zero |
| Number of entries | `count` | `count` | `count` | `count` |
| Lookup | `lookup t x` | `lookup m key` | `lookup m key` | `get t key` |
| Insert or replace | `insert t x` | `insert m key v` | `insert m key v` | `set! t key v` |
| Keep existing | `adjoin` | `adjoin` | `adjoin` | Check `get` before `set!` |
| Replace only if present | `replace` | `replace` | `replace` | Check `get` before `set!` |
| Delete | `remove t x` | `remove m key` | `remove m key` | `remove! t key` |
| Read and update | `update` | `update` | `update`, `modify`, `modify-get` | Separate `get` and mutation |
| Extremes | `min-element`, `max-element` | `min-key-entry`, `max-key-entry` | - | - |
| Predecessor, match, successor | `lookup-neighbors` | `lookup-neighbors` | - | - |
| Iterate | `increasing-order`, `decreasing-order` | `entries`, `keys`, `values-iter` by ascending key | Same names, unspecified order | Same names, unspecified order |

On an ordered tree of $n$ entries, single-element operations, including
neighbors and extrema, take $O(\log n)$. A `HashMap` lookup or edit takes
$O(d+b)$ for a path of $d$ trie nodes and a collision chain of $b$ entries.

`HashTable` lookups and deletions take expected $O(1)$ time. Insertion takes
expected amortized $O(1)$ time. A single insertion can trigger a rebuild
that reinserts every live entry. In the portable table, a single probe
sequence can visit up to $C$ slots, including deleted ones.
`set!`, `remove!` and `extend!` on a table return `Void`.

All four `count` functions return `Integer`. A redundant `hashmap:adjoin`
or a `hashmap:replace` on a missing key reuses the original map. `HashMap`
equality and hashing do not depend on entry order. Reading `keys`,
`values-iter` or `entries` needs no `Hash` constraint.

`update` passes the old optional value (element for `OrdTree`) to a function
returning a replacement and an auxiliary result. `None` deletes; `Some`
inserts or replaces. The operation returns the new collection and auxiliary
result as **two values**. A replacement in an `OrdTree` must keep its position
between its neighbors. `hashmap:modify` changes only an existing value;
`hashmap:modify-get` also returns the optional **new** value.

### Duplicate keys

| Destination | `[k => v ...]` and comprehensions | `iter:collect!` from entries |
|---|---|---|
| `List` or `Seq` of pairs | Keep all pairs in order | Keep all pairs in order |
| `OrdMap` | First wins (`adjoin`) | Last wins (`insert`), also for `ordmap:collect` and `ordmap:collect!` |
| `HashMap` | First wins (`adjoin`) | Last wins (`insert`) |
| `HashTable` | First wins (check before `set!`) | Last wins (`set!`), also for `extend!` |

For example, `["x" => 1 "x" => 2]` as an `OrdMap` maps `"x"` to `1`.
Collecting the same two pairs from a list into an `OrdMap` maps it to `2`.
`list:lookup key pairs` returns the first match after at most $n$ key
comparisons for $n$ pairs.
The separate `hashtable:make` macro disallows duplicate keys.

### Combining collections

Let the left input have $n$ entries and the right input $m$. On trees and
maps, `union` and `intersection` keep the left representative on a match.
Maps compare **keys**, not whole pairs. The bounds below omit constant setup
time. The `HashMap` column assumes collision chains stay bounded in length.

| Operation | `OrdTree` / `OrdMap` | `HashMap` | `List` |
|---|---|---|---|
| `union` | $O(m\log(n+m+2))$ | $O(m)$ | $O((n+m)^2)$; deduplicates |
| `intersection` | $O(n\log(m+2))$ | $O(n)$ | $O((n+m)^2)$; distinct results, no order guarantee |
| `difference` | $O(m\log(n+2))$ | $O(m)$ | $O(m(n+1))$; removes one occurrence per right item |
| `xor` | $O((n+m)\log(n+m+2))$ | $O(n+m)$ | - |

The [tree](../library/ordtree.ct#L551-L588) and [trie](../library/hashmap.ct#L766-L806)
implementations use repeated lookups and edits. `union` and `difference`
scan the right input. `intersection` looks up each left entry in the right
input and inserts matches into a result of at most $m$ entries. `xor` scans
both inputs. `HashTable` has no corresponding set algebra.

For $n$ input elements, `list:remove-duplicates` uses `Eq` and keeps **last**
occurrences in $O(n^2)$ time. The lazy `iter:remove-duplicates!` uses `Hash`
and keeps **first** occurrences. Consuming it adds expected $O(n)$ time and
stores one entry per distinct element.

## Iteration and conversion

`iter` denotes [`coalton/iterator`](../library/iterator.ct). Setup is the cost
of `into-iter` before the first `next!`. A full scan visits $n$ items and
includes setup. Collection costs are **totals** for building from $n$ items,
excluding the cost of producing them. They assume no size hint or a hint
at most $n$. A larger hint can cause a collector to reserve extra space.

| Type | Setup | Full scan | `iter:collect!` into this type |
|---|---|---|---|
| `List` | $\Theta(n)$ to get length | $\Theta(n)$ | $\Theta(n)$ |
| `Seq` | $O(1)$; first leaf on demand | $\Theta(n)$ | $\Theta(n)$ via a vector and a bottom-up tree build |
| `Vector`, `Slice`, `String` | $O(1)$ | $\Theta(n)$ | $\Theta(n)$ |
| `Queue` | $O(1)$ | $\Theta(n)$ | $\Theta(n)$ |
| `LispArray` | $O(1)$ | $\Theta(n)$ | $\Theta(n)$ into a fresh, exact-length array |
| `OrdTree`, `OrdMap` | $O(1)$; first descent on demand | $\Theta(n)$ | $O(n\log(n+1))$ |
| `HashMap` | $O(1)$ | $\Theta(n)$ | $\Theta(n)$ with bounded chains; $\Theta(n^2)$ for $n$ distinct keys with the same hash |
| `HashTable` | $O(1)$ (portable) | $\Theta(C)$ for $C$ slots (portable) | Expected $O(n)$ |

SBCL uses its native hash table iterator. The
[portable iterator](../src/hashtable-shim/hash-table.lisp#L295-L312) scans
the allocated capacity $C$, which can be much larger than the live count $n$.

**What an iterator sees depends on the source.** A [queue iterator](../library/queue.ct#L264-L271)
walks the items present when it was created, even if the queue is later
popped or extended. It does not remove them. Use `queue:items!` to drain
the queue instead. Appending queues of $n$ and $m$ elements with
`queue:append` copies both inputs in $O(n+m)$.
`Vector`, `Slice` and `LispArray` iterators read each slot on demand, so
they see writes to positions they have not yet visited. They do not follow
growth past the initial range. If a vector shrinks past the next position,
the iterator stops.

Strings, ordered trees and persistent maps supply their size as an initial
hint. When both inputs have hints, `zip!` and `zip-with!` use the smaller
one. To traverse characters in an inclusive range, use `char:range`. To
visit each pair in a table, use `(iter:for-each! f (hashtable:entries table))`,
where `f` takes one key-value tuple and returns `Void`.

| Task | Operations | Semantics and cost |
|---|---|---|
| Create a cursor | `new`, `with-size`, `empty`, `once`, `repeat`, `repeat-for`, `recursive-iter` | Constant setup. `repeat` has no end; `repeat-for x n` yields $n$ items. |
| Generate numbers | `range-increasing`, `range-decreasing`, `up-to`, `up-through`, `down-from`, `count-forever` | Constant setup. `up-to` excludes its bound; `up-through` includes it. `down-from` starts one below its bound. |
| Limit or transform a stream | `take!`, `map`, `filter!`, `filter-map!`, `map-while!`, `unwrapped!` | Work follows inputs examined, not outputs retained. `map-while!` stops at the first `None`. |
| Pair elements | `enumerate!`, `pair-with!` | One index or computed value per item. `enumerate!` starts at zero. |
| Combine streams | `zip!`, `zip-with!`, `chain!`, `interleave!`, `flatten!`, `flat-map!` | Zip stops at the shorter input but can pull one extra item from the longer. Chain and interleave keep both inputs' items. |
| Search | `find!`, `find-map!`, `index-of!`, `any!`, `every!`, `and!`, `or!` | Stop when decided; at most one pass. `index-of!` counts from zero. |
| Compare or hash | `elementwise-match!`, `elementwise==!`, `elementwise-hash!` | Comparison stops at a mismatch or exhaustion; hashing consumes all items in order. |
| Select an optimum | `optimize!`, `optimize-by!`, `maximize-by!`, `minimize-by!` | One pass; returns an optional original element, not its score. |
| Combine monoids | `mconcat!`, `mconcatmap!` | A left fold. Total cost depends on `<>`; repeated list concatenation can be quadratic. |
| Consume | `fold!`, `for-each!`, `count!`, `last!`, `sum!`, `min!`, `max!` | One full pass; bound an infinite input first. `size-hint` is advisory, not a remaining count. |
| Get a view | `slice:new start len v`, `iter-sliding`, `iter-chunked`, `iter-chunked-exact` | Constant work per view. Sliding windows and chunks require a positive size. Exact chunks omit a short final chunk. |
| Convert a vector and slice | `into` | Vector to slice aliases storage in $O(1)$, even for an empty vector. Converting a slice covering $k$ of a vector's $n$ elements copies just those $k$ in $O(k)$. |
| Convert to `Seq` | `into` from a `Foldable` | Fold into a vector, then build the tree; linear for the listed `Foldable` instances. `Seq` to `Seq` is identity. |
| Convert to or from `List` | `into` with `Vector`, `LispArray`, `Seq`, or `String` for characters | $O(n)$; creating a `LispArray` needs `RuntimeRepr`. |

An `Iterator` is its own `into-iter`; copying the binding does not rewind it.
`Optional` and `Result` can also yield zero or one item. Collecting into
`Optional` or `Result` around another collection stops on `None` or the first
`Err`. Iterating a `FileStream` advances the file.
