namespace Workflow

/// A worker's right to act on a flow for a while.  The fence only grows: when a lease is taken over, the new one has a larger fence than any before, and everything that guards a side effect
/// refuses a smaller one.  That is what stops a worker that was slow, or cut off, from writing after another has taken over.
type Lease = { Worker: int; Fence: int64; Until: int64 }

/// The lease of a flow: the fence of the last one given, and who holds it until when.
type Leases = { Last: int64; Holder: (int * int64) option }

module Lease =

    let none : Leases = { Last = 0L; Holder = None }

    /// A worker asks for the lease at `now`, for `ttl`.  It gets it when nobody holds it or the holder's has run out (the fence grows then), or when it holds it itself (the same fence, a later end).
    /// A refusal says who holds it.
    let take (worker: int) (now: int64) (ttl: int64) (l: Leases) : Result<Lease * Leases, int> =
        match l.Holder with
        | Some(w, until) when until > now && w <> worker -> Error w
        | Some(w, until) when until > now -> Ok({ Worker = worker; Fence = l.Last; Until = now + ttl }, { l with Holder = Some(worker, now + ttl) })
        | _ -> Ok({ Worker = worker; Fence = l.Last + 1L; Until = now + ttl }, { Last = l.Last + 1L; Holder = Some(worker, now + ttl) })

    /// Whether a lease still holds at `now`.
    let valid (now: int64) (lease: Lease) : bool = lease.Until > now

/// What identifies one side effect: the flow, the step, the epoch it runs in, and the key of the item.  Not the item's lineage: a replay of the same item in the same epoch is the same effect.
type Key = { Flow: int; Step: int; Epoch: int64; Item: int64 }

type Applied = { Key: Key; Value: string; Fence: int64 }

/// A place that side effects land (a database, a ledger of the ERP, an object store), as the engine sees it: it remembers the highest fence it has seen and what it has applied.
type Sink = { Highest: int64; Applied: Applied list }

type Verdict =
    /// applied now
    | Done
    /// applied before, by this key: nothing happens again, and the first answer is given back
    | Already of string
    /// the lease is older than one the sink has seen: refused, nothing written
    | Stale of highest: int64

module Sink =

    let empty : Sink = { Highest = 0L; Applied = [] }

    /// Writes once.  The fence is asked first, so that a worker that lost its lease learns nothing from the answers to keys it has no right to; then the key.
    let write (lease: Lease) (key: Key) (value: string) (s: Sink) : Verdict * Sink =
        if lease.Fence < s.Highest then Stale s.Highest, s
        else
            match s.Applied |> List.tryFind (fun a -> a.Key = key) with
            | Some a -> Already a.Value, { s with Highest = lease.Fence }
            | None -> Done, { Highest = lease.Fence; Applied = s.Applied @ [ { Key = key; Value = value; Fence = lease.Fence } ] }

/// How often and how soon a step that failed for a reason that may pass is tried again: a delay that doubles, up to a cap, and a limit to the tries after which the item is refused.
module Retry =

    type Policy = { Attempts: int; BaseMs: int; CapMs: int }

    let standard : Policy = { Attempts = 3; BaseMs = 200; CapMs = 5000 }

    /// The wait after the `attempt`-th try (the first is 1) failed.
    let delay (p: Policy) (attempt: int) : int = min p.CapMs (p.BaseMs * (1 <<< (min 20 (max 0 (attempt - 1)))))
