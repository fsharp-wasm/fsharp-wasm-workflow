namespace Workflow

/// What travels on an edge: the payload kinds of the stream waist, which the business, the media and the science nodes share.  A node that takes a `Tensor` does not take a `Document`: the
/// editor refuses the wire while it is drawn, and the check refuses it again when a graph is loaded or published.
type Payload =
    /// a strided view of numbers: a frame of telemetry, a grid, an image
    | Tensor
    /// an encoded frame or file: a PNG, a WebM packet
    | Frame
    /// a batch of records: JSON, the rows of an invoice, the answer of a query
    | Document
    /// a control signal: a schedule that fired, a person who approved
    | Signal

/// The contract of a payload: its kind and the fingerprint of its schema.  Schema 0 is "any" (untyped JSON, say): it fits every schema of its kind, and every schema fits it.
type PortType = { Payload: Payload; Schema: int }

/// Where an edge leaves a node: the normal way on, the way a failure goes, or the dead-letter way that keeps a faulty item out of the flow without dropping it.
type Routing =
    | Onward
    | Failed
    | Quarantined

type Port =
    { Name: string
      Label: string
      Type: PortType
      Route: Routing
      /// an input that must have an edge for the node to run
      Required: bool
      /// an input that takes several edges (a join); every other input takes one
      Many: bool }

module PortType =

    let any (p: Payload) : PortType = { Payload = p; Schema = 0 }
    let schema (p: Payload) (s: int) : PortType = { Payload = p; Schema = s }

    /// Whether what leaves `from` fits where it goes.
    let fits (from: PortType) (into: PortType) : bool =
        from.Payload = into.Payload && (from.Schema = into.Schema || from.Schema = 0 || into.Schema = 0)

    let payloadName (p: Payload) : string =
        match p with
        | Tensor -> "Tensor"
        | Frame -> "Frame"
        | Document -> "Document"
        | Signal -> "Signal"

    /// "Document", or "Document (schema 101)".
    let describe (t: PortType) : string =
        if t.Schema = 0 then payloadName t.Payload else payloadName t.Payload + " (schema " + string t.Schema + ")"

module Port =

    let input (name: string) (label: string) (t: PortType) : Port =
        { Name = name; Label = label; Type = t; Route = Onward; Required = true; Many = false }

    let output (name: string) (label: string) (t: PortType) : Port =
        { Name = name; Label = label; Type = t; Route = Onward; Required = false; Many = false }

    let optional (p: Port) : Port = { p with Required = false }
    let many (p: Port) : Port = { p with Many = true }
    let via (route: Routing) (p: Port) : Port = { p with Route = route }
