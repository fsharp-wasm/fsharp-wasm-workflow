namespace Workflow.Editor

open Workflow

/// A flow as text for the browser's storage, a download and the clipboard: the file format of the library (`FlowFile`), which the server reads too.
module Persist =

    let format : string = FlowFile.format
    let toJson (items: Item list) : string = FlowFile.toJson items
    let ofJson (text: string) : Item list option = FlowFile.ofJson text
