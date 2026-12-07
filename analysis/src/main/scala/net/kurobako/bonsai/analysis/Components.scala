package net.kurobako.bonsai.analysis

/** The components `References` feeds directly, and the `Recorder` for the rest. */
private[analysis] case class Components(
    symbols: Symbols,
    callSites: CallSites,
    reads: Reads,
    derivations: Derivations,
    dispatching: Dispatch,
    structure: StructureObserver,
    comparisons: Comparisons,
    library: Library,
    dictionaries: Dictionaries,
    affixes: AffixObserver,
    cases: CaseArguments,
    timing: TimeFields,
    recorder: Recorder
)
