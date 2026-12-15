# Routing records

[Two runs per implementation](routing_repeats.csv) cover 251 implementations
per target. Semicolon-separated export names share an implementation.
Use `target`, `exports` and `repeat` to identify a row.

[Placement alternatives](routing_alternatives.csv) records the settings
tested for four implementations. `selected=yes` identifies the row used in
the summaries and repeat checks. `REVIEW` indicates negative setup slack.

`internal` constrains register paths. `interface` adds zero input and output
delays. The standalone ZigZag modules use only local connections.
See [C3.E2](../) for the preview and implementation commands.
