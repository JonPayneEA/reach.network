# reach.network 0.2.0

* The map, the schematic and the interactive diagram are drawn in the `reach.viz` style, which is
  now needed. Rivers are blue, flow and stage gauges orange, rain gauges light blue, headwaters
  green and outlets purple.
* `plot_spatial()` and `plot_schematic()` no longer stop with "subscript out of bounds" when a
  gauge has no model in `model_meta`. It is drawn without one.
* `plot_interactive()` no longer stops unless the outlet is the last node, nor when rain gauges are
  given.
* Rain gauges in the schematic have a gap between their boxes, and their heading clears them.
