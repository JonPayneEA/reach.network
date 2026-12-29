# reach.network 0.2.1

* Two gauges on one reach are both shown. They share the reach's upstream node, and all but the first
  vanished from the schematic. The node now names each of them.
* Model names appear on the schematic and in the interactive diagram's tooltips when gauges have
  names as well as IDs. They were looked up by name in a table kept by ID, so none was found.
* `hierarchical_layout()` lays out a network with two or more outlets. It stopped, or placed only the
  nodes above the first. Each outlet has a share of the width, by the number of branches above it.
* Branches are given room by the number of headwaters above them. Each node counted only the
  branches that join at it, so a large tributary had as little room as a single reach.
* A network that holds a loop stops with a message that says so.

# reach.network 0.2.0

* The map, the schematic and the interactive diagram are drawn in the `reach.viz` style, which is
  now needed. Rivers are blue, flow and stage gauges orange, rain gauges light blue, headwaters
  green and outlets purple.
* `plot_spatial()` and `plot_schematic()` no longer stop with "subscript out of bounds" when a
  gauge has no model in `model_meta`. It is drawn without one.
* `plot_interactive()` no longer stops unless the outlet is the last node, nor when rain gauges are
  given.
* Rain gauges in the schematic have a gap between their boxes, and their heading clears them.
