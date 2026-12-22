# v0.4.1

* Apply improvements from `BplusCore`
* Add `white_pixel` to basic-graphics service
* Fix OpenGL bugs and add workarounds for driver bugs (especially AMD)

# v0.4.0

* Add enum support to `@std140` and `@std430`
* Refactor the GUI drawing helpers
* Finally nail down that issue with shader compile/linker error logging, missing the last char or having an extra last char
* Tiny fixes that caused runtime problems

# v0.3.3

* Add debug-logging instrumentation to the GUI service:
just set `service_GUI().debug_log_render_commands = true`
* Fix weird design choices with `gui_spherical_vector()`

# v0.3.2

* Add `make_vertex_shader_blit()` to go with the `BasicGraphicsService`
* Add new overloads of `get_buffer_data()`
* Add Dear ImGUI drawing helpers to GUI module
* Add `unchanged` flag to scoped GUI helpers
* Add `gui_add_font_from_memory_ttf()` to GUI module
* Add more device info to `GL.Device`
* Fix bugs with Targets, Buffers, BasicGraphics service, and GUI service
* Update CImGui version to fix bugs with it

# v0.3.0 - v0.3.1

\[none, just syncing with BplusCore's updates]

# v0.2.1

* Fix numerous bugs within `GL`
* Cosmetic/debug-time improvements
* GUI helper functions:
  * Add more flexible parameters
  * Fix API bugs
* `service_Input_reset()` to reset the service to a blank slate

# v0.2.0

* Add GUI helpers:
  * `gui_tab_views()`
  * `gui_tab_item()`
* Add `convert_pixel()` to translate `ImageIO` data into B+ terms
* Fix bug when using `View` instead of `Texture` in CImGui/GuiService
* Allow getting the handle of a `View` with `get_ogl_handle(v)`
* **[Breaking]** Improve the getting and setting of Buffer data
* **[Breaking]** Completely rewrite `@std140` and `@std430`
  * They must be mutable to avoid Julia JIT dying on crazy immutable types like `NTuple{16400, UInt8}`
  * Now they are backed by a mutable byte array rather than an `NTuple` of bytes
    * Nested structs and static-arrays are views of the outermost struct's byte array

# v0.1.1

* Made OpenGL extension loading more flexible.
* Allowed for Intel integrated GPU support by making shader_int64 optional!

# v0.1.0

Initial version