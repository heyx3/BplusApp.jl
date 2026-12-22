# Tests that a Program finds exactly the right uniforms when it also has Uniform Blocks,
#    and that texture uniforms accept bindless handles on every driver.
bp_gl_context(v2i(800, 500), "Test: Uniforms"; debug_mode=true) do context::Context
    check_gl_logs("Starting up")

    # Mix loose uniforms with blocks, using names that are likely to put them
    #    on both sides of the block's uniforms in the driver's ordering.
    program = Program("""
        layout(local_size_x = 1) in;

        layout(std140) uniform Block1 { vec4 b0; vec4 b1; };
        layout(std140) uniform Block2 { vec4 m0; };

        uniform vec4 aFirst;
        uniform vec4 zLast;
        uniform sampler2D aTex;
        uniform sampler2D zTexes[2];
        layout(rgba32f) uniform writeonly image2D zOutput;

        void main() {
            vec2 uv = vec2(0.5, 0.5);
            imageStore(zOutput, ivec2(gl_GlobalInvocationID.xy),
                       b0 + b1 + m0 + aFirst + zLast +
                         textureLod(aTex, uv, 0.0) +
                         textureLod(zTexes[0], uv, 0.0) +
                         textureLod(zTexes[1], uv, 0.0));
        }
    """, flexible_mode=false)
    check_gl_logs("Compiling the shader")

    expected_uniforms = Dict(
        "aFirst" => (v4f, 1),
        "zLast" => (v4f, 1),
        "aTex" => (GL.Ptr_View, 1),
        "zTexes" => (GL.Ptr_View, 2),
        "zOutput" => (GL.Ptr_View, 1)
    )
    @bp_check(Set(keys(program.uniforms)) == Set(keys(expected_uniforms)),
              "Expected uniforms ", collect(keys(expected_uniforms)),
              ", got ", collect(keys(program.uniforms)))
    for (name, (type, array_size)) in expected_uniforms
        data = program.uniforms[name]
        @bp_check((data.type, data.array_size) == (type, array_size),
                  "Wrong uniform data for '", name, "': ", data)
        @bp_check(data.handle != GL.Ptr_Uniform(),
                  "Uniform '", name, "' has no location")
    end
    @bp_check(Set(keys(program.uniform_blocks)) == Set([ "Block1", "Block2" ]),
              "Unexpected uniform blocks: ", collect(keys(program.uniform_blocks)))

    # Give each input a different power of two, so that any missing one can be identified.
    format = SimpleFormat(FormatTypes.float,
                          SimpleFormatComponents.RGBA,
                          SimpleFormatBitDepths.B32)
    make_input(f) = Texture(format, fill(v4f(f, f, f, f), 1, 1))
    inputs = make_input.((1, 2, 4))
    output = Texture(format, fill(zero(v4f), 1, 1))
    block1 = Buffer(false, [ v4f(8, 8, 8, 8), v4f(16, 16, 16, 16) ])
    block2 = Buffer(false, [ v4f(32, 32, 32, 32) ])
    check_gl_logs("Creating the resources")

    set_uniform(program, "aFirst", v4f(64, 64, 64, 64))
    set_uniform(program, "zLast", v4f(128, 128, 128, 128))
    set_uniform(program, "aTex", inputs[1])
    set_uniforms(program, "zTexes", [ inputs[2], inputs[3] ])
    output_view = get_view(output, SimpleViewParams())
    set_uniform(program, "zOutput", output_view)
    set_uniform_block(block1, 1)
    set_uniform_block(program, "Block1", 1)
    set_uniform_block(block2, 2)
    set_uniform_block(program, "Block2", 2)
    check_gl_logs("Setting the uniforms")

    foreach(view_activate, inputs)
    view_activate(output_view)
    dispatch_compute_groups(program, v3i(1, 1, 1))
    view_deactivate(output_view)
    foreach(view_deactivate, inputs)
    check_gl_logs("Running the shader")

    gl_catch_up_before(MemoryActions.texture_upload_or_download)
    result = fill(zero(v4f), 1, 1)
    get_tex_color(output, result)
    @bp_check(result[1] == v4f(255, 255, 255, 255),
              "Expected every component to be 255, got ", result[1],
              ". The missing bits tell you which inputs weren't received")

    foreach(close, (program, inputs..., output, block1, block2))
    check_gl_logs("Cleaning up")
end
