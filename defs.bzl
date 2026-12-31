"""Bazel rules for running and testing Komodo Scheme cartridges."""

_ATTRS = {
    "entry": attr.label(allow_single_file = [".scm"], mandatory = True),
    "srcs": attr.label_list(allow_files = True, doc = "Libraries and assets needed at runtime."),
    "lib_paths": attr.string_list(doc = "Package-relative .sld search directories."),
    "width": attr.int(default = 800),
    "height": attr.int(default = 600),
    "cartridge_env": attr.string_dict(doc = "Environment variables for the cartridge."),
    "_komodo": attr.label(
        default = "@summa//komodo",
        executable = True,
        cfg = "target",
    ),
}

_TEST_ATTRS = _ATTRS | {
    "seed": attr.int(default = 1),
    "frames": attr.int(default = 1),
}

def _shell_quote(s):
    return "'" + s.replace("'", "'\"'\"'") + "'"

def _script(ctx, body, files = []):
    """Writes a launcher that defines run_cartridge, then executes body."""
    lib_paths = "".join([
        ' --lib-path "$ROOT/{}/{}"'.format(ctx.label.package, path)
        for path in ctx.attr.lib_paths
    ])
    out = ctx.actions.declare_file(ctx.label.name + ".sh")
    ctx.actions.write(
        output = out,
        is_executable = True,
        content = """#!/usr/bin/env bash
set -euo pipefail
ROOT="${{RUNFILES_DIR:-${{TEST_SRCDIR:-$0.runfiles}}}}/{workspace}"
export KOMODO_CARTRIDGE_DIR="$ROOT/{package}" # where a cartridge finds its data files
{env}run_cartridge() {{
  "$ROOT/{komodo}" run "$ROOT/{entry}" --width {width} --height {height}{lib_paths} "$@"
}}
{body}
""".format(
            workspace = ctx.workspace_name,
            package = ctx.label.package,
            komodo = ctx.executable._komodo.short_path,
            entry = ctx.file.entry.short_path,
            width = ctx.attr.width,
            height = ctx.attr.height,
            lib_paths = lib_paths,
            env = "".join(["export {}={}\n".format(k, _shell_quote(v)) for k, v in ctx.attr.cartridge_env.items()]),
            body = body,
        ),
    )
    runfiles = ctx.runfiles(files = [ctx.executable._komodo, ctx.file.entry] + ctx.files.srcs + files)
    return [DefaultInfo(
        executable = out,
        runfiles = runfiles.merge(ctx.attr._komodo[DefaultInfo].default_runfiles),
    )]

def _komodo_cartridge_impl(ctx):
    return _script(ctx, 'run_cartridge "$@"')

komodo_cartridge = rule(
    doc = "`bazel run` a cartridge; extra arguments go to komodo.",
    implementation = _komodo_cartridge_impl,
    executable = True,
    attrs = _ATTRS,
)

def _komodo_command_impl(ctx):
    return _script(ctx, """export KOMODO_ARGS="$(printf '%s\\n' "$@")"
run_cartridge --headless""")

komodo_command = rule(
    doc = "`bazel run` a headless command. Its arguments are in KOMODO_ARGS, one to a line.",
    implementation = _komodo_command_impl,
    executable = True,
    attrs = _ATTRS,
)

def _komodo_scheme_test_impl(ctx):
    return _script(ctx, """export HOME="$TEST_TMPDIR"
run_cartridge --headless --seed {} --frames {}""".format(ctx.attr.seed, ctx.attr.frames))

komodo_scheme_test = rule(
    doc = "Runs a cartridge headless; it fails by raising an error or exiting nonzero.",
    implementation = _komodo_scheme_test_impl,
    test = True,
    attrs = _TEST_ATTRS,
)

def _komodo_smoke_test_impl(ctx):
    replay = ctx.file.replay
    checks = "\n".join([
        'grep -qF -- {0} "$TEST_TMPDIR/1.dron" || {{ echo "Missing from DRON dump:" {0} >&2; cat "$TEST_TMPDIR/1.dron" >&2; exit 1; }}'.format(_shell_quote(needle))
        for needle in ctx.attr.expected_dron_substrings
    ])
    return _script(
        ctx,
        """for i in 1 2; do
  export HOME="$TEST_TMPDIR/home$i"
  mkdir -p "$HOME"
  run_cartridge --headless --seed {seed} --frames {frames}{replay}{evals} \\
    --capture "$TEST_TMPDIR/$i.png" --dump-dron > "$TEST_TMPDIR/$i.dron"
done
cmp "$TEST_TMPDIR/1.png" "$TEST_TMPDIR/2.png"
diff -u "$TEST_TMPDIR/1.dron" "$TEST_TMPDIR/2.dron"
{checks}""".format(
            seed = ctx.attr.seed,
            frames = ctx.attr.frames,
            replay = ' --replay "$ROOT/{}"'.format(replay.short_path) if replay else "",
            evals = "".join([" --eval " + _shell_quote(line) for line in ctx.attr.evals]),
            checks = checks,
        ),
        [replay] if replay else [],
    )

komodo_smoke_test = rule(
    doc = "Runs a cartridge twice and requires identical frames and state, plus expected state.",
    implementation = _komodo_smoke_test_impl,
    test = True,
    attrs = _TEST_ATTRS | {
        "evals": attr.string_list(doc = "Lines run at the ~ console before the first frame."),
        "expected_dron_substrings": attr.string_list(),
        "replay": attr.label(
            allow_single_file = [".dron"],
            doc = "Recorded inputs; its seed overrides `seed`, and its last frame's keys stay held.",
        ),
    },
)

# For a komodo_smoke_test that replays //:tests/console.dron. The replay opens the ~ console on frame 3 and
# types lines that import the editor's libraries, call (editor), and wrap km-update. It closes on frame 45.
CONSOLE_FRAMES = 55

CONSOLE_STATE = [
    ":console-libraries #t",
    ":console-editor \"This cartridge has no editor. It can define (editor).\"",
    ":console-opened-at 3",
    ":console-updated-at 13",
]
