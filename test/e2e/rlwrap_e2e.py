#!/usr/bin/env python3
"""Exercise the rlwrap trampoline through a real escript invocation.

This uses only Python's standard library.  The fake rlwrap executable is an
argv recorder and launcher; it does not emulate a terminal or readline.
"""

from __future__ import annotations

import argparse
import base64
import hashlib
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import zipfile


MARKER = "REBAR3_LFE_RLWRAP_ACTIVE"
OBSERVATION_ENV = "R3LFE_RLWRAP_E2E_OBSERVATION"


def git_value(root: Path, *args: str) -> str:
    return subprocess.check_output(
        ["git", "-C", str(root), *args], text=True, cwd=root
    ).strip()


def verify_source(
    root: Path,
    branch: str,
    head: str,
    built_root: Path,
    expected_files: dict[str, str],
) -> None:
    if not root.is_absolute():
        raise RuntimeError("source root must be absolute")
    if git_value(root, "rev-parse", "--show-toplevel") != str(root):
        raise RuntimeError("source root does not match the requested checkout")
    if git_value(root, "branch", "--show-current") != branch:
        raise RuntimeError("source branch changed during rlwrap E2E")
    if git_value(root, "rev-parse", "HEAD") != head:
        raise RuntimeError("source HEAD changed during rlwrap E2E")
    for rel, expected in expected_files.items():
        live_hash = hashlib.sha256((root / rel).read_bytes()).hexdigest()
        built_hash = hashlib.sha256((built_root / rel).read_bytes()).hexdigest()
        if live_hash != expected or built_hash != expected:
            raise RuntimeError(f"source byte binding changed: {rel}")


def run_owned(
    argv: list[str],
    *,
    source_root: Path,
    built_root: Path,
    scratch_root: Path,
    cwd: Path,
    branch: str,
    head: str,
    expected_files: dict[str, str],
    env: dict[str, str],
    evidence_path: Path,
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    owned_cwd = cwd.resolve(strict=True)
    if not owned_cwd.is_relative_to(scratch_root):
        raise RuntimeError("probe cwd is outside the exclusive scratch")
    verify_source(source_root, branch, head, built_root, expected_files)
    evidence = evidence_path.resolve()
    if not evidence.is_relative_to(scratch_root):
        raise RuntimeError("command evidence path is outside the exclusive scratch")
    try:
        result = subprocess.run(
            argv,
            cwd=cwd,
            env=env,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            timeout=timeout,
            check=False,
        )
    except subprocess.TimeoutExpired as exc:
        evidence.parent.mkdir(parents=True, exist_ok=True)
        evidence.write_text(json.dumps({
            "argv": argv,
            "cwd": str(cwd),
            "timeout_seconds": timeout,
            "stdout": os.fsdecode(exc.stdout or b""),
            "stderr": os.fsdecode(exc.stderr or b""),
        }, indent=2) + "\n", encoding="utf-8")
        raise
    evidence.parent.mkdir(parents=True, exist_ok=True)
    evidence.write_text(json.dumps({
        "argv": argv,
        "cwd": str(cwd),
        "returncode": result.returncode,
        "stdout": result.stdout,
        "stderr": result.stderr,
    }, indent=2) + "\n", encoding="utf-8")
    return result


class OwnedFixture:
    def __init__(self, scratch_root: Path):
        self.scratch_root = scratch_root
        self.path: Path | None = None

    def __enter__(self) -> Path:
        self.path = Path(tempfile.mkdtemp(prefix="rlwrap-e2e-", dir=self.scratch_root))
        return self.path

    def __exit__(self, exc_type, _exc, _traceback) -> bool:
        assert self.path is not None
        if exc_type is not None:
            print(f"failing owned fixture retained at {self.path}", file=sys.stderr)
        else:
            shutil.rmtree(self.path)
        return False


def require(condition: bool, message: str) -> None:
    if not condition:
        raise AssertionError(message)


def write_runtime_files(
    fixture: Path,
    script: Path,
    trampoline_observation: Path,
    compatibility_observation: Path,
    plugin_ebin: Path,
    logger_ebins: list[Path],
    history: Path,
    completion: Path,
) -> None:
    logger_paths = "".join(f"    add_path(\"{path}\"),\n" for path in logger_ebins)
    script_text = f'''#!/usr/bin/env escript
main(Args) ->
    add_path("{plugin_ebin}"),
{logger_paths}    rebar_log:init(standard_error, 3),
    case os:getenv("{MARKER}") of
        "1" ->
            write_observation(os:getenv("{OBSERVATION_ENV}"), Args),
            erlang:halt(7);
        false ->
            case r3lfe_rlwrap:is_under_rlwrap() of
                true -> erlang:error(unexpected_outer_rlwrap_marker);
                false ->
                    run_command_returned_invocation("{compatibility_observation}"),
                    write_initial("{trampoline_observation}.initial"),
                    Opts = #{{
                        history_file => "{history}",
                        completion_files => ["{completion}"],
                        break_chars => "break chars ' with spaces"
                    }},
                    r3lfe_rlwrap:trampoline_via_rlwrap(undefined, Opts)
            end;
        Other -> erlang:error({{unexpected_marker_value, Other}})
    end.

add_path(Path) ->
    true = code:add_patha(Path),
    ok.

run_command_returned_invocation(CompatibilityObservation) ->
    Command = r3lfe_rlwrap:get_rebar3_command(),
    Port = erlang:open_port(
        {{spawn_executable, "/bin/sh"}},
        [nouse_stdio, exit_status, {{args, ["-c", "exec " ++ Command]}},
         {{env, [{{"REBAR3_LFE_RLWRAP_ACTIVE", "1"}},
                 {{{erl_string(OBSERVATION_ENV)}, CompatibilityObservation}}]}}]
    ),
    receive
        {{Port, {{exit_status, 7}}}} -> ok;
        {{Port, {{exit_status, Status}}}} -> erlang:error({{compat_command_status, Status}})
    end.

write_initial(File) ->
    ok = file:write_file(File, [
        "script\\t", encode(escript:script_name()), "\\n",
        "plain\\t", join_encoded(init:get_plain_arguments())
    ]).

write_observation(File, Args) ->
    Plain = init:get_plain_arguments(),
    Script = escript:script_name(),
    Marked = r3lfe_rlwrap:is_under_rlwrap(),
    Plugin = code:which(r3lfe_rlwrap),
    LoadedMd5 = r3lfe_rlwrap:module_info(md5),
    {{ok, {{r3lfe_rlwrap, DiskMd5}}}} = beam_lib:md5(Plugin),
    true = LoadedMd5 =:= DiskMd5,
    Data = [
        "script\\t", encode(Script), "\\n",
        "plain\\t", join_encoded(Plain), "\\n",
        "main\\t", join_encoded(Args), "\\n",
        "plugin\\t", encode(Plugin), "\\n",
        "beam_md5\\t", encode(md5_hex(LoadedMd5)), "\\n",
        "under\\t", atom_to_list(Marked), "\\n"
    ],
    ok = file:write_file(File, Data).

encode(Value) ->
    binary_to_list(base64:encode(unicode:characters_to_binary(Value))).

md5_hex(Md5) ->
    lists:flatten([io_lib:format("~2.16.0b", [Byte]) || <<Byte>> <= Md5]).

join_encoded(Values) ->
    string:join([encode(Value) || Value <- Values], "\\t").
'''
    script.write_text(script_text, encoding="utf-8")
    script.chmod(0o755)


def parse_observation(path: Path) -> dict[str, object]:
    decoded: dict[str, object] = {}
    for line in path.read_text(encoding="ascii").splitlines():
        key, *values = line.split("\t")
        if key == "under":
            decoded[key] = values[0] == "true"
        else:
            decoded[key] = [
                base64.b64decode(value).decode("utf-8") for value in values
            ]
    return decoded


def write_fake_rlwrap(path: Path, record: Path) -> None:
    source = f'''#!/usr/bin/env python3
import json
import os
from pathlib import Path
import sys

record = Path({str(record)!r})
count_file = record.with_suffix(".count")
count = int(count_file.read_text() or "0") + 1 if count_file.exists() else 1
count_file.write_text(str(count))
argv = sys.argv[1:]
index = 0
takes_value = {{"-b", "-H", "-s", "-f"}}
flag_only = {{"-c", "-r", "--always-readline", "-n"}}
while index < len(argv):
    option = argv[index]
    if option in takes_value:
        index += 2
    elif option in flag_only:
        index += 1
    else:
        break
if index >= len(argv):
    raise SystemExit(85)
script, *tail = argv[index:]
record.write_text(json.dumps({{
    "count": count,
    "path": sys.argv[0],
    "argv": argv,
    "script": script,
    "tail": tail,
    "marker": os.environ.get({MARKER!r}),
}}), encoding="utf-8")
if count != 1:
    raise SystemExit(86)
os.execvp(script, [script, *tail])
'''
    path.write_text(source, encoding="utf-8")
    path.chmod(0o755)


def erl_string(value: str) -> str:
    return '"' + value.replace("\\", "\\\\").replace('"', '\\"') + '"'


def write_archive_host(
    fixture: Path,
    archive_path: Path,
    trampoline_observation: Path,
    compatibility_observation: Path,
    plugin_ebin: Path,
    logger_ebins: list[Path],
    decoy_cwd: Path,
    history: Path,
    completion: Path,
) -> tuple[Path, Path]:

    source = fixture / "rebar3.erl"
    source.write_text(
        "-module(rebar3).\n"
        "-export([main/1]).\n"
        "main(Args) ->\n"
        f"  code:add_patha({erl_string(str(plugin_ebin))}),\n"
        + "".join(f"  code:add_patha({erl_string(str(path))}),\n" for path in logger_ebins)
        + "  rebar_log:init(standard_error, 3),\n"
        "  case os:getenv(\"REBAR3_LFE_RLWRAP_ACTIVE\") of\n"
        f"    \"1\" -> write_child(os:getenv({erl_string(OBSERVATION_ENV)}), Args);\n"
        "    false ->\n"
        "      {file, Loaded} = code:is_loaded(rebar3),\n"
        f"      ok = file:write_file({erl_string(str(trampoline_observation) + '.initial')}, [escript:script_name(), \"\\n\", Loaded]),\n"
        f"      ok = file:set_cwd({erl_string(str(decoy_cwd))}),\n"
        f"      ok = run_command_returned_invocation({erl_string(str(compatibility_observation))}),\n"
        "      Opts = #{history_file => "
        f"{erl_string(str(history))}, completion_files => [{erl_string(str(completion))}], "
        "break_chars => \"break chars ' with spaces\"},\n"
        "      r3lfe_rlwrap:trampoline_via_rlwrap(undefined, Opts);\n"
        "    Other -> erlang:error({unexpected_marker, Other})\n"
        "  end.\n"
        "run_command_returned_invocation(CompatibilityObservation) ->\n"
        "  Command = r3lfe_rlwrap:get_rebar3_command(),\n"
        "  Port = erlang:open_port({spawn_executable, \"/bin/sh\"}, "
        "[nouse_stdio, exit_status, {args, [\"-c\", \"exec \" ++ Command]}, "
        f"{{env, [{{\"REBAR3_LFE_RLWRAP_ACTIVE\", \"1\"}}, "
        f"{{{erl_string(OBSERVATION_ENV)}, CompatibilityObservation}}]}}]),\n"
        "  receive {Port, {exit_status, 7}} -> ok; "
        "{Port, {exit_status, Status}} -> erlang:error({compat_command_status, Status}) end.\n"
        "write_child(File, Args) ->\n"
        "  Plugin = code:which(r3lfe_rlwrap),\n"
        "  LoadedMd5 = r3lfe_rlwrap:module_info(md5),\n"
        "  {ok, {r3lfe_rlwrap, DiskMd5}} = beam_lib:md5(Plugin),\n"
        "  true = LoadedMd5 =:= DiskMd5,\n"
        "  ok = file:write_file(File, ["
        "\"script\\t\", encode(escript:script_name()), \"\\n\", "
        "\"loaded\\t\", encode(element(2, code:is_loaded(rebar3))), \"\\n\", "
        "\"plain\\t\", join_encoded(init:get_plain_arguments()), \"\\n\", "
        "\"main\\t\", join_encoded(Args), \"\\n\", "
        "\"plugin\\t\", encode(Plugin), \"\\n\", "
        "\"beam_md5\\t\", encode(md5_hex(LoadedMd5)), \"\\n\", "
        "\"under\\t\", atom_to_list(r3lfe_rlwrap:is_under_rlwrap())]),\n"
        "  erlang:halt(7).\n"
        "encode(Value) -> binary_to_list(base64:encode(unicode:characters_to_binary(Value))).\n"
        "join_encoded(Values) -> string:join([encode(Value) || Value <- Values], \"\\t\").\n"
        "md5_hex(Md5) -> lists:flatten([io_lib:format(\"~2.16.0b\", [Byte]) || <<Byte>> <= Md5]).\n",
        encoding="utf-8",
    )
    ebin = fixture / "rebar-ebin"
    ebin.mkdir()
    return source, ebin


def pack_archive(archive_path: Path, beam: Path) -> None:
    import io
    import zipfile

    archive_path.parent.mkdir(parents=True, exist_ok=True)
    payload = io.BytesIO()
    with zipfile.ZipFile(payload, "w", compression=zipfile.ZIP_DEFLATED) as archive:
        archive.write(beam, "rebar/ebin/rebar3.beam")
    archive_path.write_bytes(
        b"#!/usr/bin/env escript\n%%! -noshell\n" + payload.getvalue()
    )
    archive_path.chmod(0o755)


def extract_host_logging_beams(host_rebar3: Path, runtime_root: Path,
                               evidence_path: Path) -> tuple[list[Path], dict[str, object]]:
    members = (
        "rebar/ebin/rebar_api.beam",
        "rebar/ebin/rebar_log.beam",
        "cf/ebin/cf.beam",
        "erlware_commons/ebin/ec_cmd_log.beam",
        "erlware_commons/ebin/ec_cnv.beam",
    )
    host_hash = hashlib.sha256(host_rebar3.read_bytes()).hexdigest()
    hashes: dict[str, str] = {}
    paths: list[Path] = []
    with zipfile.ZipFile(host_rebar3) as archive:
        available = set(archive.namelist())
        missing = [member for member in members if member not in available]
        if missing:
            raise RuntimeError(f"installed rebar3 archive lacks required logger beams: {missing!r}")
        for member in members:
            target = runtime_root / member
            target.parent.mkdir(parents=True, exist_ok=True)
            data = archive.read(member)
            with target.open("xb") as beam_file:
                beam_file.write(data)
            hashes[member] = hashlib.sha256(data).hexdigest()
            if target.parent not in paths:
                paths.append(target.parent)
    evidence = {
        "installed_escript": str(host_rebar3),
        "installed_escript_sha256": host_hash,
        "extracted_beams_sha256": hashes,
    }
    evidence_path.parent.mkdir(parents=True, exist_ok=True)
    evidence_path.write_text(json.dumps(evidence, indent=2) + "\n", encoding="utf-8")
    return paths, evidence


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("--source-root", required=True, type=Path)
    parser.add_argument("--source-branch", required=True)
    parser.add_argument("--source-head", required=True)
    parser.add_argument("--scratch-root", required=True, type=Path)
    parser.add_argument("--built-source-root", required=True, type=Path)
    parser.add_argument("--source-byte-binding", required=True, type=Path)
    parser.add_argument("--plugin-ebin", required=True, type=Path)
    parser.add_argument("--host-rebar3", required=True, type=Path)
    args = parser.parse_args()

    source_root = args.source_root.resolve(strict=True)
    scratch_root = args.scratch_root.resolve(strict=True)
    built_root = args.built_source_root.resolve(strict=True)
    source_binding_path = args.source_byte_binding.resolve(strict=True)
    plugin_ebin = args.plugin_ebin.resolve(strict=True)
    host_rebar3 = args.host_rebar3.resolve(strict=True)
    require(plugin_ebin.is_relative_to(scratch_root), "plugin ebin must be scratch-owned")
    require(built_root.is_relative_to(scratch_root), "built source must be scratch-owned")
    require(source_binding_path.is_relative_to(scratch_root), "binding must be scratch-owned")
    binding = json.loads(source_binding_path.read_text(encoding="utf-8"))
    expected_files = binding["files"]
    verify_source(source_root, args.source_branch, args.source_head, built_root, expected_files)

    original_marker = os.environ.get(MARKER)
    passed = []
    with OwnedFixture(scratch_root) as directory:
        fixture = Path(directory).resolve(strict=True)
        home, bin_dir, runtime_ebin = fixture / "home", fixture / "bin", fixture / "runtime-ebin"
        for owned_dir in (home, bin_dir, runtime_ebin):
            owned_dir.mkdir()
        logger_paths, logger_hashes = extract_host_logging_beams(
            host_rebar3, fixture / "host-logging", fixture / "evidence" / "host-logging-beams.json"
        )
        history = home / "history with ' quote"
        completion = home / "completion with ' quote.lfe"
        history.write_text("", encoding="utf-8")
        completion.write_text("lfe completion fixture\n", encoding="utf-8")
        fake_wrapper = bin_dir / "rlwrap"
        rebar3_trap_hit = fixture / "path-rebar3-trap-hit"
        rebar3_trap = bin_dir / "rebar3"
        rebar3_trap.write_text(
            f"#!/bin/sh\nprintf hit > {rebar3_trap_hit}\nexit 92\n",
            encoding="utf-8",
        )
        rebar3_trap.chmod(0o755)
        def env_for(record: Path, observation: Path) -> dict[str, str]:
            env = os.environ.copy()
            env.update({
                "HOME": str(home), "TMPDIR": str(fixture),
                "PATH": str(bin_dir) + os.pathsep + env.get("PATH", ""),
                "R3LFE_RLWRAP_E2E_RECORD": str(record),
                OBSERVATION_ENV: str(observation),
            })
            env.pop(MARKER, None)
            env.pop("RLWRAP_COMMAND", None)
            return env

        side_effect = fixture / "shell-side-effect"
        app_args = [
            "lfe", "repl", "--sname", "node 1", "--script", "--no-rlwrap",
            "--prompt", "--rlwrap-active", "--erl", "-noshell -extra +S 1:1",
            "0", "", "two words", "single'quote", "\u96ea'x", f"$(touch {side_effect})",
            f"; touch {side_effect} ; #", "--no-rlwrap", "-extra",
        ]

        def run_source_case(kind: str, launch: list[str], cwd: Path, path: Path,
                            raw_head: str, trap_path: Path | None = None) -> None:
            trampoline_observation = fixture / f"{kind}-trampoline-observation.txt"
            compatibility_observation = fixture / f"{kind}-compatibility-observation.txt"
            record = fixture / f"{kind}-wrapper.json"
            write_runtime_files(
                fixture, path, trampoline_observation, compatibility_observation,
                plugin_ebin, logger_paths, history, completion
            )
            write_fake_rlwrap(fake_wrapper, record)
            if trap_path is not None:
                trap_path.write_text("#!/bin/sh\nexit 91\n", encoding="utf-8")
                trap_path.chmod(0o755)
            result = run_owned(
                [*launch, *app_args], built_root=built_root, scratch_root=scratch_root,
                source_root=source_root, cwd=cwd, branch=args.source_branch,
                head=args.source_head, expected_files=expected_files,
                env=env_for(record, trampoline_observation),
                evidence_path=fixture / "evidence" / f"{kind}-trampoline-launch.json",
            )
            require(result.returncode == 7,
                    f"{kind}: selected script status was {result.returncode}: {result.stderr!r}")
            logged_output = result.stdout + result.stderr
            require("Executing: " in logged_output and "雪" in logged_output,
                    f"{kind}: actual host DEBUG formatter omitted Unicode command argv: {logged_output!r}")
            require(not side_effect.exists(), f"{kind}: shell metacharacter had an effect")
            require(not rebar3_trap_hit.exists(), f"{kind}: PATH rebar3 trap executed")
            wrapper = json.loads(record.read_text(encoding="utf-8"))
            require(wrapper["count"] == 1, f"{kind}: wrapper count was not one")
            require(wrapper["path"] == str(fake_wrapper), f"{kind}: wrong rlwrap executable")
            require(wrapper["marker"] == "1", f"{kind}: child marker missing")
            require(wrapper["script"] == str(path), f"{kind}: selected file identity changed")
            require(wrapper["tail"] == app_args, f"{kind}: application argv changed")
            expected = ["-b", "break chars ' with spaces", "-H", str(history), "-c", "-r",
                        "-s", "10000", "--always-readline", "-n", "-f", str(completion),
                        str(path), *app_args]
            require(wrapper["argv"] == expected, f"{kind}: wrapper argv mismatch: {wrapper['argv']!r}")
            children = {
                "compatibility": parse_observation(compatibility_observation),
                "trampoline": parse_observation(trampoline_observation),
            }
            initial = parse_observation(Path(str(trampoline_observation) + ".initial"))
            require(initial["script"] == [raw_head], f"{kind}: raw invocation head changed")
            require(initial["plain"] == [raw_head, *app_args],
                    f"{kind}: original plain argument vector changed")
            for entrypoint, child in children.items():
                require(child["script"] == [str(path)],
                        f"{kind}/{entrypoint}: child script identity mismatch")
                require(child["plain"] == [str(path), *app_args],
                        f"{kind}/{entrypoint}: plain argv changed")
                require(child["main"] == app_args,
                        f"{kind}/{entrypoint}: main argv changed")
                require(child["plugin"] == [str(plugin_ebin / "r3lfe_rlwrap.beam")],
                        f"{kind}/{entrypoint}: unexpected production module path")
                require(len(child["beam_md5"][0]) == 32,
                        f"{kind}/{entrypoint}: loaded module md5 absent")
                require(child["under"] is True,
                        f"{kind}/{entrypoint}: child marker not recognized")
            beam_sha = hashlib.sha256((plugin_ebin / "r3lfe_rlwrap.beam").read_bytes()).hexdigest()
            passed.append(
                f"{kind} compatibility+trampoline (code:which="
                f"{children['compatibility']['plugin'][0]}, beam-sha256={beam_sha})"
            )

        absolute = fixture / "selected rebar3 2026 'argv'.escript"
        run_source_case("absolute", [str(absolute)], fixture, absolute, str(absolute))

        bare_dir = fixture / "bare-cwd"
        bare_dir.mkdir()
        bare = bare_dir / "selected-bare.escript"
        bare_trap = bin_dir / bare.name
        escript_command = shutil.which(
            "escript",
            path=env_for(fixture / "bare-record", fixture / "bare-observation")["PATH"],
        )
        require(escript_command is not None, "guarded escript command missing from PATH")
        run_source_case("bare", [escript_command, bare.name], bare_dir, bare,
                        bare.name, bare_trap)

        archive_cwd = fixture / "archive-cwd"
        decoy_cwd = fixture / "archive-decoy-cwd"
        archive_cwd.mkdir()
        decoy_cwd.mkdir()
        archive_path = archive_cwd / "rebar3"
        trampoline_observation = fixture / "archive-trampoline-observation.txt"
        compatibility_observation = fixture / "archive-compatibility-observation.txt"
        record = fixture / "archive-wrapper.json"
        archive_source, archive_ebin = write_archive_host(
            fixture, archive_path, trampoline_observation, compatibility_observation,
            plugin_ebin, logger_paths,
            decoy_cwd, history, completion
        )
        archive_compile = run_owned(
            ["erlc", "-o", str(archive_ebin), str(archive_source)],
            built_root=built_root, scratch_root=scratch_root, source_root=source_root,
            cwd=scratch_root, branch=args.source_branch, head=args.source_head,
            expected_files=expected_files,
            env=env_for(fixture / "archive-compile-record", fixture / "archive-compile-observation"),
            evidence_path=fixture / "evidence" / "archive-host-compile.json",
        )
        require(archive_compile.returncode == 0,
                "archive host did not compile: " + archive_compile.stderr)
        pack_archive(archive_path, archive_ebin / "rebar3.beam")
        write_fake_rlwrap(fake_wrapper, record)
        cwd_decoy = decoy_cwd / "rebar3"
        cwd_decoy.write_text("#!/bin/sh\nexit 93\n", encoding="utf-8")
        cwd_decoy.chmod(0o755)
        archive_args = ["lfe", "repl", "--prompt", "--rlwrap-active", "", "雪'x", "archive tail"]
        result = run_owned(
            [escript_command, "rebar3", *archive_args],
            built_root=built_root, scratch_root=scratch_root, source_root=source_root,
            cwd=archive_cwd, branch=args.source_branch, head=args.source_head,
            expected_files=expected_files,
            env=env_for(record, trampoline_observation),
            evidence_path=fixture / "evidence" / "archive-trampoline-launch.json",
        )
        require(result.returncode == 7, f"archive: status mismatch {result.returncode}: {result.stderr!r}")
        logged_output = result.stdout + result.stderr
        require("Executing: " in logged_output and "雪" in logged_output,
                f"archive: actual host DEBUG formatter omitted Unicode command argv: {logged_output!r}")
        require(not rebar3_trap_hit.exists(), "archive: PATH rebar3 trap executed")
        initial = Path(str(trampoline_observation) + ".initial").read_text(encoding="utf-8").splitlines()
        require(initial[0] == "rebar3", "archive: raw initial script head was not preserved")
        require(initial[1] == str(archive_path) + "/rebar/ebin/rebar3.beam",
                f"archive: loaded module path mismatch: {initial!r}")
        children = {
            "compatibility": parse_observation(compatibility_observation),
            "trampoline": parse_observation(trampoline_observation),
        }
        wrapper = json.loads(record.read_text(encoding="utf-8"))
        require(wrapper["count"] == 1 and wrapper["script"] == str(archive_path),
                "archive: wrapper did not launch selected archive once")
        require(wrapper["tail"] == archive_args, "archive: application argv changed")
        for entrypoint, child in children.items():
            require(child["script"] == [str(archive_path)],
                    f"archive/{entrypoint}: child ran a different archive")
            require(child["loaded"] == [str(archive_path) + "/rebar/ebin/rebar3.beam"],
                    f"archive/{entrypoint}: child loaded a different module")
            require(child["plain"] == [str(archive_path), *archive_args],
                    f"archive/{entrypoint}: child plain arguments changed")
            require(child["main"] == archive_args,
                    f"archive/{entrypoint}: application arguments changed")
            require(child["plugin"] == [str(plugin_ebin / "r3lfe_rlwrap.beam")],
                    f"archive/{entrypoint}: unexpected production module path")
            require(len(child["beam_md5"][0]) == 32,
                    f"archive/{entrypoint}: loaded module md5 absent")
            require(child["under"] is True,
                    f"archive/{entrypoint}: marker not recognized")
        beam_sha = hashlib.sha256((plugin_ebin / "r3lfe_rlwrap.beam").read_bytes()).hexdigest()
        passed.append(
            f"archive-cwd compatibility+trampoline (code:which="
            f"{children['compatibility']['plugin'][0]}, beam-sha256={beam_sha})"
        )
        passed.append(
            "actual-host-logger=" + json.dumps(logger_hashes, sort_keys=True)
        )
        require(os.environ.get(MARKER) == original_marker, "parent marker changed")

    verify_source(source_root, args.source_branch, args.source_head, built_root, expected_files)
    print("rlwrap E2E passed: " + ", ".join(passed) +
          "; selected file identity, exact argv, child marker, bounded wrapper count, "
          "history/completion path/argument preservation, shell quoting and status 7")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except Exception as exc:  # keep a concise failure for the retained runner log
        print(f"rlwrap E2E failed: {exc}", file=sys.stderr)
        raise
