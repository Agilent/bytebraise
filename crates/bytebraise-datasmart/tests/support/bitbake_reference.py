"""Evaluate one case per JSON line using a fresh BitBake datastore."""

import json
from pathlib import Path
import sys
from tempfile import TemporaryDirectory

sys.path.insert(0, str(Path(sys.argv[1]) / "lib"))

import bb.data
from bb.data_smart import ExpansionError
from bb.parse import ParseError
from bb.parse.parse_py import ConfHandler


def apply(data, operation):
    match operation:
        case {"kind": "set_var", "name": name, "value": value, "parsing": parsing}:
            # BitBake uses the presence of the keyword to select parsing mode.
            if parsing:
                data.setVar(name, value, parsing=True)
            else:
                data.setVar(name, value)
        case {"kind": "del_var", "name": name}:
            data.delVar(name)
        case {"kind": "set_flag", "name": name, "flag": flag, "value": value}:
            data.setVarFlag(name, flag, value)
        case {"kind": "del_flag", "name": name, "flag": flag}:
            data.delVarFlag(name, flag)
        case {"kind": "read_var", "name": name, "expand": expand}:
            return {"value": data.getVar(name, expand)}
        case {"kind": "read_flag", "name": name, "flag": flag, "expand": expand}:
            return {"value": data.getVarFlag(name, flag, expand)}
        case {"kind": "expand_keys"}:
            bb.data.expandKeys(data)
        case _:
            raise ValueError(f"unknown operation {operation!r}")

    return "done"


def evaluate(request, config):
    data = bb.data.init()

    if request["source"] is not None:
        config.write_text(request["source"], encoding="utf-8")

        try:
            ConfHandler.handle(str(config), data, include=0)
        except ParseError:
            return "rejected"
        except ExpansionError:
            return "evaluation_error"

    observations = []
    for operation in request["operations"]:
        try:
            observations.append(apply(data, operation))
        except ExpansionError:
            observations.append("error")

    return {"completed": observations}


with TemporaryDirectory() as directory:
    config = Path(directory) / "input.conf"
    for line in sys.stdin:
        result = evaluate(json.loads(line), config)
        print(json.dumps(result), flush=True)
