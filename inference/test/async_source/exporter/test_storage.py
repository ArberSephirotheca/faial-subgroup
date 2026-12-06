#!/usr/bin/env python3
"""Check actual CUDA declarations carry explicit storage metadata."""
import argparse
import json
from pathlib import Path
import subprocess
import tempfile

parser = argparse.ArgumentParser()
parser.add_argument("exporter", type=Path)
args = parser.parse_args()
source = Path(__file__).resolve().with_name("storage.cu")
with tempfile.TemporaryDirectory(prefix="faial-storage-export-") as directory:
    target = Path(directory) / "storage.cjson"
    subprocess.run([str(args.exporter), str(source), "--print-id",
                    "--cuda-gpu-arch=sm_80", "--cuda-device-only",
                    "-std=c++17", "-o", str(target)], check=True)
    def walk(value):
        if isinstance(value, dict):
            yield value
            for child in value.values():
                yield from walk(child)
        elif isinstance(value, list):
            for child in value:
                yield from walk(child)
    nodes = list(walk(json.loads(target.read_text())))
    expected = {"automatic": True, "persistent": False, "generation": False}
    for name, local in expected.items():
        declarations = [node for node in nodes if node.get("kind") == "VarDecl"
                        and node.get("name") == name and "inner" in node]
        assert len(declarations) == 1, (name, declarations)
        assert declarations[0].get("hasLocalStorage") is local, declarations[0]
        print(f"{name}: hasLocalStorage={local}")
