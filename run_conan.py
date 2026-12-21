"""Compatibility shim: the implementation lives in tools/build-tools (deltares_build_tools.run_conan).

Run `uv run --project tools/build-tools run-conan` to use the managed environment with Conan as a dependency.
"""

import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent / "tools" / "build-tools" / "src"))

from deltares_build_tools.run_conan import main  # noqa: E402

if __name__ == "__main__":
    main()
