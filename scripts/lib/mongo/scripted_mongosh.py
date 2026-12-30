"""A fake mongosh for the prod-ops tools' tests (scripts/mongo_fcv_test.py, scripts/mongo_indexes_test.py): the tool's
`prod_ops_session.Mongosh` runs through it, each script goes to `answer` and what that returns is the last line mongosh
"printed" (after a warning line, as the real one prints them first). Every script is kept in `scripts`."""
from __future__ import annotations

from typing import Callable, List

import tool_process


class ScriptedMongoshRunner(tool_process.RecordingRunner):
    def __init__(self, answer: Callable[[str], str]) -> None:
        super().__init__()
        self.answer = answer

    @property
    def scripts(self) -> List[str]:
        return [c.argv[c.argv.index("--eval") + 1] for c in self.commands]

    def captured(self, command: tool_process.Command) -> tool_process.Captured:
        return tool_process.Captured(0, "warning\n" + self.answer(command.argv[command.argv.index("--eval") + 1]) + "\n", "")
