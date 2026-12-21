"""Replay PLAN-1 against local v0 board and source histories, without checkout."""
from __future__ import annotations

import json
import subprocess
import sys
from dataclasses import dataclass, field


def git(*args: str) -> str:
    return subprocess.check_output(["git", *args], text=True).strip()


def require(condition: bool, reason: str) -> None:
    if not condition:
        raise ValueError(reason)


@dataclass(frozen=True)
class Holder:
    agent: str
    card: str
    attempt: str


def active(parent: str, project: str) -> set[Holder]:
    state = json.loads(git("show", parent + ":state.json"))
    return {Holder(c["holding"]["agent"], c["id"], c["holding"]["attempt"])
            for c in state["cards"] if c["project"] == project and c["status"] == "doing"}


@dataclass
class Cycle:
    roster: set[str]
    source: set[str]
    owner: Holder | None = None
    sketch: str = ""
    design: str = ""
    needed: set[str] = field(default_factory=set)
    approvals: dict[str, Holder] = field(default_factory=dict)
    opened: bool = False
    disputed: bool = False

    def descendant(self, base: str, commit: str) -> None:
        require(commit in self.source, "expected full commit reachable from HEAD")
        require(subprocess.call(["git", "merge-base", "--is-ancestor", base, commit]) == 0,
                "source predates or diverges from agreement")

    def proposal(self, commit: str, detail: str) -> None:
        self.descendant(self.sketch, commit)
        reviewers = detail.split()
        self.needed = set(reviewers)
        require(len(reviewers) == len(self.needed), "duplicate reviewer")
        require(not self.roster or self.roster == self.needed, "unexpected reviewer roster")
        self.design = commit
        self.approvals.clear()
        self.disputed = False

    def review(self, phase: str, actor: Holder, commit: str, live: set[Holder]) -> None:
        require(commit == self.design, "wrong design revision")
        if phase == "object":
            self.disputed = True
            return
        require(not self.disputed, "publish revised design after objection")
        if phase == "agree":
            require(actor.agent in self.needed, "unexpected approval")
            self.approvals[actor.agent] = actor
            return
        require(phase == "open", "unknown phase")
        require(self.needed == self.approvals.keys(), "missing agreement")
        require(set(self.approvals.values()) <= live, "stale reviewer")
        self.opened = True

    def message(self, agent: str, body: str, live: set[Holder]) -> None:
        _, phase, card, attempt, commit, detail = body.split(maxsplit=5)
        actor = Holder(agent, card, attempt)
        require(actor in live, "inactive attempt")
        require(commit in self.source, "unknown source commit")
        if phase == "schematic":
            require(self.owner is None or self.opened, "unfinished cycle")
            self.owner, self.sketch, self.design = actor, commit, ""
            self.opened = False
            return
        require(self.owner is not None, "schematic required first")
        if phase == "iteration":
            self.work(commit)
            return
        require(not self.opened, "start a new schematic before revising")
        if phase in {"design", "open"}:
            require(actor == self.owner, "wrong coordinator")
        if phase == "proposal":
            self.descendant(self.sketch, commit)
        elif phase == "design":
            self.proposal(commit, detail)
        else:
            self.review(phase, actor, commit, live)

    def work(self, commit: str) -> None:
        require(self.opened, "work before agreement")
        self.descendant(self.design, commit)

    def event(self, args: list[str], parent: str, project: str) -> None:
        if args[0] == "say" and args[4].split()[:1] == ["plan.v1"]:
            require(args[3] == "all", "planning message must be public to project")
            self.message(args[2], args[4], active(parent, project))
        elif args[0] in {"evidence", "finish"}:
            self.work(args[5])


def retractions(records: list[tuple[str, str, list[str]]]) -> set[str]:
    """Validate public corrections by the original sender, retaining all events.

    PLAN-1 corrections name an earlier operation in this project. A later
    correction can retract a malformed correction; no evidence is retractable.
    Actor identity remains cooperative, just as for ordinary v0 messages.
    """
    earlier = {operation: (index, args) for index, (operation, _, args) in enumerate(records)}
    removed: set[str] = set()
    for index in range(len(records) - 1, -1, -1):
        operation, _, args = records[index]
        if operation in removed or args[0] != "say":
            continue
        words = args[4].split(maxsplit=3)
        if words[:2] != ["plan.v1", "retract"]:
            continue
        require(len(words) == 4, "retraction needs operation ID and reason")
        target = earlier.get(words[2])
        require(target is not None and target[0] < index, "retraction must name an earlier operation")
        assert target is not None
        original = target[1]
        require(args[3] == "all" and original[0] == "say"
                and original[2] == args[2] and original[4].split()[:1] == ["plan.v1"],
                "only the original sender can retract a planning message")
        removed.add(words[2])
    return removed


def replay(project: str, roster: set[str]) -> None:
    cycle = Cycle(roster, set(git("rev-list", "HEAD").splitlines()))
    history = git("log", "--reverse", "--first-parent", "--format=%H %cI",
                  "refs/heads/botboard")
    parent = ""
    records: list[tuple[str, str, list[str]]] = []
    for line in history.splitlines():
        revision, date = line.split()
        event = json.loads(git("show", revision + ":event.json"))
        if not parent:
            require(event == {"kind": "initialized", "format": 0}, "missing initialization")
            parent = revision
            continue
        require(event["expected_board"] == parent, "discontinuous board")
        args = event["request"]["args"]
        index = 2 if args[0] in {"agent", "project", "card"} else 1
        if args[index] == project:
            print(json.dumps(dict(board=revision, date=date, operation=event["operation_id"],
                                  args=args, attached=event["request"]["attached"])))
            records.append((event["operation_id"], parent, args))
        parent = revision
    removed = retractions(records)
    for operation, parent, args in records:
        if operation in removed:
            print(json.dumps(dict(retracted=operation)))
        elif not (args[0] == "say" and args[4].split()[:2] == ["plan.v1", "retract"]):
            cycle.event(args, parent, project)
    require(cycle.opened, "no complete agreement")
    print(json.dumps(dict(open_design=cycle.design, reviewers=sorted(cycle.needed))))


if __name__ == "__main__":
    if len(sys.argv) < 2:
        sys.exit("usage: audit.py PROJECT [REVIEWER ...]")
    try:
        replay(sys.argv[1], set(sys.argv[2:]))
    except (ValueError, KeyError, IndexError, TypeError, subprocess.CalledProcessError) as error:
        print(json.dumps(dict(error=str(error))))
        sys.exit(1)
