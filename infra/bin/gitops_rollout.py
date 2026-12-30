"""The decisions of infra/bin/gitops_self_merge.py, pure: which Deployments an image-pin PR bumps, what a finished
rollout looks like in kube-state-metrics' series, and what counts as the cluster having got worse. Values in, reasons out;
nothing here reads the network, a file or the clock (gitops_rollout_test.py).

A REASON IS A STRING, AND NO REASONS MEANS YES: `pending` says why a rollout is not done yet, `regressions` what is worse
than before the merge, `unready` why the merge must not be tried at all. Every one is a list, so a verdict carries all of
its causes into the run's summary instead of the first.

THE TOLERANCE (measured against nothing yet -- the first merged week records it): kube-state-metrics' series count after
may fall to SERIES_FLOOR of what it was before the merge. A rollout churns pods and ReplicaSets, so an exact match would
revert on noise; a fall past a sixth means a resource kind went missing (RBAC, a changed `--resources`), the failure an
image bump can really cause. A rise is never a regression (a newer release exposes more)."""
from __future__ import annotations

import re
from dataclasses import dataclass
from typing import Dict, FrozenSet, List, Tuple

SERIES_FLOOR = 0.85
GUARDS: Tuple[Tuple[str, str], ...] = (("monitoring", "reloader"), ("monitoring", "headlamp"))   # must stay available

DOC_SPLIT = re.compile(r"^---\s*$", re.MULTILINE)
KIND = re.compile(r"^kind:\s*(\S+)\s*$", re.MULTILINE)
NAME = re.compile(r"^  name:\s*([a-z0-9-]+)\s*$", re.MULTILINE)   # a DNS label: safe inside a PromQL regex
NAMESPACE = re.compile(r"^  namespace:\s*(\S+)\s*$", re.MULTILINE)
IMAGE = re.compile(r"^\s*(?:-\s+)?image:\s*[\"']?([^\s\"'#]+)", re.MULTILINE)


@dataclass(frozen=True)
class Rollout:
    """One bumped Deployment and the images its pods must all run once it is done."""
    namespace: str
    name: str
    images: FrozenSet[str]

    @property
    def key(self) -> str:
        return f"{self.namespace}/{self.name}"


@dataclass(frozen=True)
class RolloutState:
    """What kube-state-metrics says of one Deployment and its pods."""
    spec: int
    available: int
    updated: int
    total: int
    generation: int
    observed_generation: int
    pod_images: FrozenSet[str]


@dataclass(frozen=True)
class Health:
    """The cluster as the guard checks see it, read once before the merge and once after."""
    up: bool
    series: int
    available: Dict[str, int]   # "namespace/name" of each guard -> its available replicas


def without_digest(image: str) -> str:
    """`repo:tag@sha256:...` as `repo:tag`: the tag is what a pin bump moves, and a pod reports the digest it pulled."""
    return image.split("@", 1)[0]


def manifest_images(manifest: str) -> FrozenSet[str]:
    return frozenset(without_digest(i) for i in IMAGE.findall(manifest))


def deployments(manifest: str) -> Dict[str, Tuple[str, FrozenSet[str]]]:
    """Each Deployment document of a multi-document manifest: "namespace/name" -> (its name, its images)."""
    found: Dict[str, Tuple[str, FrozenSet[str]]] = {}
    for doc in DOC_SPLIT.split(manifest):
        kind, name, space = KIND.search(doc), NAME.search(doc), NAMESPACE.search(doc)
        if kind and kind.group(1) == "Deployment" and name:
            found[f"{space.group(1) if space else 'default'}/{name.group(1)}"] = (name.group(1), manifest_images(doc))
    return found


def bumped(base: str, head: str) -> List[Rollout]:
    """The Deployments of `head` whose images differ from `base`'s (or are new), in name order."""
    before = deployments(base)
    rollouts = []
    for key, (name, images) in sorted(deployments(head).items()):
        if key not in before or before[key][1] != images:
            rollouts.append(Rollout(key.split("/", 1)[0], name, images))
    return rollouts


def unverifiable(base: str, head: str, rollouts: List[Rollout]) -> List[str]:
    """Images a file gained that no bumped Deployment accounts for (a DaemonSet, a CronJob, an init-only manifest): the
    metrics this tool reads cannot say whether they run, so the PR is not for a machine to merge."""
    covered: FrozenSet[str] = frozenset().union(*(r.images for r in rollouts))
    return sorted(manifest_images(head) - manifest_images(base) - covered)


def pending(rollout: Rollout, state: RolloutState) -> List[str]:
    """Why the rollout is not done: every replica updated, ready and available, no old pod left, every pod on the new
    images, and the controller has seen the latest spec. Empty is done."""
    reasons: List[str] = []
    if state.spec < 1:
        reasons.append(f"{rollout.key}: spec asks for {state.spec} replicas")
    if state.observed_generation != state.generation:
        reasons.append(f"{rollout.key}: the controller has not seen generation {state.generation}")
    if not state.spec == state.updated == state.available == state.total:
        reasons.append(f"{rollout.key}: spec {state.spec}, updated {state.updated}, available {state.available}, "
                       f"total {state.total}")
    if state.pod_images != rollout.images:
        reasons.append(f"{rollout.key}: pods run {sorted(state.pod_images)}, want {sorted(rollout.images)}")
    return reasons


def unready(before: Health) -> List[str]:
    """Why the merge must not be tried: a cluster already unwell cannot show that the bump left it well."""
    reasons = [] if before.up and before.series > 0 else ["kube-state-metrics is not up, or exports no series"]
    reasons += [f"{key} has {n} available replicas before the merge" for key, n in sorted(before.available.items()) if n < 1]
    return reasons


def regressions(before: Health, after: Health) -> List[str]:
    """What is worse after the merge than before it: a guard Deployment unavailable (reloader, headlamp),
    kube-state-metrics down, or its series count fallen under SERIES_FLOOR of before."""
    reasons: List[str] = []
    if not after.up:
        reasons.append("kube-state-metrics is not up")
    reasons += [f"{key} has {after.available.get(key, 0)} available replicas (was {n})"
                for key, n in sorted(before.available.items()) if after.available.get(key, 0) < min(n, 1)]
    if after.series < before.series * SERIES_FLOOR:
        reasons.append(f"kube-state-metrics exports {after.series} series, below {SERIES_FLOOR:.0%} of {before.series}")
    return reasons


def selector(rollout: Rollout) -> str:
    """The label matchers naming a Deployment's series."""
    return f'namespace="{rollout.namespace}",deployment="{rollout.name}"'


def pod_pattern(rollout: Rollout) -> str:
    """A Deployment's pod names: `<name>-<replicaset hash>-<suffix>`, nothing longer (`reloader-x-...` is not reloader's)."""
    return f"{rollout.name}-[a-z0-9]+-[a-z0-9]+"
