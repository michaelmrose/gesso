"""Measure one native onboarding invocation and stop at whole-stage boundaries."""
import time
from datetime import datetime, timezone


FIELDS = ("totalTokens", "inputTokens", "cachedInputTokens", "outputTokens", "reasoningOutputTokens")


def windows(remote):
    """Only keep window metadata, never account IDs, credit balances or prompts."""
    try:
        data = remote.call("account/rateLimits/read")
    except (RuntimeError, TimeoutError):
        return None
    primary = data.get("rateLimits") or {}
    buckets = data.get("rateLimitsByLimitId") or {primary.get("limitId") or "default": primary}
    result = {}
    for name, bucket in buckets.items():
        for slot in ("primary", "secondary"):
            window = bucket.get(slot)
            if window:
                reset = window.get("resetsAt")
                result[f"{name}/{slot}"] = dict(
                    minutes=window.get("windowDurationMins"), usedPercent=window.get("usedPercent"),
                    resetUTC=datetime.fromtimestamp(reset, timezone.utc).isoformat() if reset else None)
    return result or None


def reset_time(remote, error):
    """Use an explicit deadline or the exhausted Codex account windows."""
    now = time.time()
    stamp = error.get("resetsAt", error.get("resets_at"))
    if type(stamp) is int and stamp > now:
        return stamp
    data = remote.call("account/rateLimits/read")
    bucket = (data.get("rateLimitsByLimitId") or {}).get("codex") or data.get("rateLimits") or {}
    if bucket.get("limitId") not in (None, "codex"):
        raise RuntimeError("No Codex account window for usage reset")
    exhausted = [window for slot in ("primary", "secondary")
                 if (window := bucket.get(slot)) and window.get("usedPercent", 0) >= 100]
    times = [window.get("resetsAt") for window in exhausted]
    if not times or any(type(t) is not int or t <= now for t in times):
        raise RuntimeError("Usage exhausted without a reliable future reset time")
    return max(times)


def wait_for_reset(path, thread, number, deadline):
    from codex_native import save
    reset = datetime.fromtimestamp(deadline, timezone.utc).isoformat()
    save(path, dict(thread=thread, revision=number, resetUTC=reset))
    try:
        print(f"Usage exhausted. Waiting until {reset} to retry v{number}.", flush=True)
        while (remaining := deadline - time.time()) > 0:
            time.sleep(min(remaining, 60))
    finally:
        path.unlink(missing_ok=True)


class ReadingUsage:
    def __init__(self, thread, **limits):
        self.thread = thread
        self.limits = limits
        self.started = time.monotonic()
        self.requests = {}
        self.report = dict(thread=thread, stagesStarted=0, promptBytes=0, measuredStages=0,
                           tokens=None, contextWindow=None, lastRequestTokens=None, compactions=0,
                           limits=limits, status="reading")

    def observe(self, event):
        params = event.get("params", {})
        if params.get("threadId") != self.thread:
            return
        if event.get("method") == "item/completed" and params.get("item", {}).get("type") == "contextCompaction":
            self.report["compactions"] += 1
        if event.get("method") == "thread/tokenUsage/updated":
            self.requests.setdefault(params["turnId"], []).append(params["tokenUsage"])

    def finish_turn(self, turn):
        samples = self.requests.pop(turn, [])
        if not samples:
            return
        first, last = samples[0], samples[-1]
        self.report.update(contextWindow=last.get("modelContextWindow"),
                           lastRequestTokens=last["last"].get("totalTokens"))
        # Cumulative totals include earlier conversations on resume. Subtract
        # the baseline just before this turn's first model request.
        counts = {}
        for field in FIELDS:
            numbers = [first["last"].get(field), first["total"].get(field), last["total"].get(field)]
            if all(type(n) is int for n in numbers):
                counts[field] = numbers[0] + numbers[2] - numbers[1]
        if counts.get("totalTokens", 0) <= 0 or any(v < 0 for v in counts.values()):
            return
        previous = self.report["tokens"]
        self.report["tokens"] = counts if previous is None else {
            k: previous[k] + counts[k] for k in previous.keys() & counts.keys()}
        self.report["measuredStages"] += 1

    def pause_reason(self, size):
        report = self.report
        if self.limits.get("max_stages") and report["stagesStarted"] >= self.limits["max_stages"]:
            return "stage limit"
        if self.limits.get("max_bytes") and report["promptBytes"] + size > self.limits["max_bytes"]:
            return "prompt byte limit"
        if self.limits.get("token_budget"):
            if report["measuredStages"] != report["stagesStarted"]:
                return "token measurement unavailable"
            if (report["tokens"] or {}).get("totalTokens", 0) >= self.limits["token_budget"]:
                return "token threshold"
        return None
