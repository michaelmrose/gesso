"""Connect a checkout to one Codex App Server thread over stdio."""
import asyncio
import json
from pathlib import Path

from codex_history import UsageLimit, thread_name


DISCUSSION = """Gesso discussion only. Explain findings and give brief progress updates
during investigation. Use only read-only inspection. Do not edit files, execute
revisions, publish, or make external changes through any tool. If asked to
implement something, discuss the approach and wait for a managed editing turn."""


def quota(error):
    """Recognize structured usage failures only, never model or tool output."""
    if not isinstance(error, dict):
        return None
    if (error.get("codexErrorInfo") == "usageLimitExceeded"
            or error.get("code") in ("usage_limit_reached", "usage_limit_exceeded")):
        reset = error.get("resetsAt", error.get("resets_at"))
        return UsageLimit(reset if type(reset) in (int, float) else None)
    return None


class ServerError(RuntimeError):
    """A failed request or an untrustworthy connection."""


class TurnInterrupted(ServerError):
    """The server confirmed that the matching turn stopped."""


class Session:
    """Use once with async with. The caller owns the checkout lock and journal."""

    def __init__(self, checkout, thread=None, *, notify=None, timeout=30,
                 command=("codex", "app-server")):
        self.checkout = Path(checkout).resolve(strict=True)
        self.requested = None if thread is None else thread_name(thread)
        self.thread = None
        self.notify = notify
        self.observe = None
        self.timeout = timeout
        self.command = command
        self.process = None
        self._pending = {}
        self._serial = 0
        self._turn_id = None
        self._interrupt = None
        self._interrupt_requested = False
        self._error = None
        self._events = None

    async def __aenter__(self):
        if self.process is not None:
            raise ServerError("Session already used")
        self.process = await asyncio.create_subprocess_exec(
            *self.command, cwd=self.checkout, stdin=asyncio.subprocess.PIPE,
            stdout=asyncio.subprocess.PIPE, limit=16 * 1024 * 1024)
        self._reader = asyncio.create_task(self._receive())
        try:
            await self._request("initialize", clientInfo={"name": "gesso", "version": "1"})
            await self._send({"method": "initialized"})
            options = dict(sandbox="read-only", approvalPolicy="never")
            if self.requested:
                # Check the original checkout before applying any resume options.
                self._identity(await self._request("thread/read", threadId=self.requested,
                                                   includeTurns=False))
                result = await self._request("thread/resume", threadId=self.requested,
                                             excludeTurns=True, **options)
            else:
                result = await self._request("thread/start", cwd=str(self.checkout),
                                             ephemeral=False, **options)
            sandbox = result.get("sandbox")
            if (result.get("cwd") != str(self.checkout) or result.get("approvalPolicy") != "never"
                    or not isinstance(sandbox, dict) or sandbox.get("type") != "readOnly"
                    or sandbox.get("networkAccess") is not False):
                raise ServerError("Unexpected checkout or sandbox policy")
            if result.get("thread", {}).get("status", {}).get("type") != "idle":
                raise ServerError("Expected an idle Codex thread")
            self.thread = self._identity(result)
            return self
        except BaseException:
            await self.close()
            raise

    def _identity(self, result):
        item = result.get("thread")
        if (not isinstance(item, dict) or item.get("cwd") != str(self.checkout)
                or item.get("ephemeral") is not False):
            raise ServerError("Expected a persistent thread in this checkout")
        name = thread_name(item.get("id"))
        if self.requested and name != self.requested:
            raise ServerError("Codex returned a different thread")
        return name

    async def _send(self, message):
        self.process.stdin.write(json.dumps(message).encode() + b"\n")
        await self.process.stdin.drain()

    async def _request(self, method, **params):
        if self._error:
            raise self._error
        self._serial += 1
        key = self._serial
        future = self._pending[key] = asyncio.get_running_loop().create_future()
        try:
            await asyncio.wait_for(self._send(dict(id=key, method=method, params=params)), self.timeout)
            reply = await asyncio.wait_for(future, self.timeout)
        finally:
            self._pending.pop(key, None)
        if "error" in reply:
            error = reply["error"]
            code = error.get("code") if isinstance(error, dict) else None
            if method == "turn/start" and isinstance(error, dict):
                limit = quota(error) or quota(error.get("data"))
                if limit:
                    raise limit
            raise ServerError(f"Codex {method} failed (code {code})")
        if not isinstance(reply.get("result"), dict):
            raise ServerError(f"Invalid result from {method}")
        return reply["result"]

    async def discuss(self, text, display, *, schema=None):
        await self._turn(text, display, schema, DISCUSSION, "readOnly")

    async def edit(self, prompt, display, schema):
        instruction = ("The operator requested one managed revision. Follow the current controller "
                       "request and the operator's discussion. Only this turn permits workspace edits. "
                       "The controller alone handles staging, commit and push.")
        await self._turn(prompt, display, schema, instruction, "workspaceWrite")

    def request_pause(self):
        """Called on the event loop, including while waiting for turn/start."""
        if self._events is None:
            return
        self._interrupt_requested = True
        if self._turn_id and self._interrupt is None:
            self._interrupt = asyncio.create_task(self._request(
                "turn/interrupt", threadId=self.thread, turnId=self._turn_id))

    async def _turn(self, text, display, schema, instruction, sandbox):
        """Deliver one question, buffering events that race the turn/start reply."""
        if not self.thread or self._events is not None:
            raise ServerError("Expected an idle session")
        self._events = asyncio.Queue()
        try:
            options = {} if schema is None else {"outputSchema": schema}
            reply = await self._request("turn/start", threadId=self.thread, **options,
                                        input=[dict(type="text", text=instruction),
                                               dict(type="text", text=text)],
                                        approvalPolicy="never",
                                        sandboxPolicy=dict(type=sandbox, networkAccess=False))
            turn = reply.get("turn", {}).get("id")
            if not isinstance(turn, str) or not turn:
                raise ServerError("Missing turn identity")
            limit = None
            self._turn_id = turn
            if self._interrupt_requested:
                self.request_pause()
            while True:
                event = await self._events.get()
                if event is None:
                    raise self._error
                method, data = event["method"], event["params"]
                if method == "turn/completed":
                    result = data["turn"]
                    if result["id"] != turn:
                        continue
                    if self.observe:
                        self.observe(method, data)
                    status = result["status"]
                    if status == "failed":
                        failure = quota(result.get("error")) or (limit if not result.get("error") else None)
                        if failure:
                            raise failure
                    if status == "interrupted":
                        raise TurnInterrupted("Codex turn interrupted")
                    if status != "completed":
                        raise ServerError("Codex turn failed. Check login and usage limits.")
                    return
                if data.get("turnId") == turn:
                    if method == "error" and data.get("willRetry") is False:
                        limit = quota(data.get("error"))
                    if self.observe:
                        self.observe(method, data)
                    display(method, data)
        finally:
            self._events = None
            self._turn_id = None
            self._interrupt_requested = False
            interrupt, self._interrupt = self._interrupt, None
            if interrupt:
                # Completion can race the reply to interrupt. Drain the RPC so a
                # late acknowledgement cannot poison the next discussion turn.
                await asyncio.gather(interrupt, return_exceptions=True)

    async def _receive(self):
        try:
            while True:
                line = await self.process.stdout.readline()
                if not line:
                    raise ServerError("Codex App Server disconnected")
                message = json.loads(line)
                if not isinstance(message, dict):
                    raise ServerError("Invalid Codex message")
                if isinstance(message.get("method"), str):
                    if "id" in message:
                        # Never grant tools, approvals or credentials implicitly.
                        await self._send(dict(id=message["id"], error=dict(
                            code=-32601, message="Unsupported client request")))
                    else:
                        if (self._events is not None
                                and (message.get("params") or {}).get("threadId") == self.thread):
                            self._events.put_nowait(message)
                        if self.notify:
                            self.notify(message)
                    continue
                key = message.get("id")
                if type(key) is not int or key not in self._pending or self._pending[key].done():
                    raise ServerError("Unexpected Codex reply ID")
                self._pending[key].set_result(message)
        except Exception as exc:
            self._error = exc if isinstance(exc, ServerError) else ServerError("Codex stream failed")
            if self._events is not None:
                self._events.put_nowait(None)
            for future in self._pending.values():
                if not future.done():
                    future.set_exception(self._error)

    async def __aexit__(self, *_):
        await self.close()

    async def close(self):
        proc = self.process
        if proc is None:
            return
        proc.stdin.close()
        for action in (None, proc.terminate, proc.kill):
            if action and proc.returncode is None:
                try:
                    action()
                except ProcessLookupError:
                    pass
            try:
                await asyncio.wait_for(proc.wait(), 2)
                break
            except asyncio.TimeoutError:
                continue
        self._reader.cancel()
        await asyncio.gather(self._reader, return_exceptions=True)
        if proc.returncode is None:
            raise ServerError("Codex App Server failed to exit")
