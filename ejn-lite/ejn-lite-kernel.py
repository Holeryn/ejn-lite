#!/usr/bin/env python3
"""Bridge between Emacs (ejn-lite) and a Jupyter kernel.

Emacs starts this script as a subprocess.  The script starts a kernel
with jupyter_client and translates between the Jupyter messaging
protocol and a simple protocol on stdin/stdout: one JSON object per
line, in both directions.

Requests (Emacs -> script, on stdin):

  {"op": "execute", "id": "7", "code": "print(1)"}
  {"op": "interrupt"}
  {"op": "restart"}
  {"op": "shutdown"}          (closing stdin does the same)

Events (script -> Emacs, on stdout):

  {"type": "status", "state": "starting"|"idle"|"busy"|"restarting"|"dead"}
  {"type": "running", "id": "7"}
  {"type": "output", "id": "7", "output": {...nbformat 4 output...}}
  {"type": "clear_output", "id": "7", "wait": false}
  {"type": "done", "id": "7", "status": "ok"|"error"|"aborted",
   "execution_count": 3}
  {"type": "fatal", "message": "..."}

Outputs are already in nbformat 4 form, with multiline strings split
into lines the way Jupyter saves them, so Emacs stores them as they are.

Usage: ejn-lite-kernel.py [--kernel NAME]
"""

import json
import os
import select
import signal
import sys
import time

# The protocol needs a clean stdout.  Keep a private copy of it for our
# messages and point file descriptor 1 at stderr, so that anything else
# writing to stdout (the kernel process, C libraries...) cannot corrupt
# the stream Emacs is parsing.
PROTO = os.fdopen(os.dup(1), "w", encoding="utf-8", buffering=1)
os.dup2(2, 1)
sys.stdout = sys.stderr


def emit(**event):
    """Send one event to Emacs."""
    PROTO.write(json.dumps(event, ensure_ascii=False) + "\n")
    PROTO.flush()


try:
    from queue import Empty
    from jupyter_client import KernelManager
except ImportError as err:
    emit(type="fatal",
         message="Python package missing (%s). Install it with: "
                 "pip install jupyter_client ipykernel" % err)
    sys.exit(1)


# Mime types that nbformat stores as lists of lines (see nbformat's
# split_lines); binary data such as image/png stays a single string.
SPLIT_MIMES = {"application/javascript", "image/svg+xml"}


def split_lines(text):
    return text.splitlines(True) if isinstance(text, str) else text


def to_nbformat(msg):
    """Convert an IOPub output message into an nbformat 4 output, or None."""
    kind = msg["msg_type"]
    content = msg["content"]
    if kind == "stream":
        return {"output_type": "stream", "name": content["name"],
                "text": split_lines(content["text"])}
    if kind in ("execute_result", "display_data"):
        data = {key: (split_lines(value)
                      if key.startswith("text/") or key in SPLIT_MIMES
                      else value)
                for key, value in content.get("data", {}).items()}
        out = {"output_type": kind, "data": data,
               "metadata": content.get("metadata", {})}
        if kind == "execute_result":
            out["execution_count"] = content.get("execution_count")
        return out
    if kind == "error":
        return {"output_type": "error", "ename": content["ename"],
                "evalue": content["evalue"], "traceback": content["traceback"]}
    return None


class Bridge:
    """Owns the kernel and the bookkeeping of running requests."""

    def __init__(self, kernel_name):
        self.km = KernelManager(kernel_name=kernel_name)
        self.kc = None
        # Jupyter msg_id -> {"id": our id, "reply": content or None,
        #                    "idle": bool}
        self.requests = {}
        self.dead = False

    # -- kernel lifecycle -------------------------------------------------

    def start(self):
        emit(type="status", state="starting")
        self.km.start_kernel()
        self.kc = self.km.client()
        self.kc.start_channels()
        self.kc.wait_for_ready(timeout=60)
        self.dead = False
        emit(type="status", state="idle")

    def abort_all(self):
        """Report every unfinished request as aborted."""
        for request in self.requests.values():
            emit(type="done", id=request["id"], status="aborted",
                 execution_count=None)
        self.requests.clear()

    def restart(self):
        self.abort_all()
        emit(type="status", state="restarting")
        self.km.restart_kernel(now=True)
        self.kc.wait_for_ready(timeout=60)
        self.dead = False
        emit(type="status", state="idle")

    def shutdown(self):
        try:
            if self.kc:
                self.kc.stop_channels()
            self.km.shutdown_kernel(now=True)
        except Exception:
            pass

    # -- requests from Emacs ----------------------------------------------

    def handle_request(self, request):
        op = request.get("op")
        if op == "execute":
            msg_id = self.kc.execute(request["code"], store_history=True,
                                     allow_stdin=False, stop_on_error=True)
            self.requests[msg_id] = {"id": request["id"], "reply": None,
                                     "idle": False}
        elif op == "interrupt":
            self.km.interrupt_kernel()
        elif op == "restart":
            self.restart()
        elif op == "shutdown":
            raise SystemExit(0)

    # -- messages from the kernel -----------------------------------------

    def finish_if_done(self, msg_id):
        """A request is done once we have its reply AND the kernel went
        idle for it: only then are all its outputs guaranteed to be in."""
        request = self.requests.get(msg_id)
        if request and request["reply"] is not None and request["idle"]:
            reply = request["reply"]
            emit(type="done", id=request["id"],
                 status=reply.get("status", "ok"),
                 execution_count=reply.get("execution_count"))
            del self.requests[msg_id]

    def handle_iopub(self, msg):
        parent = msg.get("parent_header", {}).get("msg_id")
        request = self.requests.get(parent)
        kind = msg["msg_type"]
        if kind == "status":
            state = msg["content"]["execution_state"]
            if state in ("busy", "idle"):
                emit(type="status", state=state)
            if request and state == "busy":
                emit(type="running", id=request["id"])
            if request and state == "idle":
                request["idle"] = True
                self.finish_if_done(parent)
        elif request is None:
            return                  # output of something we did not send
        elif kind == "clear_output":
            emit(type="clear_output", id=request["id"],
                 wait=msg["content"].get("wait", False))
        else:
            output = to_nbformat(msg)
            if output is not None:
                emit(type="output", id=request["id"], output=output)

    def handle_shell(self, msg):
        parent = msg.get("parent_header", {}).get("msg_id")
        if msg["msg_type"] == "execute_reply" and parent in self.requests:
            self.requests[parent]["reply"] = msg["content"]
            self.finish_if_done(parent)

    def drain(self, channel, handler):
        while True:
            try:
                msg = channel.get_msg(timeout=0)
            except Empty:
                return
            handler(msg)

    # -- main loop ----------------------------------------------------------

    def run(self):
        """Single-threaded loop: zmq sockets must not be shared between
        threads, so stdin and the kernel channels are polled in turn."""
        stdin = sys.stdin.fileno()
        pending = b""
        last_check = time.monotonic()
        while True:
            ready, _, _ = select.select([stdin], [], [], 0.05)
            if ready:
                chunk = os.read(stdin, 65536)
                if not chunk:
                    return          # Emacs closed the pipe
                pending += chunk
                while b"\n" in pending:
                    line, pending = pending.split(b"\n", 1)
                    if line.strip():
                        self.handle_request(json.loads(line))
            self.drain(self.kc.iopub_channel, self.handle_iopub)
            self.drain(self.kc.shell_channel, self.handle_shell)
            now = time.monotonic()
            if now - last_check > 1.0:
                last_check = now
                if not self.dead and not self.km.is_alive():
                    self.dead = True
                    self.abort_all()
                    emit(type="status", state="dead")


def main():
    kernel_name = "python3"
    if "--kernel" in sys.argv:
        kernel_name = sys.argv[sys.argv.index("--kernel") + 1]
    bridge = Bridge(kernel_name)

    def on_signal(_signum, _frame):
        bridge.shutdown()
        os._exit(0)

    signal.signal(signal.SIGTERM, on_signal)
    signal.signal(signal.SIGHUP, on_signal)
    # Interrupts are for the kernel, not for us.
    signal.signal(signal.SIGINT, signal.SIG_IGN)

    try:
        bridge.start()
    except Exception as err:
        emit(type="fatal", message="Cannot start kernel %r: %s"
             % (kernel_name, err))
        bridge.shutdown()
        sys.exit(1)
    try:
        bridge.run()
    except SystemExit:
        pass
    finally:
        bridge.shutdown()


if __name__ == "__main__":
    main()
