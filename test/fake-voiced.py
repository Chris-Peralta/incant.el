#!/usr/bin/env python3
"""Stand-in for incant that replays a scenario, for bridge tests.

Usage: fake-voiced.py [HELPER FLAGS] SCENARIO.json [HELPER FLAGS]
It speaks the helper's protocol, JSON-RPC framed by Content-Length, and
answers every request: initialize with its "initialize" result, shutdown
by exiting soon after, any other with null or its "replies" result.  The scenario
is a list of steps:
  {"initialize": {...}}       the initialize result, set before it is asked
  {"initialize_error": "..."} refuse initialize with this message
  {"replies": {METHOD: RESULT}} results for those requests
  {"refuse": {METHOD: MESSAGE}} refuse those requests with MESSAGE; METHOD:FIELD
                              those whose params hold FIELD
  {"refuse_once": {METHOD: CODE}} refuse the first of those with CODE
  {"delay": {METHOD: SECONDS}} answer those requests that much later
  {"emit": {"method": M, "params": P}}  send a notification
  {"phrase": {...}}           send a phrase request, its params
  {"wait_for": METHOD, "count": N}  wait until N messages of METHOD came (default 1);
                              METHOD:FIELD counts those whose params hold FIELD
  {"sleep": SECONDS}
  {"stderr": TEXT}            print a line to stderr
  {"exit": CODE}
  {"signal": NUMBER}          kill itself with that signal
Messages received are appended, one JSON object per line, to
SCENARIO.received; the client's answers have no method.
"""
import json, os, sys, threading, time

path = next(a for a in sys.argv[1:] if a.endswith(".json"))
scenario = json.load(open(path))
log = open(path + ".received", "w")
counts, cond = {}, threading.Condition()
write_lock = threading.Lock()
init = {"result": {"engineVersion": "fake", "protocolVersion": 5, "schemaVersion": 1,
                   "capabilities": {"recognizer": "fake", "dictation": False, "parseOnly": False, "extensions": ["meanings/1"]},
                   "state": {"asleep": False, "muted": False, "pushToTalk": False, "held": False, "microphone": "",
                             "approved": True, "owner": True, "sensitive": False, "focused": True}}}
replies = {}
refusals = {}
once = {}
delays = {}
next_id = [1000]

def send(msg):
    msg = dict(msg, jsonrpc="2.0")
    body = json.dumps(msg).encode()
    with write_lock:
        sys.stdout.buffer.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        sys.stdout.buffer.flush()

def read():
    length = None
    while True:
        line = sys.stdin.buffer.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        name, _, value = line.decode().partition(":")
        if name.lower() == "content-length":
            length = int(value)
    return json.loads(sys.stdin.buffer.read(length))

def reader():
    while True:
        msg = read()
        if msg is None:
            os._exit(0)
        log.write(json.dumps(msg) + "\n"); log.flush()
        method = msg.get("method")
        if method and "id" in msg:
            if method == "initialize":
                send(dict(init, id=msg["id"]))
            elif method == "shutdown":
                send({"id": msg["id"], "result": None})
                # Reads a moment more: a batch Emacs that writes to a
                # helper already gone dies of SIGPIPE.
                threading.Timer(0.1, os._exit, [0]).start()
            elif method in once:
                send({"id": msg["id"], "error": {"code": once.pop(method), "message": "refused once"}})
            elif refused := next((refusals[k] for k in [method] + ["%s:%s" % (method, f) for f in msg.get("params") or {}]
                                  if k in refusals), None):
                send({"id": msg["id"], "error": {"code": -32603, "message": refused}})
            elif method in delays:
                reply = {"id": msg["id"], "result": replies.get(method)}
                threading.Timer(delays[method], send, [reply]).start()
            else:
                send({"id": msg["id"], "result": replies.get(method)})
        with cond:
            for key in [method] + ["%s:%s" % (method, f) for f in (msg.get("params") or {}) if method]:
                counts[key] = counts.get(key, 0) + 1
            cond.notify_all()

for step in scenario:
    if "initialize" in step:
        init["result"].update(step["initialize"])
    elif "initialize_error" in step:
        init = {"error": {"code": -32004, "message": step["initialize_error"]}}
    elif "replies" in step:
        replies.update(step["replies"])
    elif "refuse" in step:
        refusals.update(step["refuse"])
    elif "refuse_once" in step:
        once.update(step["refuse_once"])
    elif "delay" in step:
        delays.update(step["delay"])

threading.Thread(target=reader, daemon=True).start()
for step in scenario:
    if "emit" in step:
        send(step["emit"])
    elif "phrase" in step:
        next_id[0] += 1
        send({"id": next_id[0], "method": "phrase", "params": step["phrase"]})
    elif "wait_for" in step:
        with cond:
            cond.wait_for(lambda: counts.get(step["wait_for"], 0) >= step.get("count", 1), timeout=10)
    elif "stderr" in step:
        print(step["stderr"], file=sys.stderr, flush=True)
    elif "sleep" in step:
        time.sleep(step["sleep"])
    elif "signal" in step:
        sys.stdout.flush()
        os.kill(os.getpid(), step["signal"])
    elif "exit" in step:
        sys.stdout.flush()
        os._exit(step["exit"])
while True:
    time.sleep(1)
