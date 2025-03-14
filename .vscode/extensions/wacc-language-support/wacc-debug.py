#!/usr/bin/env python3
import sys
import json

def send_message(msg):
    """Send a JSON message to VSCode."""
    msg_str = json.dumps(msg)
    sys.stdout.write(f"Content-Length: {len(msg_str)}\r\n\r\n{msg_str}")
    sys.stdout.flush()

def receive_message():
    """Receive a JSON message from VSCode."""
    line = sys.stdin.readline().strip()
    if line.startswith("Content-Length:"):
        length = int(line.split(": ")[1])
        sys.stdin.readline()  # Empty line
        return json.loads(sys.stdin.read(length))

while True:
    request = receive_message()
    if request["command"] == "initialize":
        send_message({"type": "response", "request_seq": request["seq"], "success": True})
    elif request["command"] == "setBreakpoints":
        send_message({"type": "response", "request_seq": request["seq"], "success": True, "body": {"breakpoints": []}})
    elif request["command"] == "launch":
        program = request["arguments"]["program"]
        send_message({"type": "event", "event": "output", "body": {"output": f"Running {program}\n"}})
    elif request["command"] == "disconnect":
        send_message({"type": "event", "event": "exited", "body": {"exitCode": 0}})
        break
