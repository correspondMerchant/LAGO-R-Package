"""Start the MCP server image over stdio and check that it answers.

It sends initialize, then tools/list, then one optimize call on a small data
set, and checks the answers. It uses only the standard library, so it runs
anywhere Python 3 and docker are installed:

    python3 docker/smoke_test.py lagotrials-mcp:dev
"""
import json
import subprocess
import sys

IMAGE = sys.argv[1] if len(sys.argv) > 1 else "lagotrials-mcp:dev"
EXPECTED = {"describe_data", "suggest_settings", "check_settings", "optimize", "sensitivity", "budget"}

records = [{"x": x / 10, "y": 2 + 3 * x / 10 + (0.1 if x % 2 else -0.1)} for x in range(30)]
messages = [
    {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
        "protocolVersion": "2025-06-18", "capabilities": {},
        "clientInfo": {"name": "smoke-test", "version": "1"}}},
    {"jsonrpc": "2.0", "method": "notifications/initialized"},
    {"jsonrpc": "2.0", "id": 2, "method": "tools/list"},
    {"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "optimize", "arguments": {
        "data_records": records, "outcome_name": "y", "outcome_type": "continuous",
        "intervention_components": ["x"], "intervention_lower_bounds": [0.0],
        "intervention_upper_bounds": [3.0], "cost_list_of_vectors": [[0.0, 1.0]],
        "outcome_goal": 5.0}}},
]

proc = subprocess.Popen(
    ["docker", "run", "-i", "--rm", "--network", "none", IMAGE],
    stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True,
)
answers = {}
for message in messages:
    proc.stdin.write(json.dumps(message) + "\n")
    proc.stdin.flush()
    if "id" in message:
        while True:
            line = proc.stdout.readline()
            if not line:
                sys.exit(f"the server stopped before answering request {message['id']}")
            reply = json.loads(line)
            if reply.get("id") == message["id"]:
                answers[message["id"]] = reply
                break
proc.stdin.close()
proc.wait(timeout=60)

assert answers[1]["result"]["serverInfo"]["name"], answers[1]
tools = {t["name"] for t in answers[2]["result"]["tools"]}
assert tools == EXPECTED, tools
call = answers[3]["result"]
assert not call.get("isError"), call
payload = json.loads(call["content"][0]["text"])
assert abs(payload["est_outcome_goal"] - 5.0) < 1e-3, payload
assert payload["summary"].startswith("The cheapest intervention"), payload
print("smoke test passed:", sorted(tools), "rec_int", payload["rec_int"])
