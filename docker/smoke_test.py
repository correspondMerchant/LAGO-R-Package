"""Start the MCP server image over stdio and check that it answers.

It sends initialize, then tools/list, then load_data on a small data set,
then one optimize call by its dataset_id with the plot, then a sweep of
that result by its result_id, and checks the answers. It uses only the standard library, so it runs
anywhere Python 3 and docker are installed:

    python3 docker/smoke_test.py lagotrials-mcp:dev
"""
import json
import subprocess
import sys

IMAGE = sys.argv[1] if len(sys.argv) > 1 else "lagotrials-mcp:dev"
EXPECTED = {
    "load_data", "describe_data", "suggest_settings", "check_settings", "optimize", "sensitivity", "budget",
    "sensitivity_from_result", "budget_from_result",
}

records = [{"x": x / 10, "y": 2 + 3 * x / 10 + 0.8 * (x % 3 - 1)} for x in range(30)]
messages = [
    {"jsonrpc": "2.0", "id": 1, "method": "initialize", "params": {
        "protocolVersion": "2025-06-18", "capabilities": {},
        "clientInfo": {"name": "smoke-test", "version": "1"}}},
    {"jsonrpc": "2.0", "method": "notifications/initialized"},
    {"jsonrpc": "2.0", "id": 2, "method": "tools/list"},
    {"jsonrpc": "2.0", "id": 3, "method": "tools/call", "params": {"name": "load_data", "arguments": {
        "data_records": records}}},
    # the help pages and the example datasets, which the image must hold
    {"jsonrpc": "2.0", "id": 6, "method": "resources/read", "params": {"uri": "lago://help/lago_optimization"}},
    {"jsonrpc": "2.0", "id": 7, "method": "tools/call", "params": {"name": "load_data", "arguments": {
        "example": "BB_data"}}},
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
    if message.get("id") == 3:
        dataset_id = json.loads(answers[3]["result"]["content"][0]["text"])["dataset_id"]
        messages.append({"jsonrpc": "2.0", "id": 4, "method": "tools/call", "params": {"name": "optimize", "arguments": {
            "dataset_id": dataset_id, "outcome_name": "y", "outcome_type": "continuous",
            "intervention_components": ["x"], "intervention_lower_bounds": [0.0],
            "intervention_upper_bounds": [3.0], "cost_list_of_vectors": [[0.0, 1.0]],
            "outcome_goal": 8.0, "include_plot": True}}})
    if message.get("id") == 4:
        result_id = json.loads(answers[4]["result"]["content"][0]["text"])["result_id"]
        messages.append({"jsonrpc": "2.0", "id": 5, "method": "tools/call", "params": {
            "name": "sensitivity_from_result", "arguments": {
                "result_id": result_id, "parameter": "outcome_goal", "values": [7.0, 8.0]}}})
proc.stdin.close()
proc.wait(timeout=60)

assert answers[1]["result"]["serverInfo"]["name"], answers[1]
tools = {t["name"] for t in answers[2]["result"]["tools"]}
assert tools == EXPECTED, tools
call = answers[4]["result"]
assert not call.get("isError"), call
payload = json.loads(call["content"][0]["text"])
image = next(c for c in call["content"] if c["type"] == "image")
assert image["mimeType"] == "image/png" and len(image["data"]) > 1000, image["mimeType"]
assert abs(payload["est_outcome_goal"] - 8.0) < 1e-3, payload
assert payload["summary"].startswith("The cheapest intervention"), payload
# a result that succeeds comes as structured content too
assert call["structuredContent"]["result_id"] == payload["result_id"], call["structuredContent"]
swept = answers[5]["result"]
assert not swept.get("isError"), swept
runs = swept["structuredContent"]["runs"]
assert [r["status"] for r in runs] == ["ok", "ok"], runs
help_text = answers[6]["result"]["contents"][0]["text"]
assert "Usage:" in help_text, help_text[:200]
example = answers[7]["result"]
assert not example.get("isError") and example["structuredContent"]["n_rows"] == 6124, example
print("smoke test passed:", sorted(tools), "rec_int", payload["rec_int"], "runs", len(runs))
