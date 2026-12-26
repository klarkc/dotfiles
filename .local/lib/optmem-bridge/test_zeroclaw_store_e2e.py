#!/usr/bin/env python3
"""Real ZeroClaw store call, single shared writer, deterministic local mock.

Offline test of MCP dispatch. Does not validate real model inference or production
daemon configuration. All config/state stays in a private test directory.
"""
from __future__ import annotations
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import argparse
import json
import os
import re
import secrets
import subprocess
import threading

HASH="78eafd77c8c0c4eb67fcd1468bd758500c090b0d979cc0b4eccd2f6e34a2f565"

class AgentMock(BaseHTTPRequestHandler):
    events=[]
    expected_key=secrets.token_urlsafe(24)
    search_first=False
    memory_key="workflow.remote"
    memory_text="Prefer isolated local agent staging"
    search_term="isolated local agent"
    def log_message(self,*args):pass

    def do_GET(self):
        self.send_response(200)
        self.send_header("Content-Type","application/json")
        self.end_headers()
        self.wfile.write(json.dumps({"object":"list","data":[{"id":"g4i-local-mock","object":"model"}]}).encode())

    def do_POST(self):
        n=int(self.headers.get("Content-Length","0"))
        if n>262144 or n<2:
            self.send_error(413)
            return
        try:payload=json.loads(self.rfile.read(n))
        except ValueError:
            self.send_error(400)
            return
        header=self.headers.get("Authorization","")
        AgentMock.events.append({"phase":"authorization",
            "bearer_prefix_present":header.startswith("Bearer "),
            "expected_bearer_value":header == "Bearer "+AgentMock.expected_key})
        messages=payload.get("messages") or []
        tools=[(x.get("function") or {}).get("name") for x in payload.get("tools",[]) if isinstance(x,dict)]
        if getattr(AgentMock, "wake_probe", None):
            probe, marker = AgentMock.wake_probe
            if any(x.get("role") == "user" and probe in str(x.get("content", "")) for x in messages):
                AgentMock.events.append({
                    "phase": "wake_probe",
                    "system_has_memory": any(x.get("role") == "system" and marker in str(x.get("content", "")) for x in messages),
                    "history_has_memory": any(x.get("role") != "system" and marker in str(x.get("content", "")) for x in messages),
                })

        # A local model mock must prove the MCP reader is present in the actual
        # agent's model-tool schema, not pretend a tool succeeded.
        AgentMock.events.append({"phase":"provider_request","path":self.path,
              "tool_names":tools,"message_roles":[x.get("role") for x in messages]})
        target=next((t for t in tools if t and "optmem" in t and "store" in t),None)
        search=next((t for t in tools if t and "optmem" in t and "search" in t),None)
        tool_messages=[x for x in messages if x.get("role")=="tool"]
        nap=next((t for t in tools if t and "optmem" in t and t.endswith("nap")),None)
        last=str(tool_messages[-1].get("content","")) if tool_messages else ""
        nap_flow=getattr(AgentMock,"nap_flow",None)
        if nap_flow and not tool_messages and target:
            # Upstream contract: store, receive the compression, settle it at once.
            message={"role":"assistant","content":None,"tool_calls":[
                {"id":"call_optmem_nap_store","type":"function",
                 "function":{"name":target,"arguments":json.dumps(nap_flow["store"])}}]}
            reason="tool_calls"
            AgentMock.events.append({"phase":"model_requested_tool","name":target})
        elif nap_flow and nap and 'Call optmem_nap with block "%s"'%nap_flow["block"] in last:
            message={"role":"assistant","content":None,"tool_calls":[
                {"id":"call_optmem_nap","type":"function",
                 "function":{"name":nap,"arguments":json.dumps({"block":nap_flow["block"],"line":nap_flow["line"]})}}]}
            reason="tool_calls"
            AgentMock.events.append({"phase":"model_requested_nap","name":nap})
        elif nap_flow:
            settled=("%s saved."%nap_flow["block"]) in last
            AgentMock.events.append({"phase":"nap_result_seen_by_model","settled":settled})
            message={"role":"assistant","content":"NAP_VERIFIED" if settled else "NAP_MISSING"}
            reason="stop"
        elif AgentMock.search_first and not tool_messages and search:
            message={"role":"assistant","content":None,"tool_calls":[
                {"id":"call_optmem_stage_search","type":"function",
                 "function":{"name":search,"arguments":json.dumps({"query":AgentMock.search_term})}}]}
            reason="tool_calls"
            AgentMock.events.append({"phase":"model_requested_search","name":search})
        elif target and (not tool_messages or
              (AgentMock.search_first and len(tool_messages)==1)):
            message={"role":"assistant","content":None,"tool_calls":[
                {"id":"call_optmem_stage_1","type":"function",
                 "function":{"name":target,"arguments":json.dumps({"memory_key":AgentMock.memory_key,"text":AgentMock.memory_text})}}]}
            reason="tool_calls"
            AgentMock.events.append({"phase":"model_requested_tool","name":target})
        else:
            matches=any(x.get("role")=="tool" and ("STORED #" in str(x.get("content","")) or "ALREADY_PRESENT #" in str(x.get("content","")))
                        for x in messages)
            AgentMock.events.append({"phase":"tool_result_seen_by_model","matched_STORE":matches})
            message={"role":"assistant","content":"STORE_VERIFIED" if matches else "NOT_FOUND"}
            reason="stop"
        if payload.get("stream"):
            self.send_response(200)
            self.send_header("Content-Type","text/event-stream")
            self.end_headers()
            delta={"role":"assistant"}
            if "tool_calls" in message:
                tool=message["tool_calls"][0]
                delta["tool_calls"]=[{"index":0,**tool}]
            else:delta["content"]=message["content"]
            for choice in ({"index":0,"delta":delta,"finish_reason":None},
                           {"index":0,"delta":{},"finish_reason":reason}):
                chunk={"id":"chatcmpl-g4i","object":"chat.completion.chunk","model":"g4i-local-mock",
                       "choices":[choice]}
                self.wfile.write(("data: "+json.dumps(chunk)+"\n\n").encode())
            self.wfile.write(b"data: [DONE]\n\n")
        else:
            self.send_response(200)
            self.send_header("Content-Type","application/json")
            self.end_headers()
            answer={"id":"chatcmpl-g4i","object":"chat.completion",
                    "model":"g4i-local-mock","choices":[{"index":0,"message":message,
                    "finish_reason":reason}],"usage":{"prompt_tokens":12,"completion_tokens":9,"total_tokens":21}}
            self.wfile.write(json.dumps(answer).encode())

def main():
    cli=argparse.ArgumentParser()
    cli.add_argument("--negative-no-bundle",action="store_true")
    cli.add_argument("--production",action="store_true")
    cli.add_argument("--search-first",action="store_true")
    cli.add_argument("--wake-probe",action="store_true",
                     help="Require the synthetic wake marker in the initial system context")
    cli.add_argument("--wake-unavailable",action="store_true",
                     help="Require a failed mandatory wake to stop before the provider")
    cli.add_argument("--zeroclaw",required=True,type=Path)
    cli.add_argument("--server",required=True,type=Path)
    cli.add_argument("--memory",required=True,type=Path)
    cli.add_argument("--sidecar",required=True,type=Path)
    cli.add_argument("--output",required=True,type=Path)
    args=cli.parse_args()
    if args.wake_unavailable and not args.wake_probe:
        cli.error("--wake-unavailable requires --wake-probe")
    if args.output.exists():
        raise FileExistsError("Never overwrite previous harness evidence")
    args.output.mkdir(mode=0o700)
    AgentMock.events=[]
    AgentMock.search_first=args.search_first
    if args.wake_probe:
        AgentMock.wake_probe=("Call optmem__", "Synthetic wake context for local validation")
    if args.production:
        AgentMock.memory_key="optmem.production.integration"
        AgentMock.memory_text="OptMem production on solo098 uses one shared canonical writer"
        AgentMock.search_term="OptMem production"
    server=ThreadingHTTPServer(("127.0.0.1",0),AgentMock)
    thread=threading.Thread(target=server.serve_forever,daemon=True)
    thread.start()
    try:
        config=args.output/"config"
        config.mkdir(mode=0o700)
        uri=f"http://127.0.0.1:{server.server_address[1]}/v1"
        command=json.dumps(["-B",str(args.server),"--harness","zeroclaw",
                             "--memory-dir",str(args.memory),"--sidecar",str(args.sidecar)]
                             + (["--production"] if args.production else []))
        mcp_command="/usr/bin/python3"
        if args.wake_unavailable:
            command="[]"
            mcp_command="/bin/false"
        conf=f'''schema_version=4

[providers.models.vllm.default]
base_url="{uri}"
uri="{uri}"
model="g4i-local-mock"
name="vllm"
timeout_secs=15
requires_openai_auth=false

[agents.default]
model_provider="vllm.default"
risk_profile="default"
runtime_profile="default"
mcp_bundles={json.dumps([] if args.negative_no_bundle else ["optmem_only"])}

[mcp_bundles.optmem_only]
servers=["optmem_stage"]

[risk_profiles.default]
allowed_commands=[]
auto_approve=["optmem_stage__optmem_wake","optmem_stage__optmem_recall", "optmem_stage__optmem_zoom","optmem_stage__optmem_store","optmem_stage__optmem_search"]
excluded_tools=["shell","file_write","file_edit"]

[runtime_profiles.default]
max_tool_iterations=5
max_context_tokens=8192

[memory]
backend="none"
auto_save=false

[skills]
open_skills_enabled=false

[mcp]
enabled=true
deferred_loading=false

[mcp.session_context]
enabled={str(args.wake_probe).lower()}
server="optmem_stage"
tool="optmem_wake"
arguments={{part=1}}
max_bytes=20000
required=true

[[mcp.servers]]
name="optmem_stage"
transport="stdio"
command="{mcp_command}"
args={command}
tool_timeout_secs=15
'''
        dest=config/"config.toml"
        dest.write_text(conf)
        dest.chmod(0o600)
        env=os.environ.copy()
        env["VLLM_API_KEY"]=AgentMock.expected_key
        env["ZEROCLAW_providers__models__vllm__default__api_key"]=AgentMock.expected_key
        env["ZEROCLAW_API_KEY"]=AgentMock.expected_key
        env["API_KEY"]=AgentMock.expected_key
        env["PYTHONDONTWRITEBYTECODE"]="1"
        p=subprocess.run([str(args.zeroclaw),"--verbose","--log-level","debug","--config-dir",str(config),
             "agent","--agent","default","--message",
             f"Call optmem__optmem_store with memory_key {AgentMock.memory_key} and text {AgentMock.memory_text}. Return STORE_VERIFIED only if stored or already present."],
             cwd=args.output,env=env,capture_output=True,text=True,timeout=35)
    finally:
        server.shutdown()
        server.server_close()
        thread.join(timeout=4)
    events=AgentMock.events
    output={"zero_claw_exit":p.returncode,
            "search_first":args.search_first,
            "model_requested_search":any(x["phase"]=="model_requested_search" for x in events),
            "saw_provider_request":any(x["phase"]=="provider_request" for x in events),
            "provider_tool_schema_seen":any(any("optmem" in str(n) for n in x.get("tool_names",[]))
                 for x in events if x["phase"]=="provider_request"),
            "model_requested_tool":any(x["phase"]=="model_requested_tool" for x in events),
            "actual_tool_result_returned":any(x.get("matched_STORE") is True for x in events),
            "last_stdout_contains_found": "STORE_VERIFIED" in p.stdout,
            "used_local_mock_only":True,
            "negative_no_bundle":args.negative_no_bundle,
            "expected_bearer_sent":all(v.get("expected_bearer_value") for v in events if v["phase"]=="authorization"),
            "events":events,
            "stderr_class": ("none" if p.returncode==0 else "AGENT_ERROR"),
             "no_production_services_or_native_memories_touched":not args.production,
             "production":args.production}
    out=args.output/"result.json"
    out.write_text(json.dumps(output,indent=2)+"\n")
    out.chmod(0o600)
    print(json.dumps({k:v for k,v in output.items() if k not in ("events","stderr_class")}))
    if args.wake_unavailable:
        reported="mcp.session_context" in (p.stderr+p.stdout)
        stopped=(output["zero_claw_exit"]!=0 and not output["saw_provider_request"]
                 and reported)
        print(json.dumps({"mandatory_wake_stopped_before_provider":stopped}))
        if not stopped:
            raise AssertionError("Mandatory wake failure did not stop the provider call")
        return
    if args.negative_no_bundle:
        success=output["zero_claw_exit"]==0 and not output["provider_tool_schema_seen"] and not output["model_requested_tool"]
    else:
        success=all((output["zero_claw_exit"]==0,output["provider_tool_schema_seen"],
                     output["model_requested_tool"],output["actual_tool_result_returned"],
                     output["last_stdout_contains_found"],output["expected_bearer_sent"],
                     not args.search_first or output["model_requested_search"]))
    if args.wake_probe:
        probes=[event for event in events if event.get("phase")=="wake_probe"]
        wake_present=bool(probes and probes[0]["system_has_memory"]
                          and not probes[0]["history_has_memory"])
        print(json.dumps({"native_wake_initial_system_context":wake_present}))
        success=success and wake_present
    if not success:
        raise AssertionError("Real ZeroClaw MCP integration not yet proved")

if __name__=="__main__":
    main()
