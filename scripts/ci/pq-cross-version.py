#!/usr/bin/env python3

import base64
import hashlib
import itertools
import json
import os
import re
import socket
import sqlite3
import subprocess
import sys
import threading
import time
import traceback
from typing import Callable

from websockets.sync.client import connect

MESSAGES = 12
WAIT = 120
CHAT_PQ = ("pqSupport", "pqEncryption", "pqSndEnabled", "pqRcvEnabled")
PQ_ON = ((True,) * len(CHAT_PQ), (True,) * 5)
RCV_DIRS = ("directRcv", "groupRcv", "channelRcv")

if len(sys.argv) != 5:
    sys.exit("usage: scripts/ci/pq-cross-version.py <old CLI> <new CLI> <smp-server> <work dir>")
clis = {"old": sys.argv[1], "new": sys.argv[2]}
server, work = sys.argv[3], sys.argv[4]
ports = itertools.count(5300)


class Failure(Exception):
    pass


def log(*args: object) -> None:
    print(time.strftime("%H:%M:%S"), *args, flush=True)


def other(version: str) -> str:
    return "new" if version == "old" else "old"


def wait_port(port: int, proc: subprocess.Popen, secs: int = 60) -> None:
    deadline = time.time() + secs
    while time.time() < deadline:
        if proc.poll() is not None:
            raise Failure(f"the process for port {port} exited with code {proc.returncode}")
        with socket.socket() as s:
            if s.connect_ex(("127.0.0.1", port)) == 0:
                return
        time.sleep(0.5)
    raise Failure(f"nothing listens on port {port} after {secs} s")


def start_server() -> tuple[subprocess.Popen, str]:
    env = dict(os.environ, SMP_SERVER_CFG_PATH=f"{work}/smp/cfg", SMP_SERVER_LOG_PATH=f"{work}/smp/log")
    init = [server, "init", "--yes", "--no-password", "--ip", "127.0.0.1", "--source-code", "--disable-web"]
    subprocess.run(init, env=env, check=True, stdout=subprocess.DEVNULL)
    with open(f"{work}/smp/cfg/fingerprint") as f:
        fingerprint = f.read().strip()
    ini_path = f"{work}/smp/cfg/smp-server.ini"
    with open(ini_path) as f:
        ini = f.read()
    ini = re.sub(r"^host = .*$", "host = 127.0.0.1", ini, flags=re.M)
    ini = re.sub(r"^port = .*$", "port = 5223", ini, flags=re.M)
    with open(ini_path, "w") as f:
        f.write(ini)
    out = open(f"{work}/smp-server.log", "w")
    proc = subprocess.Popen([server, "start"], env=env, stdout=out, stderr=subprocess.STDOUT)
    wait_port(5223, proc)
    return proc, f"smp://{fingerprint}@127.0.0.1:5223"


class Chat:
    def __init__(self, scenario: str, role: str, version: str, smp: str, relay: bool) -> None:
        self.role, self.version = role, version
        self.label = f"{scenario}-{role}-{version}"
        self.msgs: list[dict] = []
        self.cond = threading.Condition()
        self.corr = 0
        self.ws = None
        self.port = next(ports)
        os.makedirs(f"{work}/{self.label}", exist_ok=True)
        args = [clis[version], "-d", f"{work}/{self.label}/db", "-s", smp, "--smp-proxy", "never"]
        args += ["--user-display-name", role, "-p", str(self.port)]
        if relay:
            args += ["--relay", "--headless"]
        out = open(f"{work}/{self.label}.log", "w")
        self.proc = subprocess.Popen(args, stdout=out, stderr=subprocess.STDOUT, stdin=subprocess.DEVNULL)
        self.trace = open(f"{work}/{self.label}.jsonl", "w")

    def start(self) -> None:
        wait_port(self.port, self.proc)
        self.ws = connect(f"ws://127.0.0.1:{self.port}", max_size=None)
        threading.Thread(target=self.read, daemon=True).start()
        self.user_id = self.cmd("/u", "activeUser")["user"]["userId"]

    def read(self) -> None:
        try:
            for raw in self.ws:
                self.trace.write(f"{raw}\n")
                msg = json.loads(raw)
                with self.cond:
                    self.msgs.append(msg)
                    self.cond.notify_all()
        except Exception:
            pass

    def take(self, match: Callable[[dict], bool], secs: int, what: str) -> dict:
        deadline = time.time() + secs
        with self.cond:
            while True:
                for i, msg in enumerate(self.msgs):
                    if match(msg):
                        return self.msgs.pop(i)
                if self.proc.poll() is not None:
                    raise Failure(f"{self.label} exited with code {self.proc.returncode}, waiting for {what}")
                left = deadline - time.time()
                if left <= 0:
                    raise Failure(f"{self.label}: no {what} in {secs} s")
                self.cond.wait(min(left, 1))

    def cmd(self, command: str, expected: str, secs: int = WAIT) -> dict:
        self.corr += 1
        corr = str(self.corr)
        log(self.label, ">", command[:160])
        self.ws.send(json.dumps({"corrId": corr, "cmd": command}))
        resp = self.take(lambda m: m.get("corrId") == corr, secs, f"the response to {command[:60]}")["resp"]
        if resp.get("type") != expected:
            raise Failure(f"{self.label}: {command[:60]}: expected {expected}, got {json.dumps(resp)[:2000]}")
        return resp

    def event(self, kind: str, match: Callable[[dict], bool] = lambda e: True, secs: int = WAIT) -> dict:
        def matches(m: dict) -> bool:
            return m.get("corrId") is None and m["resp"].get("type") == kind and match(m["resp"])

        resp = self.take(matches, secs, f"{kind} event")["resp"]
        log(self.label, "event", kind)
        return resp

    def errors(self) -> list[str]:
        with self.cond:
            return [json.dumps(m["resp"])[:600] for m in self.msgs if m["resp"].get("type") in ("chatError", "chatErrors")]

    def stop(self) -> None:
        if self.ws:
            self.ws.close()
        self.proc.terminate()
        try:
            self.proc.wait(30)
        except subprocess.TimeoutExpired:
            self.proc.kill()
        self.trace.close()


class Scenario:
    def __init__(self, number: int, smp: str) -> None:
        self.name = f"s{number}"
        self.smp = smp
        self.chats: list[Chat] = []
        self.lines: list[str] = []
        self.title = ""

    def begin(self, title: str) -> None:
        self.title = title
        log(self.name, "start:", title)

    def chat(self, role: str, version: str, relay: bool = False) -> Chat:
        c = Chat(self.name, role, version, self.smp, relay)
        self.chats.append(c)
        c.start()
        return c

    def record(self, line: str) -> None:
        log(self.name, line)
        self.lines.append(line)


def pq_str(status: tuple[tuple, tuple]) -> str:
    chat, (support, snd, rcv, kem, kems) = status
    fields = " ".join(f"{k}={json.dumps(v)}" for k, v in zip(CHAT_PQ, chat))
    steps = f"KEM in the last ratchet steps (rcSndKEM, rcRcvKEM): {json.dumps(snd)}, {json.dumps(rcv)}"
    keys = f"rcKEM: {'present' if kem else 'absent'}, rcKEM.rcKEMs: {'present' if kems else 'absent'}"
    return f"{fields}; ratchet: rcSupportKEM={json.dumps(support)}, {steps}, {keys}"


def conn_pq(c: Chat, conn: dict | None) -> tuple[tuple, tuple]:
    if conn is None:
        raise Failure(f"{c.label}: the connection is missing")
    agent_conn_id = base64.urlsafe_b64decode(conn["agentConnId"])
    db = sqlite3.connect(f"file:{work}/{c.label}/db_agent.db?mode=ro", uri=True, timeout=30)
    try:
        row = db.execute("SELECT ratchet_state FROM ratchets WHERE conn_id = ?", (agent_conn_id,)).fetchone()
    finally:
        db.close()
    if row is None:
        raise Failure(f"{c.label}: no ratchet of the connection {conn['agentConnId']}")
    ratchet = json.loads(row[0])
    kem = ratchet.get("rcKEM")
    kem_flags = (kem is not None, kem is not None and kem.get("rcKEMs") is not None)
    return tuple(conn.get(k) for k in CHAT_PQ), (ratchet.get("rcSupportKEM"), ratchet.get("rcSndKEM"), ratchet.get("rcRcvKEM"), *kem_flags)


def contact_pq(c: Chat, contact_id: int) -> tuple[tuple, tuple]:
    return conn_pq(c, c.cmd(f"/_info @{contact_id}", "contactInfo")["contact"].get("activeConn"))


def member_pq(c: Chat, group_id: int, member_id: int) -> tuple[tuple, tuple]:
    return conn_pq(c, c.cmd(f"/_info #{group_id} {member_id}", "groupMemberInfo")["member"].get("activeConn"))


def member_named(name: str) -> Callable[[dict], bool]:
    return lambda e: e["member"]["memberProfile"]["displayName"] == name


def received(text: str) -> Callable[[dict], bool]:
    def match(e: dict) -> bool:
        items = [aci["chatItem"] for aci in e.get("chatItems", [])]
        return any(ci["chatDir"]["type"] in RCV_DIRS and ci["content"].get("msgContent", {}).get("text") == text for ci in items)

    return match


def exchange(s: Scenario, a: Chat, a_to_b: str, b: Chat, b_to_a: str, after: Callable[[int], None] | None = None) -> None:
    for n in range(1, MESSAGES + 1):
        sender, ref, receiver = (a, a_to_b, b) if n % 2 else (b, b_to_a, a)
        text = f"{s.name} message {n} from {sender.role} {sender.version}"
        sender.cmd(f"{ref} {text}", "newChatItems")
        receiver.event("newChatItems", received(text))
        if after:
            after(n)
    s.record(f"{MESSAGES} messages delivered, alternating, {MESSAGES // 2} from each side")


def direct_pq(s: Scenario, a: Chat, ca: dict, b: Chat, cb: dict, max_first: int) -> None:
    def status() -> tuple[tuple[tuple, tuple], tuple[tuple, tuple]]:
        return contact_pq(a, ca["contactId"]), contact_pq(b, cb["contactId"])

    def record(when: str, st: tuple[tuple[tuple, tuple], tuple[tuple, tuple]]) -> None:
        s.record(f"{when}: {a.role} {a.version}: {pq_str(st[0])}")
        s.record(f"{when}: {b.role} {b.version}: {pq_str(st[1])}")

    record("after connection", status())
    history: list[tuple[int, tuple[tuple[tuple, tuple], tuple[tuple, tuple]]]] = []
    exchange(s, a, f"@{ca['localDisplayName']}", b, f"@{cb['localDisplayName']}", lambda n: history.append((n, status())))
    record(f"after message {MESSAGES}", history[-1][1])
    on = [n for n, st in history if st == (PQ_ON, PQ_ON)]
    if not on:
        raise Failure("post-quantum encryption is not on for both sides after any message")
    first = on[0]
    if on != list(range(first, MESSAGES + 1)):
        raise Failure(f"post-quantum encryption is on for both sides after messages {on} only")
    s.record(f"post-quantum encryption on both sides, in the chat and in both ratchets, after each of messages {first} to {MESSAGES}")
    if first > max_first:
        raise Failure(f"post-quantum encryption is on for both sides from message {first}, required from message {max_first}")


def hop_pq(s: Scenario, a: Chat, a_ref: tuple[int, int], b: Chat, b_ref: tuple[int, int]) -> None:
    pa, pb = member_pq(a, *a_ref), member_pq(b, *b_ref)
    s.record(f"{a.role} {a.version} to {b.role} {b.version}: {a.role}: {pq_str(pa)}")
    s.record(f"{a.role} {a.version} to {b.role} {b.version}: {b.role}: {pq_str(pb)}")
    kem = any(pa[1][1:3]) or any(pb[1][1:3])
    s.record(f"{a.role} {a.version} to {b.role} {b.version}: KEM in the last ratchet steps of either side: {'yes' if kem else 'no'}")


def one_time_link(s: Scenario, creator: str) -> None:
    s.begin(f"one-time link, created by {creator}, joined by {other(creator)}")
    a, b = s.chat("inviter", creator), s.chat("joiner", other(creator))
    link = a.cmd(f"/_connect {a.user_id}", "invitation")["connLinkInvitation"]["connShortLink"]
    b.cmd(f"/c {link}", "sentConfirmation")
    ca, cb = a.event("contactConnected")["contact"], b.event("contactConnected")["contact"]
    direct_pq(s, a, ca, b, cb, 2)


def contact_address(s: Scenario, creator: str) -> None:
    s.begin(f"contact address, created by {creator}, joined by {other(creator)}")
    a, b = s.chat("owner", creator), s.chat("requester", other(creator))
    link = a.cmd(f"/_address {a.user_id}", "userContactLinkCreated")["connLinkContact"]["connShortLink"]
    b.cmd(f"/c {link}", "sentInvitation")
    request = a.event("receivedContactRequest")["contactRequest"]
    a.cmd(f"/_accept {request['contactRequestId']}", "acceptingContactRequest")
    ca, cb = a.event("contactConnected")["contact"], b.event("contactConnected")["contact"]
    direct_pq(s, a, ca, b, cb, 3)


def group_link(s: Scenario, creator: str) -> None:
    join_group_link(s, creator, False)


def group_link_prepared(s: Scenario, creator: str) -> None:
    join_group_link(s, creator, True)


def join_group_link(s: Scenario, creator: str, prepared: bool) -> None:
    join = "the prepared group" if prepared else "/c"
    s.begin(f"group link, created by {creator}, joined by {other(creator)} with {join}")
    a, b = s.chat("host", creator), s.chat("member", other(creator))
    ga = a.cmd("/g team", "groupCreated")["groupInfo"]
    link = a.cmd(f"/_create link #{ga['groupId']}", "groupLinkCreated")["groupLink"]["connLinkContact"]["connShortLink"]
    if prepared:
        plan = b.cmd(f"/_connect plan {b.user_id} {link}", "connectionPlan")
        lp = plan["connectionPlan"]["groupLinkPlan"]
        if lp["type"] != "ok":
            raise Failure(f"group link plan: {json.dumps(lp)[:600]}")
        direct = "on" if (lp.get("groupSLinkInfo_") or {}).get("direct", True) else "off"
        cl = plan["connLink"]
        prepare = f"/_prepare group {b.user_id} {cl['connFullLink']} {cl['connShortLink']} direct={direct} {json.dumps(lp['groupSLinkData_'])}"
        gid = b.cmd(prepare, "newPreparedChat")["chat"]["chatInfo"]["groupInfo"]["groupId"]
        b.cmd(f"/_connect group #{gid} incognito=off", "startedConnectionToGroup")
    else:
        b.cmd(f"/c {link}", "sentInvitation")
    ma = a.event("joinedGroupMember", member_named(b.role))["member"]
    joined = b.event("userJoinedGroup")
    gb, hb = joined["groupInfo"], joined["hostMember"]
    exchange(s, a, f"#{ga['localDisplayName']}", b, f"#{gb['localDisplayName']}")
    hop_pq(s, a, (ga["groupId"], ma["groupMemberId"]), b, (gb["groupId"], hb["groupMemberId"]))


def channel_link(s: Scenario, creator: str) -> None:
    s.begin(f"channel link, created by {creator}, relay {other(creator)}, subscriber {creator}")
    owner, relay, sub = s.chat("owner", creator), s.chat("relay", other(creator), relay=True), s.chat("subscriber", creator)
    relay_link = relay.cmd("/sa", "userContactLink")["contactLink"]["connLinkContact"]["connShortLink"]
    owner.cmd(f"/relays name=relay {relay_link}", "cmdOk")
    groups = owner.cmd("/relays", "userServers")["userServers"]
    relay_ids = [r["chatRelayId"] for g in groups for r in g["chatRelays"] if r["enabled"] and not r["preset"] and not r["deleted"]]
    if len(relay_ids) != 1:
        raise Failure(f"expected one chat relay of the owner, got {relay_ids}")
    go = owner.cmd(f"/public group relays={relay_ids[0]} #team", "publicGroupCreated")["groupInfo"]

    def relays_active(e: dict) -> bool:
        return e["relaysChanged"] and len(e["groupRelays"]) == 1 and e["groupRelays"][0]["relayStatus"] == "active"

    relay_member_id = owner.event("groupLinkDataUpdated", relays_active)["groupRelays"][0]["groupMemberId"]
    relay_joined = relay.event("userJoinedGroup")
    gr, owner_member_id = relay_joined["groupInfo"]["groupId"], relay_joined["hostMember"]["groupMemberId"]
    link = owner.cmd(f"/show link #{go['localDisplayName']}", "groupLink")["groupLink"]["connLinkContact"]["connShortLink"]
    sub.cmd(f"/c {link}", "startedConnectionToGroup")
    sub_joined = sub.event("userJoinedGroup")
    gs, sub_relay_id = sub_joined["groupInfo"], sub_joined["hostMember"]["groupMemberId"]
    relay_sub_id = relay.event("joinedGroupMember", member_named(sub.role))["member"]["groupMemberId"]
    sub_name = owner.event("joinedGroupMemberConnecting", member_named(sub.role))["member"]["localDisplayName"]
    owner.cmd(f"/mr #{go['localDisplayName']} {sub_name} member", "membersRoleUser")
    sub.event("memberRole", lambda e: e["toRole"] == "member")
    exchange(s, owner, f"#{go['localDisplayName']}", sub, f"#{gs['localDisplayName']}")
    hop_pq(s, owner, (go["groupId"], relay_member_id), relay, (gr, owner_member_id))
    hop_pq(s, relay, (gr, relay_sub_id), sub, (gs["groupId"], sub_relay_id))


def run(number: int, smp: str, kind: Callable[[Scenario, str], None], creator: str) -> tuple[bool, str, list[str]]:
    s = Scenario(number, smp)
    try:
        kind(s, creator)
        ok = True
    except Exception as e:
        ok = False
        s.record(f"error: {e}")
        traceback.print_exc(file=sys.stdout)
    for c in s.chats:
        for err in c.errors():
            s.record(f"{c.role} {c.version} chat error event: {err}")
        c.stop()
    return ok, f"{s.name} {s.title}", s.lines


def sha256(path: str) -> str:
    with open(path, "rb") as f:
        return hashlib.sha256(f.read()).hexdigest()


os.makedirs(work, exist_ok=True)
binaries = []
for version, cli in clis.items():
    out = subprocess.run([cli, "--version"], capture_output=True, text=True, check=True).stdout.splitlines()[0]
    binaries.append(f"{version} CLI: {out}, sha256 {sha256(cli)}")
srv_version = subprocess.run([server, "--version"], capture_output=True, text=True, check=True).stdout.strip()
binaries.append(f"SMP server: {srv_version}, sha256 {sha256(server)}")
for line in binaries:
    log(line)
srv, smp = start_server()
results = []
try:
    kinds = [one_time_link, contact_address, group_link, channel_link, group_link_prepared]
    for number, (kind, creator) in enumerate(itertools.product(kinds, ("old", "new")), start=1):
        results.append(run(number, smp, kind, creator))
finally:
    srv.terminate()
print("\nResults:", flush=True)
for line in binaries:
    print(line)
for ok, title, lines in results:
    print(f"{'PASS' if ok else 'FAIL'} {title}")
    for line in lines:
        print(f"  {line}")
passed = sum(ok for ok, _, _ in results)
print(f"{passed} of {len(results)} scenarios passed")
sys.exit(0 if passed == len(results) else 1)
