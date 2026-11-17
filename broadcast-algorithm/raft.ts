// https://www.youtube.com/watch?v=uXEYuDwm7e4&list=PLeKd45zvjcDFUEv_ohr_HdUFe97RItdiB&index=18

let nodeIdCounter = 0;

type Role = "follower" | "candidate" | "leader";

type Message = string;

type Log = {
  message: Message;
  term: number;
};

type VoteRequest = {
  nodeId: NodeInstance["nodeId"];
  currentTerm: number;
  logLength: number;
  lastTerm: number;
};

type VoteResponse = {
  voterId: NodeInstance["nodeId"];
  forNodeId: NodeInstance["nodeId"];
  term: number;
  granted: boolean;
};

const ELECTION_TIMEOUT_MS = 300;

// Pattern is a bit weird because I wanna control it from the test suite.
// for example message channel might want to drop some messages.
abstract class MessageChannel {
  protected _listeners: Map<NodeInstance["nodeId"], NodeInstance> = new Map();
  public add(i: NodeInstance) {
    this._listeners.set(i.nodeId, i);
  }
  public abstract publishVoteRequest(message: VoteRequest): void;

  public abstract publishVoteResponse(message: VoteResponse): void;
  public get size() {
    return this._listeners.size;
  }

  public forEachListener(cb: (n: NodeInstance) => void) {
    this._listeners.forEach(cb);
  }
}

// all methods async to simulate network.
class NodeInstance {
  nodeId = nodeIdCounter++;
  cluster: NodeInstance[] = [];
  electionTimeoutId: NodeJS.Timeout | null = null;

  currentTerm = 0;
  votedFor: NodeInstance["nodeId"] | null = null;
  currentRole: Role = "follower";
  votesReceived = new Set<NodeInstance["nodeId"]>();
  sentLength: Record<NodeInstance["nodeId"], number> = {};
  ackedLength: Record<NodeInstance["nodeId"], number> = {};
  currentLeader: NodeInstance["nodeId"] | null = null;
  logs: Log[] = [];
  commitLength = 0;
  messageChannel: MessageChannel;

  public constructor(messageChannel: MessageChannel) {
    this.messageChannel = messageChannel;
    this.messageChannel.add(this);
  }

  // called when recover from crash or when election times out.
  async onStateReset() {
    this.currentRole = "follower";
    this.currentLeader = null;
    this.votesReceived = new Set();
    this.sentLength = {};
    this.ackedLength = {};
  }

  // when leader has failed or when election times out.
  async onNextTerm() {
    this.currentTerm++;
    this.currentRole = "candidate";
    this.votedFor = this.nodeId;
    this.votesReceived.add(this.nodeId);

    const message: VoteRequest = {
      nodeId: this.nodeId,
      currentTerm: this.currentTerm,
      logLength: this.logs.length,
      // grabs the last term from the log
      // this is separate from currentTerm because lastTerm keeps track of last commited log term.
      // a term might be empty so the two numbers can drift apart.
      lastTerm: this.logs.at(-1)?.term ?? 0,
    };
    this.messageChannel.publishVoteRequest(message);
    this.electionTimeoutId = setTimeout(() => {
      this.onStateReset();
      if (this.electionTimeoutId) {
        clearTimeout(this.electionTimeoutId);
        this.electionTimeoutId = null;
      }
    }, ELECTION_TIMEOUT_MS);
  }

  // called by a candidate.
  public async onVoteRequestReceived(message: VoteRequest) {
    if (message.nodeId === this.nodeId) return;

    // if we are behind, there is already a new on-going term. We cannot
    // realistically become a leader now. Fallback to being a follower
    const weAreBehind = message.currentTerm > this.currentTerm;
    if (weAreBehind) {
      this.currentTerm = message.currentTerm;
      this.currentRole = "follower";
      this.votedFor = null;
    }

    // whether it is ok to accept the message.
    // accept only if the logs of the message sender truly is longer
    // than this node's logs.
    //
    // This prevents a candidate with an outdated log from becoming a leader.
    // For example, if the network was partitioned and this candidate was operating
    // in a vacuum, when the network is back, the out-dated candidate, will have fewer logs.
    //
    // It cannot be in a term greater than this node since that check is done above.
    const selfLastTerm = this.logs.at(-1)?.term ?? 0;
    const logOk =
      message.lastTerm > selfLastTerm ||
      (message.lastTerm === selfLastTerm &&
        message.logLength >= this.logs.length);

    const sameTerm = message.currentTerm === this.currentTerm;
    const hasNotYetVotedOrVotedForSameNode = [
      null,
      undefined,
      message.nodeId,
    ].includes(this.votedFor);
    const ok = logOk && sameTerm && hasNotYetVotedOrVotedForSameNode;
    this.messageChannel.publishVoteResponse({
      granted: ok,
      term: this.currentTerm,
      forNodeId: message.nodeId,
      voterId: this.nodeId,
    });
  }

  public onVoteResponseReceived(response: VoteResponse): void {
    if (response.forNodeId !== this.nodeId) return;

    if (
      this.currentRole === "candidate" &&
      this.currentTerm === response.term &&
      response.granted
    ) {
      this.votesReceived.add(response.voterId);
      const quorum = Math.floor(this.messageChannel.size / 2) + 1;
      const quorumReached = this.votesReceived.size >= quorum;
      if (quorumReached) {
        this.currentRole = "leader";
        this.currentLeader = this.nodeId;
        this._cancelElectionTimer();
        this.messageChannel.forEachListener((n) => {
          this.sentLength[n.nodeId] = this.logs.length;
          // no acknowledgement yet, but
          this.ackedLength[n.nodeId] = 0;
          this.replicateLog(n.nodeId);
        });
      }
    }

    // whoopsie, we are behind again
    if (response.term > this.currentTerm) {
      this.currentTerm = response.term;
      this.currentRole = "follower";
      this.votedFor = null;
      this._cancelElectionTimer();
    }

    // response term less than current term. Maybe network delays. We ignore those.
  }

  /**
  on request to broadcast msg at node nodeId do
if currentRole = leader then
append the record (msg : msg, term : currentTerm) to log
ackedLength[nodeId ] := log.length
for each follower ∈ nodes \ {nodeId } do
ReplicateLog(nodeId , follower )
end for
else
forward the request to currentLeader via a FIFO link
end if
end on
periodically at node nodeId do
if currentRole = leader then
for each follower ∈ nodes \ {nodeId } do
ReplicateLog(nodeId , follower )
end for
end if
end do
   */
  public replicateLog(nodeId: number) {}

  public publishMessge() {
    if (this.currentRole === "leader") {
    } else {
      this.messageChannel.sendMessageTo(this.currentLeader);
    }
  }

  private _cancelElectionTimer() {
    if (this.electionTimeoutId != null) {
      clearTimeout(this.electionTimeoutId);
    }
  }
}

import assert from "node:assert/strict";
import { test } from "node:test";

test("Temp playground", async () => {
  const passThroughChannel = new (class extends MessageChannel {
    public publishVoteRequest(message: VoteRequest) {
      this._listeners.forEach((l) => l.onVoteRequestReceived(message));
    }
    public publishVoteResponse(message: VoteResponse) {
      this._listeners.forEach((l) => l.onVoteResponseReceived(message));
    }
  })();
  const node1 = new NodeInstance(passThroughChannel);
  const node2 = new NodeInstance(passThroughChannel);
  assert.equal(true, true);
});
