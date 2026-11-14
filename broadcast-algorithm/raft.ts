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
  term: number;
  granted: boolean;
};

const ELECTION_TIMEOUT_MS = 300;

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

  public constructor(cluster: NodeInstance[]) {
    this.cluster = cluster;
  }

  // called when recover from crash or when election times out.
  async resetState() {
    this.currentRole = "follower";
    this.currentLeader = null;
    this.votesReceived = new Set();
    this.sentLength = {};
    this.ackedLength = {};
  }

  // when leader has failed or when election times out.
  async nextTerm() {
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

    const res = await Promise.race([
      await Promise.all(
        this.cluster.map((p) => {
          if (p.nodeId === this.nodeId) return;
          return p.onRequestToVote(message);
        }),
      ),
      new Promise<"timeout">((resolve) => {
        this.electionTimeoutId = setTimeout(() => {
          resolve("timeout");
          if (this.electionTimeoutId) {
            clearTimeout(this.electionTimeoutId);
            this.electionTimeoutId = null;
          }
        }, ELECTION_TIMEOUT_MS);
      }),
    ]);
    if (res === "timeout") {
      this.resetState();
      if (this.electionTimeoutId) {
        clearTimeout(this.electionTimeoutId);
        this.electionTimeoutId = null;
      }
      return;
    }

    // TODO handle
  }

  // called by a candidate.
  public async onRequestToVote(message: VoteRequest): Promise<VoteResponse> {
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
    return {
      granted: ok,
      term: this.currentTerm,
      voterId: this.nodeId,
    };
  }
}
