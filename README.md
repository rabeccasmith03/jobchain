
JobChain is a simple Clarity smart contract implementing a reputation-driven job marketplace on Stacks. Employers post jobs with rewards; workers apply, get hired, deliver, and receive STX upon employer approval. Both parties can rate each other to build on-chain reputation.

Key properties
- Single-contract design (no cross-contract calls, no traits)
- Clean, minimal implementation using native Clarity and STX transfers
- Public and read-only functions for end-to-end lifecycle

Lifecycle overview
1) Employer creates a job with title, description, reward, optional deadline.
2) Workers apply to open jobs.
3) Employer hires one applicant.
4) Worker submits completion.
5) Employer approves payment — STX transfer occurs from employer to worker.
6) Optional: Either side rates the counterparty; reputations update.

Notes on escrow and payouts
- This MVP does not escrow funds. Payment occurs when employer calls approve-payment, which transfers STX directly from employer (tx-sender) to worker. This keeps the code simple while demonstrating the full flow.

Data model (high level)
- jobs: id -> {employer, title, desc, reward, status, worker?, applicants, created-at, deadline?, paid, disputed}
- applications: {job-id, applicant} -> {note, status, applied-at}
- reputation: principal -> {employer-score, worker-score, completed, disputes, ratings}
- ratings: {job-id, rater} -> bool (prevents double ratings)

Build and check
- Create the contract skeleton: `clarinet contract new jobchain`
- Place contract code into `contracts/jobchain.clar`
- Validate: `clarinet check`

Testing (optional)
- You can add tests under `tests/` using the default Clarinet harness.

Docs
- See `docs/pr-description.md`, `docs/pr-title.txt`, and `docs/commit-message.txt` for repository metadata.

Security and scope
- No cross-contract calls or trait usage. Only native STX transfers are used.
- This is a minimal example and not production-ready. Add escrow, timeouts, dispute resolution, and refund flows as needed.
