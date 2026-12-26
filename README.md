<a href='http://www.recurse.com' title='Made with love at the Recurse Center'><img src='https://cloud.githubusercontent.com/assets/2883345/11325206/336ea5f4-9150-11e5-9e90-d86ad31993d8.png' height='20px'/></a>

[Play it here!](https://jjst.github.io/ultimate-tictactoe/)

# Ultimate Tic-tac-toe
An implementation of [Ultimate Tic-tac-toe](https://mathwithbaddrawings.com/2013/06/16/ultimate-tic-tac-toe/) in your browser, in Elm. Supports singleplayer, as well as local and remote multiplayer modes.

<img src="docs/gameplay.gif" width="480" alt="A two-player game, from the main menu to X winning three small boards in a row">

## Run the UI

Install Node.js 24, then run

```sh
git clone https://github.com/jjst/ultimate-tictactoe.git
cd ultimate-tictactoe/ui
npm ci
npm run check
npx serve@14.2.4 -s . -l tcp://127.0.0.1:8000
```

Open http://127.0.0.1:8000 for single-player or local multiplayer.

### Time limits

After choosing a kind of game, set **Clock** to **Bullet** (1 minute) or **Blitz**
(5 minutes) to play with chess clocks. You can then adjust the minutes each player has for the round
and the seconds they get back after each move. A player who runs out of time
loses. Clocks start after the first move, which earns no extra time.
Opening the menu during a game pauses them, except online.
The choice applies to local, AI and online games. In an online game, the player
who creates it chooses.

### Sides

Before an AI or online game, choose under **Play as** to be X, O or a random
side, which is the default. X makes the first move.
Playing the AI again keeps the sides, but the other player starts.

In an online game, the player who creates it chooses, and the other one gets
the side that is left. The invitation link says which: `?game=<id>` for O,
`?game=<id>&as=x` for X. If that side is taken, the app joins as the other one.

## Compare AIs

Make two AIs play each other, to check that a change makes one stronger or faster:

```sh
cd ui
npm run ai-match -- depth:2 normal --games 240
```

The AIs are `random`, `easy`, `normal`, `hard` and `depth:<depths>:<noise>`, to try other
settings for the levels in `ui/src/AI.elm`. For example, `depth:3,4` averages searches of
3 and 4 moves after its own, and `depth:1:2.5` takes up to 2.5 off the score of each move
at random. Add other AIs to `ui/tools/AiMatch.elm`. Each pair of games starts with the same two random moves, with
the sides swapped. Use `--seed` to play other games.

Matches run on all CPU cores, so only compare times within a match. They do not tell how
fast an AI is in a browser or on a phone.

## Multiplayer server

The Scala server handles remote games over HTTP and WebSockets.
From the repository root, with JDK 21 and sbt installed, run

```sh
cd server
sbt check
sbt run
```

The server listens on port 8080 by default. Set `PORT` to change it.

For local testing with the UI, temporarily set `remotePlayServerUrl` in
`ui/bootstrap.js` to `http://127.0.0.1:8080` and reload the page.
Set it to `null` to turn remote play off.

### Online rematches

After a win or draw, choose **Rematch**. The other player can accept or leave
via **Main menu**. Both players keep their marks and the same link. X starts
the first round, then the starting player alternates. The score counts wins
for each mark over the lifetime of the room. A draw advances the round
without awarding either player a win.

The WebSocket protocol uses one text message per event. Round numbers start at 1.

| Direction | Message | Meaning |
| --- | --- | --- |
| Server to both | `F <round> <xWins> <oWins>` | The last move ended the round. The score includes this result. |
| Client to server | `V <round>` | Request or accept a rematch for the completed round. The socket identifies the voter. |
| Server to both | `V <round> <player>` | One player has voted. Leaving cancels the vote. |
| Server to both | `R <round> <starter>` | Both players agreed. Clear the board and use the specified starting mark. |

Only offer a rematch after receiving `F`. The server ignores early, duplicate
and stale votes. When a player rejoins after round one, the server sends
`R` before replaying the current moves to that player. It also sends `F` if
the round ended. The existing `S` message still means both players are present.

### Online time limits

`PUT /games/<id>?clock=<minutes>-<seconds>` creates a game with a time limit:
1 to 60 minutes per player, and 0 to 60 seconds added after each move. The
server keeps the time, so a client cannot give itself more.

| Direction | Message | Meaning |
| --- | --- | --- |
| Server to both | `T <x> <o> <running>` | Milliseconds left for each player, then the player whose clock is running, or `-`. A player at 0 has lost the round. |

The server sends `T` after each move, when a player joins or leaves, and
when a round starts. If the time runs out, `F` follows with the new score.
The clock of a player who leaves on their turn keeps running. While their opponent
is away, a player cannot move, so their clock stops.

### Deploy to Cloud Run

The [Server workflow](.github/workflows/server.yml) deploys automatically
after Scala checks pass on a push to `master` that changes `server/` or
the workflow itself. Each rollout ends active games. Deployments run one
at a time and fail if the service does not return HTTP 200 from `/health`.
A failed health check does not roll back the revision.

#### Enable CI for the existing service

Before merging the workflow, select the production project (number
`444118021172`) in gcloud. As a project administrator, run from the
repository root (it is safe to run again)

```sh
bash server/setup-deploy.sh
```

In GitHub Settings → Secrets and variables → Actions → Variables, set
`GCP_PROJECT_ID` to the project ID printed by the script. No key is needed.
The dedicated Workload Identity Federation pool trusts only pushes to
`master` running this repository's server workflow. The deployer can submit
source deployments, use project services and act as the server and builder
accounts. The server account itself has no roles. Builds run as
`tictactoe-builder`, which can only build: the default compute account could
edit the whole project. Keep the public invoker policy in place. CI preserves public
access without needing permission to change IAM policies.

#### First deployment or manual recovery

`server/Dockerfile` builds the server image. With a Google Cloud project
that has billing enabled, run from the repository root

```sh
gcloud iam service-accounts create ultimate-tictactoe-server

gcloud run deploy ultimate-tictactoe-server \
  --source server \
  --region europe-west1 \
  --allow-unauthenticated \
  --min-instances 0 \
  --max-instances 1 \
  --concurrency 500 \
  --cpu 1 \
  --memory 512Mi \
  --timeout 3600 \
  --set-env-vars TRUSTED_PROXIES=1 \
  --service-account "ultimate-tictactoe-server@$(gcloud config get-value project).iam.gserviceaccount.com"
```

Then [limit the bill](#limit-the-cloud-run-bill), and set `remotePlayServerUrl`
in `ui/bootstrap.js` to the address it prints.

- Create the service account once, and give it no roles: the server needs no
  access to Google Cloud. The default account may be able to change the whole
  project.
- Keep a single instance: games are held in memory, so two instances would
  not share them. They are lost when the server stops, which happens when
  nobody is connected, and on each deployment.
- `--timeout 3600` is the longest Cloud Run allows a connection to last. The
  UI then reconnects, and the server sends the game back.
- The server deletes a game once nobody has been connected to it for an hour,
  and holds at most 10,000 games.
- Each IP address can hold 20 connections, and per minute open 60 and create 10
  games.
  `TRUSTED_PROXIES` is the number of proxies that add an address to
  `X-Forwarded-For`: 1 for Cloud Run alone, 2 behind a Google load balancer.
  Without it, everyone shares the limits of the proxy's address.
- Google does not document this header for Cloud Run alone, so check it after
  deploying. Run the following from one network. It must end with 429s, or a
  visitor can dodge the limits with a fake address. Then create a remote game
  from another network, such as a phone: it must still work.

  ```sh
  for i in $(seq 15); do
    curl -s -o /dev/null -w '%{http_code}\n' -X PUT \
      -H "X-Forwarded-For: 192.0.2.$i" "$SERVER_URL/games/limit-check-$i"
  done
  ```

### Limit the Cloud Run bill

Cloud Run bills for usage, and visitors decide the usage. The limits in the
server do not cap the bill: every request that reaches it costs money, even one
it refuses. Do both of the following before setting `remotePlayServerUrl`.

1. Turn off Google's log entry for each request. Logs are billed separately,
   and the spend cap does not cover them.

   ```sh
   gcloud logging sinks update _Default --add-exclusion='name=game-requests,filter=resource.type="cloud_run_revision" AND resource.labels.service_name="ultimate-tictactoe-server" AND log_id("run.googleapis.com/requests")'
   ```

2. Set a [spend cap](https://docs.cloud.google.com/billing/docs/how-to/budgets-spend-caps).
   In the Google Cloud console, open Billing → Budgets & alerts → Create new
   budget, then

   1. Select **Spend cap enforcement**, not "Alerts only".
   2. Select this project and the **Cloud Run** service.
   3. Enter the monthly amount. 10 USD covers about 110 hours of the server
      running, and the server stops when nobody is connected.
   4. Click **Finish**.

At the cap, Google pauses the server until the next month. This is not instant,
so the usage until then is still billed: choose an amount well below what you
could accept. The free tier does not count, so the cap can pause the server
before you pay that amount. Google does not say whether outgoing traffic counts
towards the cap.

## Continuous integration

Pull requests and pushes to `master` run the checks for each changed
directory. The UI workflow assembles the static site after testing. On pushes
to `master`, it uploads the Pages artifact and deploys it through the
`github-pages` environment. In Settings → Pages, select GitHub Actions as
the source and manage the custom domain there. No personal token is needed.
The server workflow runs the Scala checks and [deploys to Cloud Run](#deploy-to-cloud-run)
on qualifying pushes to `master`.

## Local quality checks

| Directory | Check | Apply formatting |
| --- | --- | --- |
| `ui/` | `npm ci` then `npm run check` | `npm run format` |
| `server/` | `sbt check` | `sbt fmt` |

The UI checks formatting with elm-format and Prettier, runs elm-review,
ESLint and Stylelint, then runs the tests and an optimized Elm build.
Use `npm run lint` for static analysis alone.

The server checks Scala and sbt files with Scalafmt, then compiles and
tests with compiler linting and fatal warnings. Use `sbt clean check`
for a full rebuild.

Run `actionlint` from the repository root to check GitHub Actions workflows.
CI runs actionlint 1.7.9 when a workflow changes.
