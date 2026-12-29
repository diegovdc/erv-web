# OSC bridge (POC)

Minimal local WebSocket-to-OSC bridge for loading the editor's current scale
into Surge XT and forwarding scale data to other OSC recipients.

The web app cannot send UDP/OSC directly. Once scale sending is enabled on the
hidden `/osc-bridge` page, whenever the editor loads a different scale into MIDI
it sends the generated `.scl`/`.kbm` contents over a WebSocket to this process.
The bridge writes the files locally and sends Surge XT:

- `/tuning/scl` with the absolute SCL path without extension
- `/tuning/kbm` with the absolute KBM path without extension

It can also forward the scale data as an EDN string to every configured
recipient using the OSC address `/erv-web/scale`. The EDN has the current
editor scale shape (`{:meta ... :scale [...]}`), with exact ratios written as
EDN ratio literals. It does not send notes or control Surge parameters.

## Run

Prerequisites:

- Node.js 20 or newer
- Surge XT with OSC In enabled

In Surge XT, open **Menu → OSC Settings**, enable **OSC In**, and leave it on
its default port `53280` unless you configure a different port.

```sh
cd surge-bridge
npm install
npm start
```

The bridge listens on `ws://127.0.0.1:47832`. Scale files are written to
`~/.erv-web-surge-bridge/` and sent to Surge XT at `127.0.0.1:53280`.

## Web app setup

The bridge settings are intentionally on a hidden route:

`http://localhost:5000/osc-bridge`

That page can configure the bridge WebSocket URL, the Surge OSC host/port, an
optional list of scale-data recipients (host and OSC port), and scale sending.
Settings are stored in browser local storage, including whether sending is
enabled. Sending is off by default. The route is not linked from the home page
or navigation.

Open the route directly in the browser and enable sending. After that, scale
changes in the editor are sent automatically. In Chrome, the first connection
may require allowing local network access for the page.

Each send opens a short WebSocket connection to the bridge and closes it after
the bridge replies. The web app does not poll or reconnect in the background;
it only attempts a connection when it sends a scale.

## Configuration

Environment variables:

- `SURGE_BRIDGE_PORT` — WebSocket port, default `47832`
- `SURGE_OSC_HOST` — fallback Surge OSC host, default `127.0.0.1`
- `SURGE_OSC_PORT` — fallback Surge OSC port, default `53280`
- `SURGE_BRIDGE_DIR` — directory for generated `.scl`/`.kbm` files
- `SURGE_BRIDGE_ALLOWED_ORIGINS` — optional comma-separated WebSocket origin
  allowlist; when unset, origin checking is disabled

The bridge binds only to `127.0.0.1`.

## POC limitations

- Loading only; note forwarding is not implemented. When sending is enabled,
  auto-send follows the editor's MIDI scale changes, including generator
  previews.
- OSC is UDP and has no delivery confirmation. If the scale does not appear in
  Surge XT, check Surge's OSC In setting and port.
- Scale-data messages are sent as one EDN string, so very large scales could
  hit UDP payload limits. Typical scales are small enough for this POC.
- The bridge writes files to its own directory and does not need access to
  Surge's tuning library.
