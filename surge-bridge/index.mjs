import dgram from "node:dgram";
import fs from "node:fs/promises";
import os from "node:os";
import path from "node:path";
import { WebSocketServer } from "ws";

const bridgeHost = "127.0.0.1";
const bridgePort = Number(process.env.SURGE_BRIDGE_PORT || 47832);
const defaultOscHost = process.env.SURGE_OSC_HOST || "127.0.0.1";
const defaultOscPort = Number(process.env.SURGE_OSC_PORT || 53280);
const dataDir = path.resolve(
  process.env.SURGE_BRIDGE_DIR || path.join(os.homedir(), ".erv-web-surge-bridge"),
);
const allowedOrigins = (process.env.SURGE_BRIDGE_ALLOWED_ORIGINS || "")
  .split(",")
  .map((origin) => origin.trim())
  .filter(Boolean);

const udpSocket = dgram.createSocket("udp4");
udpSocket.on("error", (error) => {
  console.error("OSC socket error:", error.message);
});

function oscString(value) {
  const bytes = Buffer.from(String(value), "utf8");
  const size = Math.ceil((bytes.length + 1) / 4) * 4;
  const padded = Buffer.alloc(size);
  bytes.copy(padded);
  return padded;
}

function oscMessage(address, stringValues) {
  return Buffer.concat([
    oscString(address),
    oscString(`,${"s".repeat(stringValues.length)}`),
    ...stringValues.map(oscString),
  ]);
}

function sendOsc(address, value, host, port) {
  return new Promise((resolve, reject) => {
    udpSocket.send(oscMessage(address, [value]), port, host, (error) => {
      if (error) {
        reject(error);
      } else {
        resolve();
      }
    });
  });
}

async function writeAtomic(filePath, content) {
  const temporaryPath = `${filePath}.tmp-${process.pid}-${Date.now()}`;
  await fs.writeFile(temporaryPath, content, "utf8");
  await fs.rename(temporaryPath, filePath);
}

function safeBaseName(name) {
  if (typeof name !== "string") {
    throw new Error("Scale name must be a string.");
  }
  const base = name.replace(/\.(scl|kbm)$/i, "").trim();
  if (
    !base ||
    base.length > 100 ||
    !/^[A-Za-z0-9._-]+$/.test(base) ||
    base.startsWith(".") ||
    base.includes("..")
  ) {
    throw new Error("Invalid scale name.");
  }
  return base;
}

function oscTarget(message) {
  const host = message.oscHost == null ? defaultOscHost : String(message.oscHost).trim();
  const port = message.oscPort == null ? defaultOscPort : Number(message.oscPort);
  if (!host || /\s/.test(host)) {
    throw new Error("Invalid OSC host.");
  }
  if (!Number.isInteger(port) || port < 1 || port > 65535) {
    throw new Error("Invalid OSC port.");
  }
  return { host, port };
}

function scaleDataRecipients(message) {
  if (message.scaleRecipients == null) {
    return [];
  }
  if (!Array.isArray(message.scaleRecipients)) {
    throw new Error("scaleRecipients must be an array.");
  }
  return message.scaleRecipients.map((recipient, index) => {
    if (!recipient || typeof recipient !== "object") {
      throw new Error(`Invalid scale recipient at index ${index}.`);
    }
    const host = String(recipient.host ?? "").trim();
    const port = Number(recipient.port);
    if (!host || /\s/.test(host)) {
      throw new Error(`Invalid scale recipient host at index ${index}.`);
    }
    if (!Number.isInteger(port) || port < 1 || port > 65535) {
      throw new Error(`Invalid scale recipient port at index ${index}.`);
    }
    return { host, port };
  });
}

async function loadScale(message) {
  const base = safeBaseName(message.name);
  if (typeof message.scl !== "string" || !message.scl.trim()) {
    throw new Error("An SCL file is required.");
  }
  const kbm =
    typeof message.kbm === "string" && message.kbm.trim() ? message.kbm : null;
  const scaleRecipients = scaleDataRecipients(message);
  const scaleData =
    typeof message.scaleData === "string" && message.scaleData.trim()
      ? message.scaleData
      : null;
  if (scaleRecipients.length > 0 && !scaleData) {
    throw new Error("Scale data is required for scale-data recipients.");
  }
  const { host, port } = oscTarget(message);

  await fs.mkdir(dataDir, { recursive: true });
  const sclPath = path.join(dataDir, `${base}.scl`);
  const kbmPath = path.join(dataDir, `${base}.kbm`);
  await writeAtomic(sclPath, message.scl);
  if (kbm) {
    await writeAtomic(kbmPath, kbm);
  }

  const tuningPath = path.join(dataDir, base);
  await sendOsc("/tuning/scl", tuningPath, host, port);
  if (kbm) {
    await sendOsc("/tuning/kbm", tuningPath, host, port);
  }
  for (const recipient of scaleRecipients) {
    await sendOsc("/erv-web/scale", scaleData, recipient.host, recipient.port);
  }

  return {
    base,
    sclPath,
    kbmPath: kbm ? kbmPath : null,
    oscHost: host,
    oscPort: port,
    scaleRecipientCount: scaleRecipients.length,
  };
}

const server = new WebSocketServer({ host: bridgeHost, port: bridgePort });

server.on("listening", () => {
  console.log(`Surge bridge listening on ws://${bridgeHost}:${bridgePort}`);
  console.log(`OSC target defaults to ${defaultOscHost}:${defaultOscPort}`);
  console.log(`Scale files are written to ${dataDir}`);
  if (allowedOrigins.length === 0) {
    console.warn(
      "Origin checking is disabled. Set SURGE_BRIDGE_ALLOWED_ORIGINS to restrict access.",
    );
  }
});

server.on("connection", (socket, request) => {
  const origin = request.headers.origin || "";
  if (allowedOrigins.length > 0 && !allowedOrigins.includes(origin)) {
    console.warn(`Rejected WebSocket connection from origin: ${origin || "(none)"}`);
    socket.close(1008, "Origin not allowed");
    return;
  }

  console.log(`WebSocket connected from ${origin || "(no origin)"}`);

  socket.on("message", async (rawMessage) => {
    try {
      const message = JSON.parse(rawMessage.toString());
      if (message.type !== "load-scale") {
        throw new Error(`Unsupported message type: ${message.type}`);
      }
      const result = await loadScale(message);
      socket.send(
        JSON.stringify({
          type: "status",
          ok: true,
          ...result,
        }),
      );
      console.log(
        `Loaded ${result.sclPath}${result.kbmPath ? " + KBM" : ""} -> ${result.oscHost}:${result.oscPort}` +
          (result.scaleRecipientCount > 0
            ? `; sent scale data to ${result.scaleRecipientCount} recipient(s)`
            : ""),
      );
    } catch (error) {
      const errorMessage = error instanceof Error ? error.message : String(error);
      socket.send(
        JSON.stringify({
          type: "status",
          ok: false,
          error: errorMessage,
        }),
      );
      console.error("Bridge error:", errorMessage);
    }
  });
});
