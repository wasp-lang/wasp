import * as fs from "fs";
import { resolve } from "path";
import { fileURLToPath, pathToFileURL } from "url";

import { Command } from "commander";
import cors from "cors";
import express from "express";
import { createServer } from "http";
import morgan from "morgan";
import { Server } from "socket.io";

function getUrlFromRelativePathToCwd(path: string) {
  return pathToFileURL(resolve(process.cwd(), path));
}

const program = new Command();
program
  .requiredOption("-d, --data-file <path>", "Path to data file")
  .requiredOption("-p, --port <port>", "Port to listen on", Number)
  .parse(process.argv);

const options = program.opts<{
  dataFile: string;
  port: number;
}>();

const app = express();
const server = createServer(app);
const io = new Server(server, {
  cors: {
    origin: "*",
  },
});

const requestLogger = morgan("dev");
app.use(requestLogger);

app.use(
  cors({
    origin: "*",
  }),
);

const publicDirPath = fileURLToPath(new URL("./public", import.meta.url));
app.use(express.static(publicDirPath));

const pathToDataFile = getUrlFromRelativePathToCwd(options.dataFile);
function readFile() {
  return fs.readFileSync(pathToDataFile, "utf8");
}

let data = readFile();
fs.watch(pathToDataFile, () => {
  data = readFile();
  io.emit("data", data);
});

io.on("connection", (socket) => {
  console.log("Client connected");
  socket.emit("data", data);

  socket.on("disconnect", () => {
    console.log("Client disconnected");
  });
});

server.listen(options.port, () => {
  console.log(`Server listening on port ${options.port}`);
});
