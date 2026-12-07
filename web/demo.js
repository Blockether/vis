import { start } from "./page.js";

const button = /** @type {HTMLButtonElement} */ (document.querySelector("#health"));
const status = /** @type {HTMLPreElement} */ (document.querySelector("#health-status"));
// Keep the token in this tab, not in a URL or Cache Storage.
const token = sessionStorage.getItem("vis-demo-token") ?? crypto.randomUUID();
sessionStorage.setItem("vis-demo-token", token);
button.onclick = async () => {
  button.disabled = true;
  try {
    await start(token, document.querySelector("#durable").checked);
    const response = await fetch("/healthz", { cache: "no-store" });
    status.textContent = JSON.stringify(await response.json(), null, 2);
  } catch {
    status.textContent = "The browser gateway is not available.";
  } finally {
    button.disabled = false;
  }
};

const setup = document.querySelector("#chat-setup");
setup.addEventListener("toggle", function load() {
  if (!setup.open) return;
  setup.removeEventListener("toggle", load);
  import("./chat.js").then(module => module.attachChat(token), () => {
    document.querySelector("#chat-status").textContent = "The chat page is not available.";
  });
});
