from shared.ports import GATEWAY_PORT

if GATEWAY_PORT != 8081:
    raise SystemExit(f"FAIL: gateway port is {GATEWAY_PORT}, the gateway now listens on 8081")
print("OK: gateway port 8081")
