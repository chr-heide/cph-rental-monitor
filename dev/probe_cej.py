"""Probe hea.dk and lejemaegleren.dk from a GitHub runner: status, headers and start of body per user agent."""
import urllib.request, urllib.error, os, json, socket
os.makedirs("probe_out", exist_ok=True)
UAS = {"chrome": "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/129.0 Safari/537.36",
       "honest": "cph-rental-monitor/1.0 (+https://github.com/chr-heide/cph-rental-monitor; private apartment alert)",
       "curl": "curl/8.5.0"}
URLS = {"hea": "https://hea.dk/lejebolig/", "lejemaegleren": "https://lejemaegleren.dk/til-leje/",
        "hea_robots": "https://hea.dk/robots.txt", "lejem_robots": "https://lejemaegleren.dk/robots.txt"}
out = {}
for name, url in URLS.items():
    host = url.split("/")[2]
    try: out[name + "_ip"] = socket.gethostbyname(host)
    except Exception as e: out[name + "_ip"] = str(e)
    for u, ua in UAS.items():
        req = urllib.request.Request(url, headers={"User-Agent": ua, "Accept": "text/html,*/*", "Accept-Language": "da,en"})
        try:
            r = urllib.request.urlopen(req, timeout=30); code, hdr, body = r.status, dict(r.headers), r.read()
        except urllib.error.HTTPError as e:
            code, hdr, body = e.code, dict(e.headers), e.read()
        except Exception as e:
            code, hdr, body = str(e), {}, b""
        out[f"{name}|{u}"] = {"code": code, "headers": hdr, "len": len(body)}
        open(f"probe_out/{name}_{u}.txt", "wb").write(body[:4000])
json.dump(out, open("probe_out/summary.json", "w"), indent=1, default=str)
print(json.dumps({k: (v["code"] if isinstance(v, dict) else v) for k, v in out.items()}, indent=1))
