// Show an album from the TIDAL app in clutter (macOS): in TIDAL, Share > Copy link on the
// album, then click this app. It sends the album to the clutter page that is open on this
// Mac (/api/show, src/Signal.hs) and brings the browser that shows it to the front; if no page
// is open, the link goes to the default browser (LATB: Finicky, which has a rule for clutter).
// The only setting is clutter's address. It needs no permission to control other apps.
//
// Build on the Mac with ./build.sh.
//
// An earlier version read the album page's address off the TIDAL window through Accessibility;
// macOS 27.3 refused it (-25211) although it was in System & App Protection Override (2026-12-23).

const CLUTTER = "http://uvm:8080";

// the app that has a connection to clutter's port: the browser with the page (its path), "" if
// it cannot be told (Safari's connections belong to a system process); then nothing comes to
// the front, the page shows the album all the same
function browserOfClutter(app) {
    const port = /:(\d+)$/.exec(CLUTTER)[1];
    try {
        const paths = app.doShellScript(`/usr/sbin/lsof -nP -a -u "$(id -u)" -iTCP:${port} -sTCP:ESTABLISHED -Fp | sed -n 's/^p//p' | while read -r p; do ps -o comm= -p "$p"; done`);
        for (const path of String(paths).split(/[\r\n]+/)) {
            const m = /^(\/.*?\.app)\//.exec(path);
            if (m) return m[1];
        }
    } catch (e) {}
    return "";
}

function show(app, key) {
    const say = (text) => app.displayDialog(text, { withTitle: "Open in clutter", buttons: ["OK"], defaultButton: "OK" });
    let shown = false;
    try {
        // -f: an older server without the route counts as "no page open"
        const r = app.doShellScript(`/usr/bin/curl -sS -f --connect-timeout 4 --max-time 12 '${CLUTTER}/api/show/${key}'`);
        shown = JSON.parse(r).reqResult === 1;
    } catch (e) {
        if (e.errorNumber !== 22) {
            say("clutter does not answer at " + CLUTTER + ". Is Tailscale on?\n\n" + e.message);
            return;
        }
    }
    if (!shown) { app.openLocation(`${CLUTTER}/app?open=${key}`); return; }
    const browser = browserOfClutter(app);
    if (browser) {
        try { app.doShellScript(`/usr/bin/open -a '${browser.replace(/'/g, "'\\''")}'`); } catch (e) {}
    }
}

function run() {
    const app = Application.currentApplication();
    app.includeStandardAdditions = true;
    let clip = "";
    try { clip = String(app.theClipboard()); } catch (e) {}
    const m = /tidal\.com\/\S*?album\/(\d+)/i.exec(clip);
    if (m) { show(app, "T" + m[1]); return; }
    const isTrack = /tidal\.com\/\S*track\//i.test(clip);
    app.displayDialog(isTrack
        ? "The clipboard has a link to a track, not to an album.\n\nIn TIDAL, open the album, then Share › Copy link, and click again."
        : "There is no TIDAL album link on the clipboard.\n\nIn TIDAL: Share › Copy link on the album, then click again.",
        { withTitle: "Open in clutter", buttons: ["OK"], defaultButton: "OK" });
}
