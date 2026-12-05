package co.wtf.openspaces

/** A minimal MCP Apps host for browser tests: what Claude or ChatGPT do around a view.
  *
  * It reads the view's HTML from the server (`resources/read`), renders it in an iframe sandboxed
  * like real hosts (scripts only: no same-origin), answers `ui/initialize`, forwards the view's
  * `tools/call` to `/mcp` as a signed-in user, and sizes the frame from `size-changed`.
  * `window.hostLog` records the methods the view sent, in order (`tools/call:<tool>` for tool
  * calls); `window.modelContext` holds the view's latest `ui/update-model-context`, and
  * `window.mcp(method, params)` lets a test call the server as the same user.
  */
object McpAppsHost:
  def page: String = pageFor("ui://openspaces/schedule")

  def pageFor(uri: String): String =
    """<!doctype html>
      |<html><body style="margin:0">
      |<iframe id="view" sandbox="allow-scripts" style="width:390px;height:600px;border:0"></iframe>
      |<script>
      |  window.hostLog = [];
      |  const frame = document.getElementById('view');
      |  const mcp = (method, params) => fetch('/mcp', {
      |    method: 'POST',
      |    headers: {
      |      'Content-Type': 'application/json',
      |      'Accept': 'application/json, text/event-stream',
      |      'MCP-Protocol-Version': '2025-11-25',
      |      'Authorization': 'Bearer test_token_alice',
      |    },
      |    body: JSON.stringify({ jsonrpc: '2.0', id: 1, method, params }),
      |  }).then(r => r.json());
      |  const reply = (id, result) => frame.contentWindow.postMessage({ jsonrpc: '2.0', id, result }, '*');
      |  window.addEventListener('message', async (event) => {
      |    if (event.source !== frame.contentWindow) return;
      |    const m = event.data;
      |    if (!m.method) return;
      |    window.hostLog.push(m.method === 'tools/call' ? 'tools/call:' + m.params.name : m.method);
      |    if (m.method === 'ui/initialize') {
      |      reply(m.id, { protocolVersion: '2026-01-26', hostInfo: { name: 'test-host', version: '1' }, hostCapabilities: {}, hostContext: {} });
      |    } else if (m.method === 'tools/call') {
      |      const response = await mcp('tools/call', m.params);
      |      frame.contentWindow.postMessage({ ...response, id: m.id }, '*');
      |    } else if (m.method === 'ui/update-model-context') {
      window.modelContext = m.params;
      reply(m.id, {});
    } else if (m.method === 'ui/notifications/size-changed') {
      |      frame.style.height = m.params.height + 'px';
      |    }
      |  });
      |  window.mcp = mcp;
  mcp('resources/read', { uri: 'VIEW_URI' }).then(r => { frame.srcdoc = r.result.contents[0].text; });
      |</script>
      |</body></html>
      |""".stripMargin.replace("VIEW_URI", uri)
