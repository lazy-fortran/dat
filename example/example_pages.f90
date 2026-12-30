module example_pages
    !! The pages of the example, kept in the program itself.
    implicit none
    private

    public :: home_page, login_page, script, style

    character(len=1), parameter :: NL = new_line('a')

    character(len=*), parameter :: style = &
        'body{font:1rem/1.5 system-ui,sans-serif;max-width:44rem;margin:3rem auto;padding:0 1rem}'//NL// &
        'table{border-collapse:collapse;width:100%}td{padding:.3rem 0;border-bottom:1px solid #ccc}'//NL// &
        'td+td{text-align:right;font-variant-numeric:tabular-nums}label{display:block;margin:.8rem 0}'//NL// &
        'input{font:inherit;width:100%;padding:.4rem;box-sizing:border-box}button{font:inherit;padding:.4rem 1rem}'//NL

    character(len=*), parameter :: head = &
        '<!doctype html><html lang="en"><meta charset="utf-8">'//NL// &
        '<meta name="viewport" content="width=device-width"><link rel="stylesheet" href="/style.css">'//NL// &
        '<script defer src="/script.js"></script>'//NL

    character(len=*), parameter :: login_page = head// &
        '<title>Login</title><h1>Login</h1>'//NL// &
        '<form method="post" action="/api/login">'//NL// &
        '<label>Name <input name="name" autocomplete="username" autofocus></label>'//NL// &
        '<label>Password <input name="password" type="password" autocomplete="current-password"></label>'//NL// &
        '<input type="hidden" name="next" value="/">'//NL// &
        '<button>Log in</button></form><p id="message" role="alert"></p>'//NL

    character(len=*), parameter :: home_page = head// &
        '<title>Example</title><h1>Live numbers</h1>'//NL// &
        '<p>Logged in as <span id="name"></span> <button id="logout">Log out</button></p>'//NL// &
        '<table><tbody id="numbers"></tbody></table><h2>Events</h2><ul id="events"></ul>'//NL

    ! texts from the service only reach the page as text, never as HTML
    character(len=*), parameter :: script = &
        'const at = id => document.getElementById(id);'//NL// &
        'const line = (list, tag, text) => {'//NL// &
        '  const item = document.createElement(tag); item.textContent = text; list.append(item); return item; };'//NL// &
        'const form = document.querySelector("form");'//NL// &
        'if (form) {'//NL// &
        '  form.next.value = new URLSearchParams(location.search).get("next") || "/";'//NL// &
        '} else {'//NL// &
        '  fetch("/api/me").then(a => a.json()).then(me => at("name").textContent = me.name);'//NL// &
        '  at("logout").onclick = () => fetch("/api/logout", {method: "POST"}).then(() => location = "/login");'//NL// &
        '  fetch("/api/events").then(a => a.json()).then(all =>'//NL// &
        '    all.forEach(e => line(at("events"), "li", new Date(1000*e.time).toLocaleString() + " " + e.text)));'//NL// &
        '  const live = new EventSource("/api/live");'//NL// &
        '  live.addEventListener("counters", event => {'//NL// &
        '    at("numbers").replaceChildren();'//NL// &
        '    for (const [name, number] of Object.entries(JSON.parse(event.data))) {'//NL// &
        '      const row = line(at("numbers"), "tr", "");'//NL// &
        '      line(row, "td", name); line(row, "td", number.value.toLocaleString());'//NL// &
        '      line(row, "td", number.rate === undefined ? "" : number.rate.toLocaleString() + " / s"); } });'//NL// &
        '  live.addEventListener("event", event => line(at("events"), "li", JSON.parse(event.data).text));'//NL// &
        '}'//NL

end module example_pages
