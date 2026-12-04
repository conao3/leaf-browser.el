document.addEventListener("DOMContentLoaded", () => {
    if (window.M) window.M.AutoInit();

    const click = document.querySelector("#play-click");
    if (click) click.addEventListener("click", () => alert("play-click"));

    const ajax = document.querySelector("#play-ajax");
    if (ajax) ajax.addEventListener("click", async () => {
        const output = document.querySelector("#pre-play-ajax");
        try {
            const response = await fetch("/leaf-browser/ajax");
            if (!response.ok) throw new Error(`HTTP ${response.status}`);
            const page = new DOMParser().parseFromString(await response.text(), "text/html");
            output.textContent = page.body.textContent.trim();
        } catch (error) {
            output.textContent = error.message;
        }
    });
});
