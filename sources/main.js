document.addEventListener("DOMContentLoaded", () => {
    const click = document.querySelector("#play-click");
    if (click) click.addEventListener("click", () => alert("play-click"));

    const ajax = document.querySelector("#play-ajax");
    if (ajax) ajax.addEventListener("click", async () => {
        const output = document.querySelector("#pre-play-ajax");
        ajax.disabled = true;
        try {
            const response = await fetch("/leaf-browser/ajax/status");
            if (!response.ok) throw new Error("HTTP " + response.status);
            const status = await response.json();
            output.textContent = status.message;
        } catch (error) {
            output.textContent = error.message;
        } finally {
            ajax.disabled = false;
        }
    });
});
