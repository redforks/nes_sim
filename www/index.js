import {new_machine, init} from "../nes_web/pkg/nes_web.js"

const HANDLED_KEYS = [
    "ArrowUp",
    "ArrowDown",
    "ArrowLeft",
    "ArrowRight",
    "KeyZ",
    "KeyX",
    "Space",
    "Enter",
];

function looksLikeINes(bytes) {
    return bytes.length >= 16
        && bytes[0] === 0x4e
        && bytes[1] === 0x45
        && bytes[2] === 0x53
        && bytes[3] === 0x1a;
}

async function main() {
    init();

    const canvas = document.getElementById("canvas");
    const fileInput = document.getElementById("rom-file");
    const openButton = document.getElementById("open-button");
    const statusElement = document.getElementById("status");
    const dropHint = document.getElementById("drop-hint");

    let machine = null;
    let rafId = null;

    function setStatus(message, isError = false) {
        statusElement.textContent = message;
        statusElement.classList.toggle("error", isError);
    }

    function stopMachine() {
        if (rafId !== null) {
            cancelAnimationFrame(rafId);
            rafId = null;
        }
        if (machine) {
            const oldMachine = machine;
            machine = null;
            try {
                oldMachine.free();
            } catch (e) {
                console.warn("failed to free machine", e);
            }
        }
    }

    function startLoop() {
        const loop = () => {
            if (!machine) {
                return;
            }
            try {
                machine.process_frame();
            } catch (e) {
                stopMachine();
                setStatus(`Emulation error: ${e.message ?? e}`, true);
                console.error(e);
                return;
            }
            rafId = requestAnimationFrame(loop);
        };
        rafId = requestAnimationFrame(loop);
    }

    async function loadRom(rom, name) {
        stopMachine();
        setStatus(`Loading ${name}…`);

        try {
            machine = new_machine("canvas", rom);
        } catch (e) {
            setStatus(`Could not load ${name}: ${e.message ?? e}`, true);
            console.error(e);
            return;
        }

        setStatus(`${name} — F2 reset · arrows move · Z/X A/B · Enter Start · Space Select`);
        dropHint.hidden = true;
        startLoop();
    }

    async function loadFile(file) {
        if (!file) {
            return;
        }
        try {
            const buffer = await file.arrayBuffer();
            const rom = new Uint8Array(buffer);
            if (!looksLikeINes(rom)) {
                setStatus(`${file.name} is not an iNES ROM (.nes)`, true);
                return;
            }
            await loadRom(rom, file.name);
            openButton.textContent = "Open another ROM";
        } catch (e) {
            setStatus(`Could not read ${file.name}: ${e.message ?? e}`, true);
            console.error(e);
        }
    }

    openButton.addEventListener("click", () => fileInput.click());

    fileInput.addEventListener("change", () => {
        const file = fileInput.files?.[0];
        fileInput.value = "";
        void loadFile(file);
    });

    window.addEventListener("dragover", (event) => {
        event.preventDefault();
        dropHint.hidden = false;
    });

    window.addEventListener("dragleave", (event) => {
        if (event.relatedTarget === null) {
            dropHint.hidden = true;
        }
    });

    window.addEventListener("drop", (event) => {
        event.preventDefault();
        const file = event.dataTransfer?.files?.[0];
        if (file) {
            dropHint.hidden = true;
            void loadFile(file);
        }
    });

    window.addEventListener("keydown", (event) => {
        if (!machine) {
            return;
        }

        if (event.code === "F2") {
            event.preventDefault();
            machine.reset();
            return;
        }

        if (HANDLED_KEYS.includes(event.code)) {
            event.preventDefault();
            machine.key_down(event.code);
        }
    });

    window.addEventListener("keyup", (event) => {
        if (!machine) {
            return;
        }

        if (HANDLED_KEYS.includes(event.code)) {
            event.preventDefault();
            machine.key_up(event.code);
        }
    });

    // Keep the old local-ROM workflow working: if an ignored contra.nes was
    // dropped next to index.html, load it automatically. Otherwise the user
    // picks a ROM through the file dialog or drag-and-drop.
    try {
        const response = await fetch("contra.nes", { cache: "no-store" });
        if (response.ok) {
            const rom = new Uint8Array(await response.arrayBuffer());
            if (looksLikeINes(rom)) {
                await loadRom(rom, "contra.nes");
                openButton.textContent = "Open another ROM";
                return;
            }
        }
    } catch (e) {
        console.warn("no bundled contra.nes available", e);
    }

    setStatus("Choose a .nes ROM to start, or drop one anywhere on the page.");
}

main().catch((e) => {
    console.error(e);
    const statusElement = document.getElementById("status");
    if (statusElement) {
        statusElement.textContent = `Failed to start: ${e.message ?? e}`;
        statusElement.classList.add("error");
    }
});
