(() => {
  const glyph = {Left: "←", Right: "→"};

  function run(root) {
    const config = JSON.parse(root.dataset.stroopConfig);
    const status = root.querySelector("[data-stroop-status]");
    const display = root.querySelector("[data-stroop-display]");
    const spoken = root.querySelector("[data-stroop-spoken]");
    const next = root.querySelector("[data-stroop-next]");
    const keys = [...root.querySelectorAll("[data-stroop-key]")];
    const listener = new AbortController();
    const listen = (target, name, callback) => target.addEventListener(name, callback, {signal: listener.signal});
    const results = [];
    let practice = true;
    let index = 0;
    let phase = "ready";
    let since;
    let timer;
    let frame;
    const trials = () => practice ? config.practice : config.trials;

    function change(state) {
      phase = state;
      root.dataset.stroopPhase = state;
      for (const key of keys) key.disabled = state !== "answering";
    }

    function clearStimulus() {
      clearTimeout(timer);
      cancelAnimationFrame(frame);
      delete display.dataset.ink;
      display.textContent = "·";
      spoken.textContent = "";
    }

    function schedule() {
      clearStimulus();
      change("fixating");
      const task = trials()[index];
      status.textContent = (practice ? "Practice " : "Timed trial ") + (index + 1) + " of " + trials().length;
      next.hidden = true;
      timer = setTimeout(() => {
        if (document.hidden || !document.hasFocus()) {
          pause();
          return;
        }
        frame = requestAnimationFrame(() => {
          if (config.mode === "colors") {
            display.textContent = task.distractor.toUpperCase();
            display.dataset.ink = task.target;
          } else {
            const arrows = [task.distractor, task.distractor, task.target, task.distractor, task.distractor];
            display.textContent = arrows.map(arrow => glyph[arrow]).join(" ");
            spoken.textContent = arrows.join(", ");
          }
          since = performance.now();
          change("answering");
          timer = setTimeout(() => finishTrial("timeout"), config.limit);
        });
      }, 300);
    }

    function advance() {
      if (practice && index === config.practice.length) {
        practice = false;
        index = 0;
        change("ready");
        next.hidden = false;
        next.textContent = "Start timed trials";
        status.textContent = "Practice complete. Start the timed trials when you are ready.";
        next.focus();
      } else if (!practice && index === config.trials.length) {
        change("complete");
        next.hidden = true;
        status.textContent = "Scoring this run…";
        Shiny.setInputValue(root.dataset.stroopTask, {run: config.run, trials: results}, {priority: "event"});
      } else schedule();
    }

    function finishTrial(outcome, choice = null, rt = null) {
      if (phase !== "answering") return;
      const task = trials()[index];
      clearStimulus();
      if (!practice) results.push({id: task.id, status: outcome, choice, rt});
      index++;
      if (outcome === "interrupted") {
        change("paused");
        status.textContent = "The app lost focus. This trial was interrupted.";
        next.textContent = "Resume";
        next.hidden = false;
      } else if (practice) {
        change("ready");
        status.textContent = (outcome === "timeout" ? "Time expired." : choice === task.target ? "Correct." : "Incorrect.") +
          " The target was " + task.target + ".";
        next.textContent = index === config.practice.length ? "Finish practice" : "Next practice trial";
        next.hidden = false;
        next.focus();
      } else advance();
    }

    function pause() {
      if (phase === "answering") finishTrial("interrupted");
      else if (phase === "fixating") {
        clearStimulus();
        change("paused");
        status.textContent = "Task paused. Resume when the app has focus.";
        next.textContent = "Resume";
        next.hidden = false;
      }
    }

    function answer(choice) {
      if (phase !== "answering") return;
      const rt = performance.now() - since;
      if (document.hidden || !document.hasFocus()) finishTrial("interrupted");
      else if (rt > config.limit) finishTrial("timeout");
      else finishTrial("response", choice, rt);
    }

    listen(next, "click", advance);
    for (const key of keys) listen(key, "click", () => answer(key.dataset.stroopKey));
    listen(document, "keydown", event => {
      if (phase !== "answering" || event.repeat || event.altKey || event.ctrlKey || event.metaKey) return;
      const choice = config.keys[Number(event.key) - 1];
      if (!choice) return;
      event.preventDefault();
      answer(choice);
    });
    listen(window, "blur", pause);
    listen(document, "visibilitychange", () => { if (document.hidden) pause(); });
    change("ready");
    return () => { listener.abort(); clearStimulus(); };
  }

  let current, dispose;
  const update = () => {
    const target = document.querySelector("[data-stroop-task]");
    if (current === target) return;
    if (dispose) dispose();
    current = target;
    dispose = target ? run(target) : undefined;
  };
  const start = () => {
    new MutationObserver(update).observe(document.body, {childList: true, subtree: true});
    update();
  };
  if (document.readyState === "loading") document.addEventListener("DOMContentLoaded", start, {once: true});
  else start();
})();
