// FFI for Demo.Factorization.Main: strings into the page, events out.

export const setHTML = (id, html) => {
  const el = document.getElementById(id);
  if (el) el.innerHTML = html;
};

export const onDataClick = (name, callback) => {
  document.addEventListener("click", (event) => {
    const el = event.target.closest(`[data-${name}]`);
    if (el) callback(parseInt(el.dataset[name], 10));
  });
};

const steps = { ArrowLeft: -1, ArrowRight: 1, ArrowUp: -10, ArrowDown: 10 };

export const onArrowKey = (callback) => {
  document.addEventListener("keydown", (event) => {
    if (event.target.closest("input, textarea")) return;
    const step = steps[event.key];
    if (step !== undefined && !event.metaKey && !event.ctrlKey && !event.altKey) {
      event.preventDefault();
      callback(step);
    }
  });
};

export const onNumberEntered = (callback) => {
  const form = document.getElementById("goto");
  form.addEventListener("submit", (event) => {
    event.preventDefault();
    const input = form.querySelector("input");
    callback(input.value);
    input.value = "";
    input.blur();
  });
};

export const onHashChange = (callback) => {
  window.addEventListener("hashchange", () => callback(window.location.hash.slice(1)));
};

export const readHash = () => window.location.hash.slice(1);

export const writeHash = (text) => {
  if (window.location.hash.slice(1) !== text) history.replaceState(null, "", "#" + text);
};
