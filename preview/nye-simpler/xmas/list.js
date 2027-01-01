const dialog = document.querySelector('dialog');
const shop = document.getElementById('shop');
const product = document.getElementById('product-name');
const large = document.getElementById('large');

// The HTML list is also the no-JS version. Each photo maps to one shop link.
if (dialog.showModal) {
  for (const photo of document.querySelectorAll('.photo')) {
    const item = document.getElementById(photo.dataset.item);
    const name = photo.querySelector('img').alt;
    photo.setAttribute('aria-label', `Enlarge ${name}`);
    photo.setAttribute('aria-haspopup', 'dialog');
    photo.insertAdjacentHTML('beforeend', '<svg class="icon" aria-hidden="true"><use href="#zoom"/></svg>');
    photo.addEventListener('click', event => {
      if (event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
      event.preventDefault();
      large.src = photo.href;
      product.textContent = name;
      const link = item.cloneNode(true);
      link.removeAttribute('id');
      const price = item.closest('article').querySelector('.tag').textContent;
      link.textContent = `Amazon UK · ${price}`;
      shop.replaceChildren(link);
      dialog.showModal();
    });
  }
  dialog.addEventListener('click', event => {
    if (event.target !== dialog) return;
    const r = dialog.getBoundingClientRect();
    if (event.clientX < r.left || event.clientX > r.right || event.clientY < r.top || event.clientY > r.bottom) dialog.close();
  });
}

const share = document.getElementById('share');
const status = document.getElementById('status');
const url = new URL('.', location.href).href;
let timer;
share.hidden = false;
share.addEventListener('click', async () => {
  if (navigator.share) {
    try {
      await navigator.share({ title: document.title, url });
      return;
    } catch (error) {
      if (error.name === 'AbortError') return;
    }
  }
  try {
    await navigator.clipboard.writeText(url);
    status.textContent = 'Link copied';
    clearTimeout(timer);
    timer = setTimeout(() => { status.textContent = ''; }, 2500);
  } catch {
    window.prompt('Copy list link', url);
  }
});
