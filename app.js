const candidates = [
  'Keiko Fujimori',
  'Pedro Castillo',
  'Candidato independiente',
  'Voto en blanco / nulo',
  'Indeciso'
];

const form = document.getElementById('survey-form');
const candidateSelect = document.getElementById('candidate');
const statusArea = document.getElementById('form-status');
const summaryList = document.getElementById('summary');
const totalResponses = document.getElementById('total-responses');
const resetButton = document.getElementById('reset-data');

const STORAGE_KEY = 'encuesta_presidencial_respuestas';

function loadResponses() {
  try {
    const saved = localStorage.getItem(STORAGE_KEY);
    return saved ? JSON.parse(saved) : [];
  } catch (error) {
    console.warn('No se pudo leer localStorage', error);
    return [];
  }
}

function saveResponses(data) {
  try {
    localStorage.setItem(STORAGE_KEY, JSON.stringify(data));
  } catch (error) {
    console.warn('No se pudo guardar en localStorage', error);
  }
}

function renderCandidateOptions() {
  candidates.forEach((name) => {
    const option = document.createElement('option');
    option.value = name;
    option.textContent = name;
    candidateSelect.appendChild(option);
  });
}

function clearErrors() {
  document.querySelectorAll('.error').forEach((el) => (el.textContent = ''));
}

function showError(fieldName, message) {
  const errorEl = document.querySelector(`[data-error-for="${fieldName}"]`);
  if (errorEl) {
    errorEl.textContent = message;
  }
}

function validate(formData) {
  clearErrors();
  let valid = true;

  if (!formData.candidate) {
    showError('candidate', 'Selecciona una opción.');
    valid = false;
  }

  if (!formData.age || Number(formData.age) < 16 || Number(formData.age) > 100) {
    showError('age', 'Ingresa una edad válida (16 a 100).');
    valid = false;
  }

  if (!formData.gender) {
    showError('gender', 'Selecciona una opción.');
    valid = false;
  }

  if (!formData.district.trim()) {
    showError('district', 'Escribe tu distrito.');
    valid = false;
  }

  return valid;
}

function getFormData() {
  const formData = new FormData(form);
  return {
    candidate: formData.get('candidate') ?? '',
    age: formData.get('age') ?? '',
    gender: formData.get('gender') ?? '',
    district: formData.get('district')?.trim() ?? ''
  };
}

function updateSummary(responses) {
  summaryList.innerHTML = '';

  if (!responses.length) {
    totalResponses.textContent = 'Aún no hay respuestas.';
    return;
  }

  const totals = responses.reduce((acc, response) => {
    acc[response.candidate] = (acc[response.candidate] ?? 0) + 1;
    return acc;
  }, {});

  const sortedCandidates = Object.keys(totals).sort((a, b) => totals[b] - totals[a]);
  const totalCount = responses.length;

  sortedCandidates.forEach((candidate) => {
    const count = totals[candidate];
    const percent = Math.round((count / totalCount) * 1000) / 10;

    const item = document.createElement('article');
    item.className = 'summary__item';
    item.setAttribute('role', 'listitem');

    const row = document.createElement('div');
    row.className = 'summary__row';

    const name = document.createElement('div');
    name.className = 'summary__name';
    name.textContent = candidate;

    const percentage = document.createElement('div');
    percentage.className = 'summary__percent';
    percentage.textContent = `${percent}%`;

    const progress = document.createElement('div');
    progress.className = 'progress';

    const bar = document.createElement('div');
    bar.className = 'progress__bar';
    bar.style.width = `${percent}%`;
    bar.setAttribute('aria-label', `${candidate}: ${percent}%`);

    progress.appendChild(bar);
    row.append(name, percentage);
    item.append(row, progress);
    summaryList.appendChild(item);
  });

  totalResponses.textContent = `Total de respuestas: ${totalCount}`;
}

function resetForm() {
  form.reset();
  clearErrors();
  statusArea.textContent = '';
  candidateSelect.focus();
}

function handleSubmit(event) {
  event.preventDefault();
  const responses = loadResponses();
  const data = getFormData();

  if (!validate(data)) {
    statusArea.textContent = '';
    return;
  }

  responses.push({
    candidate: data.candidate,
    age: Number(data.age),
    gender: data.gender,
    district: data.district
  });

  saveResponses(responses);
  updateSummary(responses);
  resetForm();
  statusArea.textContent = '¡Respuesta guardada!';
}

function handleReset() {
  const confirmed = window.confirm('¿Quieres eliminar todas las respuestas guardadas?');
  if (!confirmed) return;

  localStorage.removeItem(STORAGE_KEY);
  updateSummary([]);
  resetForm();
}

renderCandidateOptions();
updateSummary(loadResponses());
form.addEventListener('submit', handleSubmit);
resetButton.addEventListener('click', handleReset);
