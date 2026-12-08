const apiBase = '/api';
const pollMs = 5000;

const els = {
  outputFormat: document.getElementById('outputFormat'),
  lat: document.getElementById('latitude'),
  lon: document.getElementById('longitude'),
  startDate: document.getElementById('startDate'),
  endDate: document.getElementById('endDate'),
  spatialUnit: document.getElementById('spatialUnit'),
  gridCellSizeM: document.getElementById('gridCellSizeM'),
  hucLevel: document.getElementById('hucLevel'),
  scaleM: document.getElementById('scaleM'),
  landCoverProduct: document.getElementById('landCoverProduct'),
  landCoverYear: document.getElementById('landCoverYear'),
  dryRun: document.getElementById('dryRun'),
  aggregateByLandcover: document.getElementById('aggregateByLandcover'),
  optPrism: document.getElementById('optPrism'),
  optDaymet: document.getElementById('optDaymet'),
  optGridmet: document.getElementById('optGridmet'),
  optLai: document.getElementById('optLai'),
  optSoil: document.getElementById('optSoil'),
  optImp: document.getElementById('optImp'),
  laiCollection: document.getElementById('laiCollection'),
  laiBand: document.getElementById('laiBand'),
  soilImage: document.getElementById('soilImage'),
  impImage: document.getElementById('impImage'),
  previewUpstream: document.getElementById('previewUpstream'),
  submitJob: document.getElementById('submitJob'),
  loadJob: document.getElementById('loadJob'),
  resumeJob: document.getElementById('resumeJob'),
  existingJobId: document.getElementById('existingJobId'),
  jobId: document.getElementById('jobId'),
  jobStatus: document.getElementById('jobStatus'),
  jobProgress: document.getElementById('jobProgress'),
  jobMessage: document.getElementById('jobMessage'),
  logs: document.getElementById('logs'),
  downloadLink: document.getElementById('downloadLink'),
  downloadUpstreamGeojson: document.getElementById('downloadUpstreamGeojson'),
  routingStatus: document.getElementById('routingStatus'),
  downloadRouting: document.getElementById('downloadRouting'),
  downloadRoutingOutlets: document.getElementById('downloadRoutingOutlets'),
  previewSummary: document.getElementById('previewSummary'),
  refreshRasters: document.getElementById('refreshRasters'),
  plotRaster: document.getElementById('plotRaster'),
  rasterFile: document.getElementById('rasterFile'),
  rasterBand: document.getElementById('rasterBand'),
  rasterMetadata: document.getElementById('rasterMetadata'),
  rasterCrs: document.getElementById('rasterCrs'),
  rasterCrsDetails: document.getElementById('rasterCrsDetails'),
  rasterCrsDefinition: document.getElementById('rasterCrsDefinition'),
  rasterPreviewStatus: document.getElementById('rasterPreviewStatus'),
  rasterImage: document.getElementById('rasterImage'),
  rasterImageLink: document.getElementById('rasterImageLink'),
};

let mapRef = null;
let marker = null;
let currentJobId = '';
let pollTimer = null;
let previewController = null;
let domainLayer = null;
let catchmentLayer = null;
let rasterCatalogue = [];
let rasterImageUrl = '';
let rasterRequest = 0;
let catalogueRequest = 0;
let rasterJobStatus = '';

function selectRaster() {
  ++rasterRequest;
  const item = rasterCatalogue.find((raster) => raster.file === els.rasterFile.value);
  els.rasterBand.replaceChildren();
  if (!item) return;
  const bands = Array.isArray(item.bands) ? item.bands : [item.bands];
  bands.forEach((label, index) => els.rasterBand.add(new Option(`${index + 1}: ${label}`, index + 1)));
  els.rasterMetadata.textContent = `${item.source} | ${item.stage} | ${item.units}. ${item.note}`;
  const rasterCrs = item.raster_crs;
  const plotCrs = item.plot_crs;
  els.rasterCrs.textContent = rasterCrs ?
    `Raster CRS: ${rasterCrs.label}\nRaster resolution: ${item.resolution.map(value => Number(value.toPrecision(6))).join(' × ')} ${item.resolution_units}\nPlot CRS: ${plotCrs.label}` :
    'CRS metadata unavailable. Refresh the TIFF list.';
  els.rasterCrsDetails.hidden = !rasterCrs;
  els.rasterCrsDetails.open = false;
  els.rasterCrsDefinition.textContent = rasterCrs ?
    `Raster projection parameters:\n${rasterCrs.proj4 || '(See WKT below)'}\n\nRaster WKT:\n${rasterCrs.wkt}\n\nPlot projection parameters:\n${plotCrs.proj4 || '(See WKT below)'}\n\nPlot WKT:\n${plotCrs.wkt}` : '';
  els.rasterPreviewStatus.textContent = 'Choose a band, then Preview TIFF. Click the plot to open it full size.';
  els.plotRaster.disabled = false;
  els.rasterBand.disabled = false;
}

async function loadRasterCatalogue() {
  const jobId = currentJobId;
  if (!jobId) return;
  const request = ++catalogueRequest;
  els.refreshRasters.disabled = true;
  els.rasterPreviewStatus.textContent = 'Reading completed TIFF headers...';
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}/rasters`);
    const data = await res.json();
    if (!res.ok) throw new Error(data.detail || `TIFF list failed (${res.status})`);
    if (request !== catalogueRequest || jobId !== currentJobId) return;
    const previous = els.rasterFile.value;
    rasterCatalogue = data.rasters.filter((item) => !item.error);
    els.rasterFile.replaceChildren();
    for (const stage of ['Prepared app grid', 'Prepared source grid', 'Native download']) {
      const group = document.createElement('optgroup');
      group.label = stage;
      rasterCatalogue.filter((item) => item.stage === stage).forEach((item) => {
        group.append(new Option(`${item.title} — ${item.file.split('/').pop()}`, item.file));
      });
      if (group.children.length) els.rasterFile.append(group);
    }
    els.rasterFile.disabled = !rasterCatalogue.length;
    els.plotRaster.disabled = !rasterCatalogue.length;
    els.rasterBand.disabled = !rasterCatalogue.length;
    if (rasterCatalogue.length) {
      if (rasterCatalogue.some((item) => item.file === previous)) els.rasterFile.value = previous;
      selectRaster();
      const unreadable = data.rasters.filter((item) => item.error).length;
      els.rasterPreviewStatus.textContent = `${rasterCatalogue.length} completed TIFFs available.${unreadable ? ` ${unreadable} unreadable file(s) omitted.` : ''} Choose a file and Preview TIFF.`;
    } else {
      els.rasterBand.replaceChildren();
      els.rasterMetadata.textContent = '';
      els.rasterCrs.textContent = '';
      els.rasterCrsDetails.hidden = true;
      els.rasterPreviewStatus.textContent = data.message;
    }
  } catch (err) {
    if (request === catalogueRequest && jobId === currentJobId) {
      els.rasterPreviewStatus.textContent = `${err}. The last successful preview is kept.`;
    }
  } finally {
    if (request === catalogueRequest && jobId === currentJobId) els.refreshRasters.disabled = false;
  }
}

async function plotSelectedRaster() {
  const jobId = currentJobId;
  const file = els.rasterFile.value;
  const band = els.rasterBand.value;
  const request = ++rasterRequest;
  els.plotRaster.disabled = true;
  els.rasterPreviewStatus.textContent = 'Preparing display-only TIFF plot...';
  try {
    const query = new URLSearchParams({ file, band });
    const res = await fetch(`${apiBase}/jobs/${jobId}/raster-preview?${query}`);
    if (!res.ok) {
      const error = await res.json();
      throw new Error(error.detail || `Preview failed (${res.status})`);
    }
    const blob = await res.blob();
    if (request !== rasterRequest || jobId !== currentJobId) return;
    const nextUrl = URL.createObjectURL(blob);
    if (rasterImageUrl) URL.revokeObjectURL(rasterImageUrl);
    rasterImageUrl = nextUrl;
    els.rasterImage.src = nextUrl;
    els.rasterImage.alt = `${file}, band ${band}, with catchment outlines and legend`;
    els.rasterImageLink.href = nextUrl;
    els.rasterImageLink.hidden = false;
    els.rasterPreviewStatus.textContent = `Showing ${file}, band ${band}. Missing values are pale grey; this plot does not establish input completeness.`;
  } catch (err) {
    if (request === rasterRequest && jobId === currentJobId) {
      els.rasterPreviewStatus.textContent = `${err}. The last successful preview is kept.`;
    }
  } finally {
    if (request === rasterRequest && jobId === currentJobId) els.plotRaster.disabled = !rasterCatalogue.length;
  }
}

function clearPreviewLayers() {
  if (catchmentLayer && mapRef) {
    mapRef.removeLayer(catchmentLayer);
    catchmentLayer = null;
  }
  if (domainLayer && mapRef) {
    mapRef.removeLayer(domainLayer);
    domainLayer = null;
  }
}

function updateMarker(lat, lon, fit = false) {
  if (!mapRef || !Number.isFinite(lat) || !Number.isFinite(lon)) {
    return;
  }

  const latlng = [lat, wrapLongitude(lon)];
  if (marker) {
    marker.setLatLng(latlng);
  } else {
    marker = L.marker(latlng).addTo(mapRef);
  }
  marker.setZIndexOffset(1000);

  if (fit) {
    mapRef.setView(latlng, Math.max(mapRef.getZoom(), 9));
  }
}

function wrapLongitude(longitude) {
  // Leaflet world copies can return coordinates outside the API's WGS84 range.
  if (longitude >= -180 && longitude <= 180) return longitude;
  return ((longitude + 180) % 360 + 360) % 360 - 180;
}

function setPreviewBusy(isBusy) {
  els.previewUpstream.disabled = isBusy;
  els.previewUpstream.textContent = isBusy ? 'Loading Upstream...' : 'Preview Upstream';
}

function combinedPreviewBounds() {
  const layers = [domainLayer, catchmentLayer].filter(Boolean);
  if (layers.length < 1) {
    return null;
  }

  return layers
    .map((layer) => layer.getBounds())
    .reduce((merged, bounds) => (merged ? merged.extend(bounds) : bounds), null);
}

function renderPreview(data, fitMap = true) {
  clearPreviewLayers();

  domainLayer = L.geoJSON(data.domain_geojson, {
    style: {
      color: '#145d86',
      weight: 2.4,
      fillColor: '#8fd2ef',
      fillOpacity: 0.16,
    },
  }).addTo(mapRef);

  if (data.subcatchments_geojson) {
    catchmentLayer = L.geoJSON(data.subcatchments_geojson, {
      style: {
        color: '#0f3853',
        weight: 1.1,
        fillColor: '#3aa0c5',
        fillOpacity: 0.05,
      },
      onEachFeature(feature, layer) {
        const props = feature.properties || {};
        const hybasId = props.HYBAS_ID || props.hybas_id || '-';
        const nextDown = props.NEXT_DOWN ?? '-';
        layer.bindTooltip(`HYBAS_ID: ${hybasId}<br>NEXT_DOWN: ${nextDown}`);
      },
    }).addTo(mapRef);
  }

  if (fitMap) {
    const bounds = combinedPreviewBounds();
    if (bounds && bounds.isValid()) {
      mapRef.fitBounds(bounds.pad(0.04));
    }
  }

  els.previewSummary.textContent = data.message;
}

async function previewUpstream(fitMap = true) {
  const latitude = Number.parseFloat(els.lat.value);
  const longitude = wrapLongitude(Number.parseFloat(els.lon.value));
  const hydrobasinsLevel = Number.parseInt(els.hucLevel.value, 10);

  if (!Number.isFinite(latitude) || !Number.isFinite(longitude) || !Number.isInteger(hydrobasinsLevel)) {
    els.previewSummary.textContent = 'Enter a valid point and HydroBASINS level first.';
    return;
  }

  els.lon.value = longitude.toFixed(6);
  updateMarker(latitude, longitude, false);

  if (previewController) {
    previewController.abort();
  }
  previewController = new AbortController();
  setPreviewBusy(true);
  els.previewSummary.textContent = 'Loading upstream preview...';

  try {
    const params = new URLSearchParams({
      latitude: String(latitude),
      longitude: String(longitude),
      hydrobasins_level: String(hydrobasinsLevel),
    });
    const res = await fetch(`${apiBase}/preview/upstream?${params.toString()}`, {
      signal: previewController.signal,
    });

    if (!res.ok) {
      const msg = await res.text();
      throw new Error(`Preview failed (${res.status}): ${msg}`);
    }

    const data = await res.json();
    renderPreview(data, fitMap);
  } catch (err) {
    if (err && err.name === 'AbortError') {
      return;
    }
    clearPreviewLayers();
    els.previewSummary.textContent = String(err);
  } finally {
    setPreviewBusy(false);
  }
}

async function loadJobPreview(jobId, fitMap = false) {
  if (!jobId) {
    return;
  }

  setPreviewBusy(true);
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}/preview/upstream`);
    if (!res.ok) {
      return;
    }
    const data = await res.json();
    renderPreview(data, fitMap);
  } catch (err) {
    // Ignore missing previews while polling old jobs.
  } finally {
    setPreviewBusy(false);
  }
}

function makeMap() {
  mapRef = L.map('map', { worldCopyJump: true }).setView([34.93, -82.26], 7);
  L.tileLayer('https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png', {
    maxZoom: 19,
    attribution: '&copy; OpenStreetMap contributors',
  }).addTo(mapRef);

  mapRef.on('click', (evt) => {
    const { lat } = evt.latlng;
    const lng = wrapLongitude(evt.latlng.lng);
    els.lat.value = lat.toFixed(6);
    els.lon.value = lng.toFixed(6);
    updateMarker(lat, lng, false);
    previewUpstream(true);
  });

  const lat0 = Number.parseFloat(els.lat.value);
  const lon0 = Number.parseFloat(els.lon.value);
  if (Number.isFinite(lat0) && Number.isFinite(lon0)) {
    updateMarker(lat0, lon0, false);
  }
}

function payloadFromForm() {
  const longitude = wrapLongitude(Number.parseFloat(els.lon.value));
  if (Number.isFinite(longitude)) els.lon.value = longitude.toFixed(6);
  return {
    output_format: els.outputFormat.value,
    latitude: Number.parseFloat(els.lat.value),
    longitude,
    start_date: els.startDate.value,
    end_date: els.endDate.value,
    spatial_unit: els.spatialUnit.value,
    aggregate_by_landcover: Boolean(els.aggregateByLandcover.checked),
    hydrobasins_level: Number.parseInt(els.hucLevel.value, 10),
    grid_cell_size_m: Number.parseInt(els.gridCellSizeM.value, 10),
    scale_m: Number.parseInt(els.scaleM.value, 10),
    land_cover_product: els.landCoverProduct.value,
    land_cover_year: els.landCoverProduct.value === 'modis_igbp' && els.landCoverYear.value.trim() ? Number.parseInt(els.landCoverYear.value, 10) : null,
    dry_run: Boolean(els.dryRun.checked),
    dataset_options: {
      prism: Boolean(els.optPrism.checked),
      daymet: Boolean(els.optDaymet.checked),
      gridmet_eto: Boolean(els.optGridmet.checked),
      lai: Boolean(els.optLai.checked),
      soil: Boolean(els.optSoil.checked),
      impervious: Boolean(els.optImp.checked),
    },
    assets: {
      lai_collection_id: els.laiCollection.value.trim(),
      lai_band: els.laiBand.value.trim(),
      soil_image_id: els.soilImage.value.trim(),
      impervious_image_id: els.impImage.value.trim(),
    },
  };
}

function setStatus(data) {
  els.jobId.textContent = data.job_id || currentJobId || '-';
  els.jobStatus.textContent = data.status || 'unknown';
  const pct = Math.max(0, Math.min(100, Math.round((Number(data.progress || 0)) * 100)));
  els.jobProgress.textContent = `${pct}%`;
  els.jobMessage.textContent = data.message || '';
  els.resumeJob.disabled = data.status !== 'failed';

  if (data.status === 'completed') {
    els.downloadLink.classList.remove('disabled');
    els.downloadLink.href = `${apiBase}/jobs/${currentJobId}/download`;
  } else {
    els.downloadLink.classList.add('disabled');
    els.downloadLink.href = '#';
  }

  if (currentJobId && ['running', 'postprocessing', 'completed'].includes(data.status)) {
    els.downloadUpstreamGeojson.classList.remove('disabled');
    els.downloadUpstreamGeojson.href = `${apiBase}/jobs/${currentJobId}/download/upstream-geojson`;
  } else {
    els.downloadUpstreamGeojson.classList.add('disabled');
    els.downloadUpstreamGeojson.href = '#';
  }
}

async function fetchLogs(jobId) {
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}/logs`);
    if (!res.ok) {
      return;
    }
    const text = await res.text();
    els.logs.textContent = text;
    els.logs.scrollTop = els.logs.scrollHeight;
  } catch (err) {
    // Silent log fetch failures while polling.
  }
}

async function loadRouting() {
  const jobId = currentJobId;
  els.routingStatus.textContent = 'Reading saved HydroBASINS routing...';
  for (const link of [els.downloadRouting, els.downloadRoutingOutlets]) {
    link.classList.add('disabled');
    link.href = '#';
  }
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}/routing`);
    const data = await res.json();
    if (jobId !== currentJobId) return;
    if (!res.ok) throw new Error(data.detail || `Routing failed (${res.status})`);
    els.routingStatus.textContent = `${data.catchment_count} catchments; ${data.link_count} internal FROM/TO links. Outlet WS_ID: ${data.outlet_ws_id}. External NEXT_DOWN is kept separately. Topology supports area-weighted accumulation, not travel-time routing.`;
    els.downloadRouting.href = `${apiBase}/jobs/${jobId}/download/routing`;
    els.downloadRoutingOutlets.href = `${apiBase}/jobs/${jobId}/download/routing?outlets=true`;
    for (const link of [els.downloadRouting, els.downloadRoutingOutlets]) link.classList.remove('disabled');
  } catch (err) {
    if (jobId === currentJobId) els.routingStatus.textContent = `Routing unavailable: ${err.message}`;
  }
}

function stopPolling() {
  if (pollTimer) {
    clearInterval(pollTimer);
    pollTimer = null;
  }
}

async function pollJob(jobId) {
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}`);
    if (!res.ok) {
      throw new Error(`Status request failed (${res.status})`);
    }
    const data = await res.json();
    if (jobId !== currentJobId) return;
    setStatus(data);
    // Refresh at completion/failure, not every five-second status poll.
    if (rasterJobStatus && data.status !== rasterJobStatus && ['completed', 'failed'].includes(data.status)) {
      loadRasterCatalogue();
      loadRouting();
    }
    rasterJobStatus = data.status;
    await fetchLogs(jobId);
    if (data.status === 'completed' || data.status === 'failed') {
      stopPolling();
    }
  } catch (err) {
    els.jobMessage.textContent = String(err);
    stopPolling();
  }
}

function startPolling(jobId) {
  stopPolling();
  if (currentJobId !== jobId) {
    ++rasterRequest;
    ++catalogueRequest;
    rasterCatalogue = [];
    rasterJobStatus = '';
    els.rasterFile.replaceChildren(new Option('Loading TIFF list...', ''));
    els.rasterBand.replaceChildren();
    els.rasterFile.disabled = true;
    els.rasterBand.disabled = true;
    els.plotRaster.disabled = true;
    els.rasterMetadata.textContent = '';
    els.rasterCrs.textContent = '';
    els.rasterCrsDetails.hidden = true;
    els.rasterImageLink.hidden = true;
    if (rasterImageUrl) URL.revokeObjectURL(rasterImageUrl);
    rasterImageUrl = '';
  }
  currentJobId = jobId;
  loadRouting();
  els.refreshRasters.disabled = false;
  loadRasterCatalogue();
  els.resumeJob.disabled = true;
  loadJobPreview(jobId, true);
  pollJob(jobId);
  pollTimer = setInterval(() => pollJob(jobId), pollMs);
}

async function submitJob() {
  const payload = payloadFromForm();
  els.jobMessage.textContent = 'Submitting job...';

  try {
    const res = await fetch(`${apiBase}/jobs`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(payload),
    });

    if (!res.ok) {
      const msg = await res.text();
      throw new Error(`Submit failed (${res.status}): ${msg}`);
    }

    const out = await res.json();
    els.existingJobId.value = out.job_id;
    startPolling(out.job_id);
  } catch (err) {
    els.jobMessage.textContent = String(err);
  }
}

function loadExistingJob() {
  const jobId = els.existingJobId.value.trim();
  if (!jobId) {
    els.jobMessage.textContent = 'Enter a job ID first.';
    return;
  }
  startPolling(jobId);
}

async function resumeJob() {
  if (!currentJobId || els.resumeJob.disabled) return;
  const jobId = currentJobId;
  els.resumeJob.disabled = true;
  els.jobMessage.textContent = 'Resuming saved job; keeping completed downloads...';
  try {
    const res = await fetch(`${apiBase}/jobs/${jobId}/resume`, { method: 'POST' });
    const out = await res.json();
    if (!res.ok) throw new Error(out.detail || `Resume failed (${res.status})`);
    els.existingJobId.value = out.job_id;
    startPolling(out.job_id);
  } catch (err) {
    await pollJob(jobId);
    els.jobMessage.textContent = String(err);
  }
}

function wireEvents() {
  function updateOutputControls() {
    const spatial = els.outputFormat.value === 'spatial_rasters';
    els.landCoverProduct.disabled = !spatial;
    els.landCoverYear.disabled = !spatial || els.landCoverProduct.value !== 'modis_igbp';
    for (const key of ['spatialUnit','gridCellSizeM','dryRun','aggregateByLandcover',
      'optPrism','optDaymet','optGridmet','optLai','optSoil','optImp',
      'laiCollection','laiBand','soilImage','impImage']) els[key].disabled = spatial;
  }
  els.outputFormat.addEventListener('change', updateOutputControls);
  els.landCoverProduct.addEventListener('change', updateOutputControls);
  updateOutputControls();
  els.previewUpstream.addEventListener('click', () => previewUpstream(true));
  els.submitJob.addEventListener('click', submitJob);
  els.loadJob.addEventListener('click', loadExistingJob);
  els.resumeJob.addEventListener('click', resumeJob);
  els.refreshRasters.addEventListener('click', loadRasterCatalogue);
  els.plotRaster.addEventListener('click', plotSelectedRaster);
  els.rasterFile.addEventListener('change', selectRaster);
  els.rasterBand.addEventListener('change', () => {
    ++rasterRequest;
    els.plotRaster.disabled = !rasterCatalogue.length;
    els.rasterPreviewStatus.textContent = 'Band changed. Click Preview TIFF to update the plot.';
  });
  els.lat.addEventListener('change', () => updateMarker(Number.parseFloat(els.lat.value), Number.parseFloat(els.lon.value), false));
  els.lon.addEventListener('change', () => updateMarker(Number.parseFloat(els.lat.value), Number.parseFloat(els.lon.value), false));
}

makeMap();
wireEvents();
