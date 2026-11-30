import L from 'leaflet';

/** 遺跡が 1 件もないときに表示する、伊都国（糸島市）周辺の中心座標。 */
const ITO_CENTER = [33.57, 130.2];

/**
 * ポップアップの中身を DOM で組み立てる（遺跡名などを HTML として解釈させない）。
 *
 * @param {{name: string, type: string, period: string, url: string}} site
 */
function popupContent(site) {
    const root = document.createElement('div');

    const link = document.createElement('a');
    link.href = site.url;
    link.textContent = site.name;
    link.className = 'font-semibold text-amber-800';

    const meta = document.createElement('div');
    meta.textContent = `${site.type} / ${site.period}`;
    meta.className = 'text-xs text-stone-600';

    root.append(link, meta);

    return root;
}

/**
 * data-sites 属性の JSON から遺跡のピンを描画する。
 *
 * @param {HTMLElement} el
 */
export function initSiteMap(el) {
    const sites = JSON.parse(el.dataset.sites ?? '[]');

    const map = L.map(el, { scrollWheelZoom: false });

    L.tileLayer('https://tile.openstreetmap.org/{z}/{x}/{y}.png', {
        maxZoom: 19,
        attribution: '&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors',
    }).addTo(map);

    // ベクターのピンは地図の表示範囲が決まってからでないと描画位置を計算できないため、先に範囲を決める。
    const latLngs = sites.map((site) => [site.lat, site.lng]);

    if (latLngs.length === 0) {
        map.setView(ITO_CENTER, 12);
    } else if (latLngs.length === 1) {
        map.setView(latLngs[0], 15);
    } else {
        map.fitBounds(L.latLngBounds(latLngs), { padding: [24, 24] });
    }

    sites.forEach((site) => {
        L.circleMarker([site.lat, site.lng], {
            radius: 8,
            color: site.color,
            fillColor: site.color,
            fillOpacity: 0.8,
            weight: 2,
        })
            .bindPopup(popupContent(site))
            .addTo(map);
    });
}

document.querySelectorAll('#site-map').forEach(initSiteMap);
