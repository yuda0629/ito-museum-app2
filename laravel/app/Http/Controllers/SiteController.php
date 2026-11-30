<?php

namespace App\Http\Controllers;

use App\Models\Site;
use Illuminate\Database\Eloquent\Collection;
use Illuminate\Http\RedirectResponse;
use Illuminate\Http\Request;
use Illuminate\View\View;

class SiteController extends Controller
{
    private const PER_PAGE = 10;

    public function index(Request $request): View|RedirectResponse
    {
        $filters = [
            'q' => $this->stringQuery($request, 'q'),
            'type' => $this->stringQuery($request, 'type'),
            'period_group' => $this->stringQuery($request, 'period_group'),
        ];

        $query = Site::query()
            ->keyword($filters['q'])
            ->ofType($filters['type'])
            ->ofPeriodGroup($filters['period_group'])
            ->orderBy('id');

        $sites = (clone $query)->paginate(self::PER_PAGE)->withQueryString();

        // 最終ページより後ろ（?page=99 など）は、件数表示と「該当なし」が食い違うので最終ページへ送る。
        if ($sites->currentPage() > $sites->lastPage()) {
            return redirect()->route('sites.index', [...$request->query(), 'page' => $sites->lastPage()]);
        }

        return view('sites.index', [
            'sites' => $sites,
            'mapSites' => $this->toMapData($query->get()),
            'types' => Site::typeOptions(),
            'periodGroups' => Site::periodGroupOptions(),
            'filters' => $filters,
        ]);
    }

    public function show(Site $site): View
    {
        return view('sites.show', [
            'site' => $site,
            'mapSites' => $this->toMapData(new Collection([$site])),
        ]);
    }

    /** 配列などで渡された不正なクエリ値は「指定なし」として扱う。 */
    private function stringQuery(Request $request, string $key): ?string
    {
        $value = $request->query($key);

        return is_string($value) ? trim($value) : null;
    }

    /**
     * 地図描画用の JSON に渡す形へ変換する。
     *
     * @param  Collection<int, Site>  $sites
     * @return list<array{id: int, name: string, type: string, period: string, lat: float, lng: float, color: string, url: string}>
     */
    private function toMapData(Collection $sites): array
    {
        return $sites->map(fn (Site $site) => [
            'id' => $site->id,
            'name' => $site->name,
            'type' => $site->type,
            'period' => $site->period,
            'lat' => $site->lat,
            'lng' => $site->lng,
            'color' => $site->marker_color,
            'url' => route('sites.show', $site),
        ])->values()->all();
    }
}
