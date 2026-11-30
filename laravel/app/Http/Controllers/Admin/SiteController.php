<?php

namespace App\Http\Controllers\Admin;

use App\Http\Controllers\Controller;
use App\Http\Requests\Admin\SiteRequest;
use App\Models\Site;
use Illuminate\Http\RedirectResponse;
use Illuminate\Http\Request;
use Illuminate\View\View;

class SiteController extends Controller
{
    private const PER_PAGE = 20;

    public function index(Request $request): View
    {
        $q = is_string($request->query('q')) ? trim($request->query('q')) : null;

        return view('admin.sites.index', [
            'sites' => Site::query()->keyword($q)->orderBy('id')->paginate(self::PER_PAGE)->withQueryString(),
            'q' => $q,
        ]);
    }

    public function create(): View
    {
        return view('admin.sites.create', ['site' => new Site]);
    }

    public function store(SiteRequest $request): RedirectResponse
    {
        $site = Site::create($request->validated());

        return redirect()->route('admin.sites.index')->with('status', "「{$site->name}」を登録しました。");
    }

    public function edit(Site $site): View
    {
        return view('admin.sites.edit', ['site' => $site]);
    }

    public function update(SiteRequest $request, Site $site): RedirectResponse
    {
        $site->update($request->validated());

        return redirect()->route('admin.sites.index')->with('status', "「{$site->name}」を更新しました。");
    }

    public function destroy(Site $site): RedirectResponse
    {
        $site->delete();

        return redirect()->route('admin.sites.index')->with('status', "「{$site->name}」を削除しました。");
    }
}
