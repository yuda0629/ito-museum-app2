<?php

namespace App\Http\Controllers\Api\V1;

use App\Http\Controllers\Controller;
use App\Http\Requests\Api\V1\SiteIndexRequest;
use App\Http\Resources\SiteResource;
use App\Models\Site;
use Illuminate\Http\Resources\Json\AnonymousResourceCollection;

class SiteController extends Controller
{
    public function index(SiteIndexRequest $request): AnonymousResourceCollection
    {
        $sites = Site::query()
            ->keyword($request->validated('q'))
            ->ofType($request->validated('type'))
            ->ofPeriodGroup($request->validated('period_group'))
            ->orderBy('id')
            ->paginate($request->perPage())
            ->withQueryString();

        return SiteResource::collection($sites);
    }

    public function show(Site $site): SiteResource
    {
        return new SiteResource($site);
    }
}
