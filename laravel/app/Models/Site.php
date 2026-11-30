<?php

namespace App\Models;

use Database\Factories\SiteFactory;
use Illuminate\Database\Eloquent\Attributes\Scope;
use Illuminate\Database\Eloquent\Builder;
use Illuminate\Database\Eloquent\Casts\Attribute;
use Illuminate\Database\Eloquent\Factories\HasFactory;
use Illuminate\Database\Eloquent\Model;
use Illuminate\Support\Str;

/**
 * 伊都国の遺跡 1 件。
 *
 * @property string $name
 * @property float $lat
 * @property float $lng
 * @property string $type
 * @property string $period
 * @property string $description
 * @property string $period_group
 * @property-read string $marker_color
 */
class Site extends Model
{
    /** @use HasFactory<SiteFactory> */
    use HasFactory;

    protected $fillable = [
        'name', 'lat', 'lng', 'type', 'period', 'description', 'period_group',
    ];

    /**
     * 種類に含まれる語 → ピン色。Python 版 get_marker_color と同じ判定順。
     *
     * @var array<int, array{0: list<string>, 1: string}>
     */
    private const MARKER_RULES = [
        [['王墓', '墳'], 'red'],
        [['首長墓'], 'orange'],
        [['集落'], 'blue'],
        [['祭祀'], 'purple'],
        [['寺', '社'], 'pink'],
        [['工房'], 'cadetblue'],
        [['港湾'], 'lightblue'],
        [['行政'], 'darkgreen'],
        [['防衛'], 'gray'],
    ];

    private const DEFAULT_MARKER_COLOR = 'green';

    protected function casts(): array
    {
        return [
            'lat' => 'float',
            'lng' => 'float',
        ];
    }

    protected function markerColor(): Attribute
    {
        return Attribute::get(function (): string {
            foreach (self::MARKER_RULES as [$needles, $color]) {
                if (Str::contains((string) $this->type, $needles)) {
                    return $color;
                }
            }

            return self::DEFAULT_MARKER_COLOR;
        });
    }

    /** 遺跡名・種類・時代・説明の部分一致。LIKE のワイルドカードはエスケープする。 */
    #[Scope]
    protected function keyword(Builder $query, ?string $keyword): void
    {
        $keyword = trim((string) $keyword);
        if ($keyword === '') {
            return;
        }

        $like = '%'.addcslashes($keyword, '\\%_').'%';

        // SQLite の LIKE には既定のエスケープ文字がないため、ESCAPE を明示して MySQL と挙動をそろえる。
        $query->where(function (Builder $q) use ($like) {
            foreach (['name', 'type', 'period', 'description'] as $column) {
                $q->orWhereRaw($q->getGrammar()->wrap($column).' like ? escape ?', [$like, '\\']);
            }
        });
    }

    #[Scope]
    protected function ofType(Builder $query, ?string $type): void
    {
        if (filled($type)) {
            $query->where('type', $type);
        }
    }

    #[Scope]
    protected function ofPeriodGroup(Builder $query, ?string $periodGroup): void
    {
        if (filled($periodGroup)) {
            $query->where('period_group', $periodGroup);
        }
    }

    /** @return list<string> */
    public static function typeOptions(): array
    {
        return static::query()->distinct()->orderBy('type')->pluck('type')->all();
    }

    /** @return list<string> */
    public static function periodGroupOptions(): array
    {
        return static::query()->distinct()->orderBy('period_group')->pluck('period_group')->all();
    }
}
