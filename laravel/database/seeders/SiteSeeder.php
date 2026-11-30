<?php

namespace Database\Seeders;

use App\Models\Site;
use Illuminate\Database\Seeder;
use RuntimeException;

/**
 * database/data/ito_sites.csv（data/ito_sites_master.csv のコピー）を取り込む。
 * 遺跡名をキーに upsert するので、何度実行しても重複しない。
 */
class SiteSeeder extends Seeder
{
    private const UTF8_BOM = "\u{FEFF}";

    public function run(): void
    {
        $now = now();

        $rows = array_map(fn (array $row) => [
            'name' => $row['name'],
            'lat' => (float) $row['lat'],
            'lng' => (float) $row['lng'],
            'type' => $row['type'],
            'period' => $row['period'],
            'description' => $row['desc'],
            'period_group' => $row['period_clean'],
            'created_at' => $now,
            'updated_at' => $now,
        ], $this->readCsv(database_path('data/ito_sites.csv')));

        Site::upsert(
            $rows,
            ['name'],
            ['lat', 'lng', 'type', 'period', 'description', 'period_group', 'updated_at'],
        );
    }

    /** @return list<array<string, string>> */
    private function readCsv(string $path): array
    {
        $handle = fopen($path, 'r');
        if ($handle === false) {
            throw new RuntimeException("CSV を開けません: {$path}");
        }

        try {
            $header = fgetcsv($handle, escape: '');
            if ($header === false) {
                throw new RuntimeException("CSV が空です: {$path}");
            }
            $header[0] = str_replace(self::UTF8_BOM, '', $header[0]);

            $rows = [];
            while (($values = fgetcsv($handle, escape: '')) !== false) {
                if ($values === [null]) {
                    continue; // 空行
                }
                $rows[] = array_combine($header, $values);
            }

            return $rows;
        } finally {
            fclose($handle);
        }
    }
}
