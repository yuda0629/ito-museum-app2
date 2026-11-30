<?php

use Illuminate\Database\Migrations\Migration;
use Illuminate\Database\Schema\Blueprint;
use Illuminate\Support\Facades\Schema;

/**
 * 遺跡名の一意制約を厳密な比較にする。
 *
 * 既定の utf8mb4_unicode_ci では「はら／ばら」「あ／ア」「ア／ｱ」が同一視され、
 * 別の遺跡が一意制約に衝突したり、シーダーの upsert で上書きされたりする。
 */
return new class extends Migration
{
    public function up(): void
    {
        if (! $this->supportsCollation()) {
            return;
        }

        Schema::table('sites', function (Blueprint $table) {
            $table->string('name')->collation('utf8mb4_bin')->change();
        });
    }

    public function down(): void
    {
        if (! $this->supportsCollation()) {
            return;
        }

        Schema::table('sites', function (Blueprint $table) {
            $table->string('name')->collation('utf8mb4_unicode_ci')->change();
        });
    }

    private function supportsCollation(): bool
    {
        return in_array(Schema::getConnection()->getDriverName(), ['mysql', 'mariadb'], true);
    }
};
