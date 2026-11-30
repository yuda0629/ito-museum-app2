<?php

namespace Database\Factories;

use App\Models\Site;
use Illuminate\Database\Eloquent\Factories\Factory;

/**
 * @extends Factory<Site>
 */
class SiteFactory extends Factory
{
    public function definition(): array
    {
        return [
            'name' => fake()->unique()->numerify('テスト遺跡####'),
            'lat' => fake()->randomFloat(4, 33.50, 33.65),
            'lng' => fake()->randomFloat(4, 130.08, 130.25),
            'type' => '集落',
            'period' => '弥生時代',
            'description' => 'テスト用の遺跡',
            'period_group' => '弥生時代',
        ];
    }
}
