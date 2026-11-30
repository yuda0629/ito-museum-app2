<?php

return [
    /*
    | 管理画面（/admin）を使えるかどうか。
    | データを書き込めない環境（イメージに SQLite を焼き込んだ AWS Lambda など）では false にする。
    */
    'enabled' => (bool) env('ADMIN_ENABLED', true),
];
