<?php

require_once('vendor/autoload.php');

use SimpleSoftwareIO\QrCode\Generator;

$qrcode = new Generator;
$qrcode->format('png')->size(500)->generate('Make a qrcode without Laravel!','qr.png');


?>