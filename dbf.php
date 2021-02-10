<?php

// abrir en modo s¢lo lectura
$db = dbase_open('test.dbf', 0);

if ($db) {
  // leer alguna informaci¢n ..
  $n£mero_registros = dbase_numrecords($db);
  for ($i = 1; $i <= $n£mero_registros; $i++) {
      $fila = dbase_get_record_with_names($db, $i);
      echo "Member #$i: " . trim($fila['XXX']) . "\n";
  }
  dbase_close($db);
}

?>
