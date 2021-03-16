<?php
$v = '{"ver":1,"fecha":"2020-10-13","cuit":30000000007,"ptoVta":10,"tipoCmp":1,"nroCmp":94,"importe":12100,"moneda":"DOL","ctz":65,"tipoDocRec":80,"nroDocRec":20000000001,"tipoCodAut":"E","codAut":70417054367476}';
echo base64_encode($v);
?>
<!--
		$b64 = base64_encode('{"ver":1,"fecha":"'.$this->fecha_hora->format('Y-m-d').'","cuit":'.config('afip.cuit').',"ptoVta":'.$this->pv.',"tipoCmp":'.$this->tc.',"nroCmp":'.$this->numcomp.',"importe":'.$this->total.',"moneda":"PES","ctz":1,"tipoDocRec":'.$this->td.',"nroDocRec":'.$this->doc.',"tipoCodAut":"E","codAut":'.$this->cae.'}');

		QrCode::size(500)
				->format('png')
				->generate('https://www.afip.gob.ar/fe/qr/?p='.$b64,storage_path('app/public/qrfe/'.$this->id.'.png'));

-->