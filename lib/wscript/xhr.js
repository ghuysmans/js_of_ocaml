//Provides: caml_xmlhttprequest_create
function caml_xmlhttprequest_create(unit){
  return new globalThis.ActiveXObject("Msxml2.ServerXMLHTTP");
}
