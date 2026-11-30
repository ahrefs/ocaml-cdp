make_params asks for every required field with ~name, a required list too, and
for every optional field with ?name. A trailing () comes when a field is
optional or a list; a named type that is a list (Quad) counts as a plain field.

  $ cat > browser.json << 'EOF2'
  > {"domains":[{"domain":"Demo","commands":[
  >   {"name":"setCookies","parameters":[
  >     {"name":"cookies","type":"array","items":{"type":"string"}}
  >   ]},
  >   {"name":"getCookies","parameters":[
  >     {"name":"urls","type":"array","items":{"type":"string"},"optional":true}
  >   ]},
  >   {"name":"mixed","parameters":[
  >     {"name":"name","type":"string"},
  >     {"name":"tags","type":"array","items":{"type":"string"}},
  >     {"name":"limit","type":"integer","optional":true}
  >   ]},
  >   {"name":"plain","parameters":[
  >     {"name":"name","type":"string"}
  >   ]},
  >   {"name":"setModes","parameters":[
  >     {"name":"modes","type":"array","items":{"type":"string","enum":["fast","slow"]}}
  >   ]},
  >   {"name":"setQuad","parameters":[
  >     {"name":"quad","$ref":"Quad"}
  >   ]}
  > ],"types":[
  >   {"id":"Quad","type":"array","items":{"type":"number"}}
  > ]}]}
  > EOF2
  $ echo '{"domains":[]}' > js.json
  $ mkdir out && cdp-gen generate browser.json js.json out Demo > /dev/null
  $ grep "let make_params" out/cdp_demo.ml
  let make_params ~cookies () : params = { cookies }
  let make_params ?urls () : params = { urls }
  let make_params ~name ~tags ?limit () : params = { name; tags; limit }
  let make_params ~name : params = { name }
  let make_params ~modes () : params = { modes }
  let make_params ~quad : params = { quad }
