A command or event named like a sealed alias type would give two modules one
name in the domain file: the command steps aside as <name>_command, the event
as <name>_event, and each keeps its wire name.

  $ cat > browser.json << 'EOF'
  > {"domains":[{"domain":"Demo","types":[
  >   {"id":"Thing","type":"string"}
  > ],"commands":[
  >   {"name":"thing"}
  > ],"events":[
  >   {"name":"thing"}
  > ]}]}
  > EOF
  $ echo '{"domains":[]}' > js.json
  $ mkdir out && cdp-gen generate browser.json js.json out Demo > /dev/null
  $ grep -E "^module|let name" out/cdp_demo.ml
  module Thing_command = struct
  let name = "Demo.thing"
  module Thing_event = struct
  let name = "Demo.thing"

When the fallback name is taken too, generation stops and names the clash.

  $ cat > browser.json << 'EOF'
  > {"domains":[{"domain":"Demo","types":[
  >   {"id":"Thing","type":"string"},
  >   {"id":"ThingCommand","type":"string"}
  > ],"commands":[
  >   {"name":"thing"}
  > ]}]}
  > EOF
  $ cdp-gen generate browser.json js.json out Demo
  cdp-gen: module name collision in Demo: Thing_command
  [1]
