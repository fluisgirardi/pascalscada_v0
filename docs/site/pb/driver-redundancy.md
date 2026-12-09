##### Introdução

Vários processos, numa máquina ou em várias, rodam a mesma aplicação com os mesmos drivers de protocolo. Com a redundância só um deles, o **mestre**, fala com o equipamento (CLP, servidor OPC UA, broker MQTT…); os outros são **seguidores**: seus tags recebem os valores que o mestre lê, suas escritas e leituras são feitas pelo mestre e, quando o mestre sai, um deles assume.

Usos típicos:

- Uma segunda instância da IHM na mesma máquina (ou uma por sessão remota, como faz o lazWebDesktop) sem abrir uma segunda conexão com o CLP — portas seriais são exclusivas e muitos CLPs limitam as conexões.
- Duas (ou mais) estações SCADA em que uma estação reserva assume quando a principal falha, ainda com uma única conexão com cada CLP.

Tudo é por driver: cada driver se elege sozinho, então um processo pode ser o mestre de um CLP e seguidor de outro.

##### Começo rápido (uma máquina)

No driver, no Object Inspector:

| Propriedade | Valor |
|---|---|
| `Redundancy.Mode` | `rmAuto` |
| `Redundancy.Group` | um nome para o grupo, por exemplo `linha1-clp` (vazio: `<executável>/<form>.<driver>`, então o mesmo programa se elege consigo mesmo) |

Rode o programa duas vezes. O primeiro processo vira o mestre e conecta; o segundo segue. Feche (ou mate) o primeiro e o segundo assume em bem menos de um segundo. Nada mais muda no projeto: tags, controles da IHM, escalas e eventos funcionam como antes.

O exemplo `examples/laz_redundancy` mostra isso funcionando (veja o fim da página).

##### Modos e papéis

`Redundancy.Mode`:

| Modo | Comportamento |
|---|---|
| `rmDisabled` (padrão) | Sem redundância: o driver trabalha sozinho (papel `rrStandalone`). |
| `rmAuto` | Vira o mestre quando não há um; senão, segue. |
| `rmPreferMaster` | Como `rmAuto`, mas quando encontra outro mestre segue-o por `PreemptDelay` ms e depois pede que ele passe o papel. |
| `rmFollowerOnly` | Nunca vira o mestre; sem mestre, continua procurando um. |

`RedundancyRole` (somente leitura) é `rrStandalone`, `rrElecting` (procurando o mestre), `rrMaster` ou `rrFollower`. `OnRedundancyRoleChange` é chamado na thread principal quando ele muda.

Outras propriedades de `Redundancy`:

| Propriedade | Padrão | Significado |
|---|---|---|
| `RequestTimeout` | 5000 | ms que um seguidor espera o mestre responder uma escrita ou leitura. |
| `RetryInterval` | 200 | ms entre duas tentativas de achar (ou virar) o mestre. |
| `PreemptDelay` | 2000 | `rmPreferMaster`: quanto tempo segue antes de pedir o papel. |
| `SharedSecret` | vazio | Veja [Segurança](#security). |
| `Transport` | vazio | Vazio: os processos desta máquina. Um `TRedundancyManager`: entre máquinas. |

###### Variáveis de ambiente

| Variável | Efeito |
|---|---|
| `PASCALSCADA_REDUNDANCY` | `auto`, `master` (= prefere ser mestre) ou `follower`: troca o `Redundancy.Mode` de todo driver cujo modo não é `rmDisabled`. |
| `PASCALSCADA_REDUNDANCY_SECRET` | Troca o `Redundancy.SharedSecret` de todo driver. |
| `PASCALSCADA_REDUNDANCY_HOST` | Qual item de `TRedundancyManager.Hosts` é esta máquina (vence `ThisHost`). |

Assim o mesmo executável pode ser iniciado como mestre preferido numa máquina e como seguidor puro em outro lugar, sem recompilar. No código, a variável global `RedundancyModeOverride` (unit `redundancytypes`) faz o mesmo que `PASCALSCADA_REDUNDANCY`; atribua-a antes de os formulários serem criados.

Um driver com `rmDisabled` nunca é afetado por essas trocas: a redundância é algo que o projeto liga, driver por driver.

##### O que um seguidor faz

**Tags.** Um seguidor mantém seus tags normalmente. Para cada tag o mestre cria uma cópia interna (compartilhada por todos os seguidores que pedem o mesmo endereço), lê-a no menor tempo de atualização pedido e envia valor, qualidade e idade aos seguidores. O seguidor carimba os valores quando eles chegam. Sem mestre os tags informam `ioGatewayUnavailable`.

**Escritas e leituras.** Uma escrita (assíncrona pelo tag ou síncrona pelo driver) e uma leitura síncrona vão para o mestre, que as faz no equipamento e devolve o resultado. Sem mestre, ou depois de `RequestTimeout`, o resultado é `ioGatewayUnavailable`. Uma escrita que estava em andamento quando o mestre morreu **não** é repetida pelo novo mestre: a aplicação decide se a repete.

**A [porta de comunicação](/pb/communication-ports/).** A porta de um seguidor nunca abre o equipamento: ela fica *em espera* (`RedundancyStandby = True`). `Active` guarda o que o projeto pediu, então a porta abre sozinha quando este processo assume (e fecha de novo quando ele passa o papel). Enquanto está em espera:

- `ReallyActive` diz se **o mestre** está conectado ao equipamento (falso sem mestre), então os indicadores de estado continuam funcionando;
- `OnCommPortOpened` dispara quando o mestre alcança o equipamento, `OnCommPortDisconnected` quando ele o perde ou o mestre sai, e `OnCommPortClosed` quando `Active` vira falso. Só as mudanças disparam eventos.

Uma porta compartilhada com um driver que não é redundante fica aberta. Uma porta com vários drivers só fica em espera enquanto nenhum deles pode usar o equipamento.

**Drivers sem porta** (OPC UA, MQTT, Codesys) derrubam a sessão quando viram seguidores e conectam na hora quando viram o mestre. `DeviceConnected` no driver responde o estado da conexão do mestre num seguidor e o estado do próprio driver nos outros casos.

Em tempo de projeto não há redundância: a IDE sempre fala com o equipamento (Tag Builders, navegação).

##### Eleição dentro de uma máquina

O transporte padrão usa o sistema operacional:

| SO | Eleição | Canal |
|---|---|---|
| Linux | socket Unix abstrato (liberado pelo kernel quando o processo morre) | o mesmo socket; o usuário do outro lado é conferido com `SO_PEERCRED` |
| FreeBSD, macOS | `flock` num arquivo de uma pasta 0700 do usuário | um socket Unix nessa pasta |
| Windows | mutex nomeado `Local\pascalscada-redundancy-<hash>` | named pipe (E/S overlapped) |

O nome do ponto de encontro é um hash do grupo, então qualquer nome de grupo vale. Um processo que cai libera o grupo na hora: não há timeout a esperar.

No Windows o mutex é por sessão de logon (`Local\`): processos de sessões Windows diferentes (RDS) não se elegem uns contra os outros. Os seguidores se ligam pelo pipe, cujo nome é global, então processos `rmFollowerOnly` em outras sessões funcionam.

##### Entre máquinas: TRedundancyManager {#TRedundancyManager}

Ponha um `TRedundancyManager` (paleta Utils) no projeto e aponte o `Redundancy.Transport` dos drivers para ele. Cada driver continua se elegendo pelo seu `Redundancy.Group`; o gerenciador decide **em qual máquina** fica o mestre de cada grupo e, dentro dela, os processos se elegem como descrito acima.

```
   máquina pc1 (prioridade 2)                máquina pc2 (prioridade 1)
 ┌────────────────────────────┐            ┌────────────────────────────┐
 │ processo A: mestre ─── CLP │            │ processo C: seguidor       │
 │ processo B: seguidor local │            │ processo D: seguidor       │
 │ gateway pc1 ◄──────────────┼─── TCP ───►┼─────────────── gateway pc2 │
 └────────────────────────────┘            └────────────────────────────┘
   heartbeats nos dois sentidos; C e D chegam ao mestre A pelos gateways
```

###### Configuração

A mesma em todas as máquinas (o formulário é o mesmo, então normalmente já é):

| Propriedade | Padrão | Significado |
|---|---|---|
| `Hosts` | — | As máquinas: `HostName`, `Address` (IP ou nome DNS; vazio: `HostName`), `Port` (5052), `Priority` (maior vence). |
| `ThisHost` | vazio | Qual item de `Hosts` é esta máquina. `PASCALSCADA_REDUNDANCY_HOST` vence; com os dois vazios, o nome da máquina no sistema. |
| `SharedSecret` | — | **Obrigatório.** Sem ele o gerenciador não roda (registrado no log). |
| `HeartbeatInterval` | 500 | ms entre duas mensagens de estado de um gateway. |
| `HeartbeatTimeout` | 2000 | Uma máquina não ouvida por esse tempo é dada como fora. |
| `Preempt` | true | Uma máquina melhor toma o papel de volta (veja abaixo). |
| `PreemptDelay` | 10000 | Por quanto tempo a máquina melhor precisa continuar candidata antes de fazê-lo. |
| `Quorum` | 0 | Máquinas (contando esta) que precisam se ver para existir um mestre. 0: sem quórum. |

As propriedades valem quando o primeiro driver começa a usar o gerenciador: mude-as antes de ligar a redundância dos drivers.

###### Como funciona

- **Um gateway por máquina.** O primeiro processo da máquina que usa o gerenciador abre o gateway dela (uma eleição local, então ele passa para outro processo se aquele terminar); ele escuta na `Port` TCP do seu item em `Hosts`. Os outros processos contam a ele em quais grupos estão e se podem ser o mestre.
- **Heartbeats.** Cada gateway se conecta a todas as outras máquinas e, a cada `HeartbeatInterval`, conta quais grupos têm candidato e quais têm o mestre na sua máquina. Os gateways se autenticam nos dois sentidos com HMAC-SHA256 sobre desafios aleatórios; o segredo nunca trafega. Uma máquina com outro segredo, ou fora de `Hosts`, é recusada.
- **Eleição, por grupo:**
    - o mestre vai para a máquina de maior `Priority` (empate: o menor `HostName`) entre as alcançáveis que têm candidato (um driver com `rmAuto` ou `rmPreferMaster`);
    - uma máquina que tem o mestre fica com ele, mesmo que apareça uma melhor — a menos que `Preempt` esteja ligado e a máquina melhor continue candidata por `PreemptDelay`: então o papel é passado (o atraso deixa a máquina melhor se estabilizar depois de reiniciar e evita idas e vindas);
    - se duas máquinas têm o mestre (uma rede partida que volta), a pior cede;
    - com `Quorum` > 0, uma máquina que não vê tantas máquinas (contando ela mesma) não tem mestre e deixa o papel se o tinha. Com duas máquinas, `Quorum = 2` quer dizer "nunca dois mestres, mas nenhum mestre quando o link cai"; com três máquinas, `Quorum = 2` mantém o lado da maioria funcionando;
    - ao iniciar, um gateway espera ouvir as outras máquinas (no máximo `HeartbeatTimeout`) antes de se eleger.
- **Seguidores de outras máquinas** se ligam por TCP ao gateway da máquina do mestre, que repassa os quadros ao processo mestre. Os seguidores da máquina do mestre se ligam a ele localmente.

###### Lista para a rede

- Abra a `Port` TCP de cada máquina no firewall dela para as outras máquinas.
- Todas as máquinas precisam ter os mesmos `Hosts` (nomes, prioridades e portas) e o mesmo `SharedSecret`.
- O tráfego é autenticado mas **não é cifrado**: use uma rede de controle ou uma VPN entre as estações.
- Tempo de troca ≈ `HeartbeatTimeout` + um `HeartbeatInterval` + a conexão do novo mestre com o equipamento.

##### Segurança {#security}

**Dentro de uma máquina** um `SharedSecret` vazio quer dizer que só processos do mesmo usuário do sistema formam o grupo (o Linux confere o usuário do outro lado; no BSD/macOS a pasta é privada do usuário; no Windows o pipe é conferido contra o SID do usuário). Com um segredo, mestre e seguidor provam um ao outro que o conhecem (HMAC-SHA256 sobre desafios aleatórios) e, no Linux e no Windows, processos de outros usuários podem entrar. No BSD/macOS o grupo é sempre por usuário.

Um mestre também recusa um seguidor cujo driver é de outra classe.

**Entre máquinas** o `SharedSecret` do gerenciador é obrigatório; o `Redundancy.SharedSecret` dos drivers continua valendo para o aperto de mão mestre/seguidor que passa pelo repasse.

Um seguidor pode fazer o mestre escrever no equipamento: quem consegue entrar no grupo consegue escrever. Mantenha os segredos fora do alcance dos operadores e use o gerenciamento de usuários da IHM como de costume.

##### lazWebDesktop {#lazWebDesktop}

O lazWebDesktop abre cada formulário exportado (`/tela/<classe>`) num processo próprio, iniciado dentro da sessão de um usuário web. Sem redundância cada um desses processos abriria sua própria conexão com cada CLP. Com ela:

1. Coloque `Redundancy.Mode = rmAuto` (e um `Redundancy.Group` se dois drivers do projeto falam com o mesmo equipamento) nos drivers.
2. No `.lpr`, antes de os formulários serem criados, impeça que os processos de sessão virem o mestre — eles terminam quando o usuário sai:

```pascal
uses ..., wd_sessionapp, wd_lclsession, redundancytypes;

begin
  Application.Initialize;
  if WDIsSessionProcess then
    RedundancyModeOverride:=rmFollowerOnly;
  if not WDRunSessionForm then
    Application.CreateForm(TFormMain, FormMain);
  Application.Run;
end.
```

O processo mestre do webdesktop é dono das conexões; cada formulário de cada sessão recebe seus valores e escreve por ele. Os drivers precisam ser criados no processo de sessão também (no formulário exportado ou num data module que o formulário cria), como em qualquer projeto PascalSCADA.

##### Para quem escreve drivers

Os drivers não precisam de nada para serem redundantes: o `TProtocolDriver` base controla leituras cíclicas, leituras e escritas. Drivers que falam com o equipamento fora disso (quando um tag é adicionado, ao conectar) devem:

- conferir `DeviceAccessAllowed` antes de tocar no equipamento;
- sobrescrever `DeviceAccessChanged(Allowed)` (chamado na thread do agente) para derrubar ou abrir uma sessão que não vive num `TCommPortDriver`;
- sobrescrever `LocalDeviceConnected` para dizer se a própria sessão está de pé (é o que o mestre envia aos seguidores);
- num descendente de `TCommPortDriver`, sobrescrever `LocalReallyActive`, não `ReallyActive`, para o estado do próprio equipamento.

##### Limitações

- No mestre, as cópias internas dos tags dos seguidores aparecem em `TagCount`/`Tag[]` do driver.
- O estado mostrado nos seguidores vem da porta (ou de `DeviceConnected` nos drivers sem porta); um driver sem porta não tem porta para disparar eventos.
- Sem cifragem na rede.
- As configurações do `TRedundancyManager` só valem antes do primeiro uso.

##### Exemplos relacionados

* `examples/laz_redundancy` — um driver Modbus TCP (`127.0.0.1:1502`) com `Redundancy.Mode = rmAuto`, um holding register, o papel, o estado da porta e seus eventos num log, o modo escolhido em tempo de execução e uma caixa "Between machines" que aponta o driver para um `TRedundancyManager` com duas máquinas em `127.0.0.1` (inicie uma instância com `PASCALSCADA_REDUNDANCY_HOST=pc1` e outra com `pc2`). Rode-o duas vezes e feche o mestre para ver a troca.
