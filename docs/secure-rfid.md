# Login por cartão RFID/NFC seguro — anotações

Estudo feito em 2026-12-29/30, a partir do leitor
[D-Logic µFR Zero Online Ethernet](https://webshop.d-logic.com/products/ufr-zero-online-ethernet).
Nada foi implementado ainda; isto é a base para a decisão e para a implementação.

## 1. Situação atual

- `TChipCardReader` (`src/hmi/chipcardreader.pas`) tem 5 métodos:
  `InitializeChipCard`, `ChipCardReady`, `IsEmptyChipCard`,
  `ChipCardRead(var aChipCardCode: UTF8String)` e `FinishChipCard`.
  O resultado de uma leitura é só uma string.
- O único leitor implementado, `TSycRFIDReader`, é um leitor HID que "digita" o
  código: na prática entrega o **UID** (ou o número impresso) do cartão.
- O login por cartão só acontece dentro do diálogo modal (`TBasicUserManagement.Login`):
  `WaitForEmptyChipCard` (aviso "remova o cartão") → polling de `ChipCardRead`
  por `Application.QueueAsyncCall`, **na thread principal** → `mrOKChipCard` →
  `CheckUserChipCard` / `OnCheckUserChipCard(código, var login, var UID, ...)`
  → login com `LoginSource = 'chip card'`. Retirar o cartão **não** faz logout.

**Problema:** UID não é segredo. Cartões "magic" com UID regravável, um
Proxmark ou um celular copiam ou emulam um UID em segundos. Quem lê o cartão de
alguém uma vez entra como essa pessoa.

**Conclusão principal:** trocar o leitor não traz segurança sozinho. O que traz
segurança é o **cartão autenticado criptograficamente** e **onde fica a chave**.
Um leitor melhor usado só para ler o UID continua inseguro, e um leitor em rede
ainda acrescenta o risco da rede.

## 2. O leitor µFR Zero Online (o que se sabe)

Pela página do produto e pelo SDK:

- 13,56 MHz; ISO 14443 A/B, ISO 15693, ISO 7816. Cartões: MIFARE Classic,
  Ultralight/Ultralight C, Plus, **DESFire EV1/EV2/EV3**, NTAG 21x,
  **NTAG 413/424 DNA**, ICODE, JCOP.
- Criptografia: AES-128/256, AES-GCM, 3DES, ECC, RSA. Opcionais: **slot SAM**,
  **Secure Element**, F-RAM.
- Conexões: USB (CDC/HID), UART, Ethernet, Wi-Fi, BLE; PoE opcional.
- SDK: biblioteca C **uFCoder** (`libuFCoder`), para Windows/Linux/macOS/ARM;
  a D-Logic lista Lazarus e Delphi entre as linguagens.
- Rede: descoberta por UDP na porta 8880; comandos por TCP 8881 (UART 1) ou
  UDP 8882. Abertura: `ReaderOpenEx(0, 'ip:8881', 'T', ...)`. UID:
  `GetCardIdEx`. Há um modo de envio assíncrono de UID (o leitor empurra o UID
  por HTTP/UDP).
- Não encontrei menção a TLS nem a qualquer autenticação na comunicação de rede.

## 3. Modelos de autenticação do cartão

| Modelo | Como funciona | Clonável? |
|---|---|---|
| Só o UID | `GetCardIdEx` | Sim, trivialmente |
| **DESFire EV2/EV3 com AES** | Quem verifica autentica o cartão com uma chave AES (desafio-resposta mútuo) e lê um arquivo com o ID do usuário. Com UID aleatório, o UID real só sai depois de autenticar. | Não sem a chave |
| NTAG 424 DNA com SUN/SDM | A cada leitura o cartão gera um CMAC com contador; quem verifica confere o CMAC e exige contador crescente. | Não sem a chave; repetição rejeitada |

**Escolha para login de operador: DESFire EV2/EV3 com AES.** O SUN do NTAG 424
não é desafio-resposta: um leitor malicioso que leia o cartão uma vez obtém uma
mensagem válida, utilizável uma vez antes de o dono usar o cartão.

Cuidados no cartão:

- **Chaves diversificadas por cartão** (NXP AN10922: AES-CMAC da chave mestra
  com o UID). Extrair a chave de um cartão não compromete os outros.
- **Chaves separadas por função**: uma só de leitura para o login; outras para
  administração e troca de chaves.
- **UID aleatório** ligado (sem rastreio; UID real só após autenticar).
- DESFire EV3 tem *Proximity Check*, contra ataques de retransmissão (relay).

## 4. Onde fica a chave AES — a decisão mais importante

Regra: **a chave mestra nunca existe em texto claro fora de um hardware seguro
(HSM ou SAM), e quem verifica faz o desafio-resposta com o cartão de ponta a
ponta.** O leitor e a IHM só repassam bytes.

| Opção | Segurança | Comentário |
|---|---|---|
| **HSM no servidor central**, verificação lá | ★★★★★ | O servidor gera o desafio; leitor e IHM só repassam os APDUs; o resultado volta por TLS com certificado fixado. Nenhuma chave na planta; revogação e auditoria centralizadas. |
| **SAM AV3 no leitor**, host autenticado ao SAM | ★★★★ | A chave não sai do SAM. A IHM guarda só a chave de host do SAM: se vazar, permite falsificar o leitor naquele posto até a troca, mas **não** permite clonar cartões. |
| Chave gravada no leitor, que responde "OK + ID" | ★★ | Chave razoavelmente protegida, mas a resposta do leitor pode ser falsificada pela rede. |
| Chave na aplicação / arquivo de configuração | ★ | Quem tiver o executável fabrica cartões. Evitar. |

O resultado ("cartão X autenticado") precisa chegar à IHM por um canal
autenticado: TLS com certificado fixado no modelo central; comunicação segura
host↔SAM no modelo SAM. VLAN isolada como camada extra.

### Arquitetura sugerida

**Com servidor central** (combina com o `TCentralUserManagement`, que já fala
HTTP/JSON com um servidor de autenticação):

1. A IHM detecta o cartão e abre um fluxo de verificação no servidor.
2. O servidor, com a chave mestra num HSM (ou TPM/SoftHSM, conforme o
   orçamento), deriva a chave do cartão e conduz a autenticação AES; cada APDU
   passa pela IHM até o leitor e volta (3 a 4 idas e voltas, rápido em rede local).
3. O servidor responde quem é o usuário; a IHM faz o login como hoje
   (`chip card`), com o `CheckUserChipCard` do central consultando o servidor.

**Estação isolada:** SAM AV3 no leitor (a µFR tem o slot como opcional).

**Ameaça baixa** (planta fechada, leitor USB ao lado da IHM): SAM no leitor já
basta. O HSM central compensa com muitas estações, leitores em rede ou
exigência de auditoria.

### Esquecidos com frequência

- **A estação de cadastro também precisa da chave mestra** (para diversificar e
  gravar as chaves dos cartões): deve usar o mesmo HSM/SAM, nunca uma cópia em
  arquivo.
- **Plano de troca de chaves**: o DESFire tem versão por chave. Definir desde o
  início como trocar as chaves em caso de suspeita de vazamento, senão a troca
  vira recolher todos os cartões.

## 5. Riscos de um leitor em rede

- Sem criptografia/autenticação no TCP/UDP: qualquer máquina na rede pode
  comandar o leitor ou se passar por ele, inclusive pelo envio assíncrono de UID.
- Mitigações: VLAN isolada ou ponto a ponto; preferir **USB** quando o leitor
  fica junto da IHM; ou o modelo de ponta a ponta (seção 4), em que a rede deixa
  de importar para a autenticidade.
- **Não** usar o modo em que o leitor empurra o UID por HTTP/UDP para login.

## 6. O que fazer no PascalSCADA

1. **Componente novo**, p. ex. `TuFRChipCardReader = class(TChipCardReader)`:
   - carregar a uFCoder dinamicamente (como a hidapi); sem a biblioteca, leitor
     "não pronto" em vez de erro;
   - conexão: USB ou rede (TCP/UDP), endereço, porta;
   - modo: `UIDOnly`, `DESFireAES`, `NTAG424SUN`; AID, número do arquivo,
     índice/origem da chave, diversificação;
   - **thread própria** para falar com o leitor (como o sycreader): a
     autenticação DESFire leva centenas de ms, mais pela rede, e o
     `ChipCardRead` hoje roda na thread da GUI. `ChipCardRead` passaria a só
     pegar o último resultado já validado;
   - `IsEmptyChipCard` pela presença do cartão, para o aviso "remova o cartão".
2. **`TChipCardReader`**: distinguir "cartão presente mas autenticação falhou"
   (possível clone) de "nenhum cartão" — `LastError` ou `OnCardRejected`, com
   aviso no log `lcSecurity` (`chip card rejected: authentication failed`).
   Mudança compatível.
3. O código entregue a `OnCheckUserChipCard` passa a ser o ID lido do arquivo
   autenticado, não o UID; o evento não muda.
4. `LoginSource` pode diferenciar `chip card (desfire)` de `chip card (uid)`.
5. Opcional: logout ao retirar o cartão.
6. **Cadastro de cartões**: ferramenta/tela para criar a aplicação DESFire,
   trocar as chaves de fábrica, gravar o ID do usuário, ligar o UID aleatório e
   travar a configuração (exemplo em `examples/` ou a cargo da aplicação).
7. **Testes**: lógica do componente com uma uFCoder falsa (thread, estados,
   rejeição, log); cartão real nos testes ao vivo.

### Alternativa: PC/SC

Verificar se o µFR Zero funciona como leitor **PC/SC (CCID)**. Um
`TPCSCChipCardReader` sobre pcsclite/WinSCard serviria para qualquer leitor do
mercado (ACR, Omnikey...), com a autenticação DESFire feita por APDUs no
próprio PascalSCADA, sem depender da biblioteca de um fabricante. Mais
trabalho: a criptografia DESFire ficaria do nosso lado.

## 7. Pendências antes de implementar

1. Na API da uFCoder: quais funções DESFire aceitam chave vinda do host e quais
   usam a chave interna do leitor ou do SAM; se há autenticação DESFire pelo
   SAM e autenticação do host junto ao SAM.
2. Se há TLS ou qualquer autenticação na comunicação de rede.
3. Licença de redistribuição da `libuFCoder` (a D-Logic diz "SDK gratuito";
   texto da licença não lido).
4. Se o leitor tem modo PC/SC.

Os itens 1, 2 e 4 só se resolvem com certeza com o leitor em mãos ou lendo os
headers do SDK.

## Fontes

- [µFR Zero Online Ethernet – loja D-Logic](https://webshop.d-logic.com/products/ufr-zero-online-ethernet)
- [NFC RFID Reader SDK (D-Logic)](https://www.d-logic.com/nfc-rfid-reader-sdk)
- [uFCoder API – índice](https://www.d-logic.com/docs/uFCoder-API/topics.html),
  [NTAG 424 (NT4H)](https://www.d-logic.com/docs/uFCoder-API/group___card___tag___n_t4_h___m.html),
  [Asynchronous UID sending](https://www.d-logic.com/docs/uFCoder-API/group___reader_and_library__u_f_r_specific_features___asynchronous_u_i_d_sending___m.html)
- [µFR Nano Online – implementation basics](https://www.d-logic.com/knowledge_base/%C2%B5fr-nano-online-reader-implementation-basics),
  [protocols structure (portas 8880/8881/8882)](https://www.d-logic.com/knowledge_base/16993-2/)
- [uFR Series NFC reader API (PDF)](https://www.d-logic.com/wp-content/uploads/public/uFR_Series_NFC_reader_API.pdf)
- [NT4H NTAG 424 DNA Read/Write Software](https://www.d-logic.com/nfc-rfid-reader-sdk/software/nt4h-ntag-424-dna-tag-read-write-software)
- [NXP community – DESFire GetCardUID random result](https://community.nxp.com/t5/NFC/DESFire-GetCardUID-random-result/m-p/2056016)
- NXP AN10922 – *Symmetric key diversifications*
