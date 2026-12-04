# ejn-lite

Notebook Jupyter (`.ipynb`) in Emacs, con celle visibili e bottoni cliccabili, stile VS Code.
Scritto in Emacs Lisp puro (Emacs ≥ 29.1). Per eseguire le celle serve un Python con
`jupyter_client` e `ipykernel`.

**Stato:** fase 2, cioè apertura, modifica, salvataggio ed esecuzione delle celle in un kernel Jupyter.

## Installazione

Con `load-path` + `require`:

```elisp
(add-to-list 'load-path "~/path/to/ejn-lite")
(require 'ejn-lite)
```

Con `use-package`:

```elisp
(use-package ejn-lite
  :load-path "~/path/to/ejn-lite"
  :mode ("\\.ipynb\\'" . ejn-lite-auto-mode)
  :commands (ejn-lite-open ejn-lite-mode))
```

Da quel momento ogni file `.ipynb` si apre come notebook. Se il file non è un notebook
nbformat 4 valido, lo vedi come JSON in `js-json-mode`. Puoi anche usare `M-x ejn-lite-open`.
Aprendo un `.ipynb` che non esiste ottieni un notebook nuovo con una cella vuota.

Per l'evidenziazione delle celle Markdown serve il pacchetto `markdown-mode`, facoltativo.
Per le celle Code si usa il `python-mode` integrato in Emacs.

Per eseguire le celle:

```bash
pip install jupyter_client ipykernel
```

Se questi pacchetti sono installati in un Python diverso da `python3` (per esempio in un
virtualenv), indica quale usare:

```elisp
(setq ejn-lite-python-command "~/venv/bin/python")
```

## Uso

| Tasto | Bottone | Azione |
|---|---|---|
| `C-c C-c` | `[▶ Run]` | esegui la cella (avvia il kernel se serve) |
| `C-c C-v` o `S-RET` | | esegui la cella e passa alla successiva |
| `C-c C-r` | `[▶▶ Run all]` | esegui tutte le celle |
| `C-c C-z` | `[■ Interrupt]` | interrompi l'esecuzione |
| `C-c C-x C-r` | `[↻ Restart]` | riavvia il kernel |
| `C-c C-a` / `C-c C-b` | `[+ Code]` | inserisci una cella code sopra/sotto (con `C-u`: markdown) |
| | `[+ Markdown]` | inserisci una cella markdown in quel punto |
| `C-c C-k` | `[✕ Delete]` | elimina la cella (chiede conferma se non è vuota) |
| `C-c C-t` | `[⇄ Toggle type]` | passa da code a markdown e viceversa |
| `M-<up>` / `M-<down>` | `[↑]` / `[↓]` | sposta la cella |
| `C-c C-n` / `C-c C-p` | | cella successiva / precedente |
| `TAB` / `S-TAB` | | dentro una cella indenta; altrove salta tra i bottoni |
| `C-x C-s` | | salva il `.ipynb` |

I bottoni funzionano con il mouse e, anche in `emacs -nw`, con `RET`.
`S-RET` può non funzionare in alcuni terminali: in quel caso usa `C-c C-v`.

## Esecuzione

- Ogni notebook ha il suo kernel, che parte alla prima esecuzione. Il nome del kernel viene
  letto dai metadata del notebook (di solito `python3`); puoi forzarlo con `ejn-lite-kernel-name`.
- L'esecuzione è asincrona: puoi continuare a scrivere, spostare celle o salvare mentre una
  cella gira. Gli output compaiono man mano sotto la cella.
- La cella in esecuzione o in coda mostra `[*]`; a fine esecuzione compare il numero.
- Lo stato del kernel è nella mode-line: `[idle]`, `[busy]`, `[starting]`, `[dead]`.
- Come in Jupyter, se una cella va in errore durante "Run all", le celle in coda vengono annullate.
- L'arrivo degli output non rompe `undo`: le modifiche fatte nelle celle restano annullabili.
- Chiudendo il buffer o Emacs il kernel viene spento.

### Output lunghi

Un output di più di 30 righe o 3000 caratteri viene mostrato troncato, seguito da:

```
… 170 more lines, 1460 characters hidden  [▼ Show all] [⧉ Open in buffer]
```

`[▼ Show all]` lo espande nel notebook (`[▲ Collapse]` lo richiude); `[⧉ Open in buffer]`
lo apre completo in un buffer a parte (`q` per chiuderlo). Il troncamento è solo visivo:
il file `.ipynb` contiene sempre l'output intero. I limiti si cambiano così (`nil` = nessun limite):

```elisp
(setq ejn-lite-output-max-lines 50
      ejn-lite-output-max-chars 5000)
```

## Cosa viene preservato

Il file viene riscritto con la stessa formattazione di Jupyter: indentazione di 1 spazio,
chiavi ordinate e caratteri Unicode non escapati. Metadata, output e campi sconosciuti
restano invariati. Aprire e salvare un notebook senza modificarlo produce un file
identico byte per byte, e un test lo verifica.

## Limiti noti della versione attuale

- `input()` non è supportato: nel kernel solleva un errore.
- Gli aggiornamenti di output già mostrati (`update_display_data`, usati per esempio da
  alcune barre di avanzamento) vengono ignorati.
- Le operazioni strutturali (inserisci, elimina, sposta, cambia tipo) azzerano la cronologia
  di `undo`. Le modifiche al testo dentro le celle restano annullabili.
- L'auto-save è disattivato nei buffer notebook, perché il buffer contiene la vista e non il JSON.
- Le immagini PNG vengono mostrate inline solo in Emacs grafico; in terminale vedi `[image/png LxA]`.
  Gli output HTML e gli altri MIME compaiono come segnaposto, ma restano nel file.
- L'indentazione in una cella Code è "relativa" (`indent-relative`) e non conosce Python.

## Struttura

| File | Contenuto |
|---|---|
| `ejn-lite-nb.el` | modello dati, lettura e scrittura `.ipynb`, operazioni sulle celle (nessuna UI) |
| `ejn-lite-ui.el` | rendering nel buffer, bottoni, regioni in sola lettura, font-lock per cella |
| `ejn-lite-kernel.el` | avvio del kernel, ricezione asincrona degli output, comandi di esecuzione |
| `ejn-lite-kernel.py` | script Python che parla con il kernel tramite `jupyter_client` |
| `ejn-lite.el` | major mode, comandi, tasti, salvataggio e revert |
| `test/` | test ERT e `sample.ipynb` |

## Test

```bash
emacs --batch -L . -l test/ejn-lite-test.el -f ert-run-tests-batch-and-exit
```

I test del kernel avviano kernel veri (vengono saltati se manca `jupyter_client`):

```bash
emacs --batch -L . -l test/ejn-lite-kernel-test.el -f ert-run-tests-batch-and-exit
```
