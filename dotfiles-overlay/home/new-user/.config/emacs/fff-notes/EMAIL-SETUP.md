# Email setup for mrff.io

Follows <https://landchad.net/>: `mail/smtp`, `mail/rdns`, `mail/validate`, `mail/inbox`.

| What        | Where                                             |
|-------------|---------------------------------------------------|
| Mail server | Vultr, `mail.mrff.io`, `45.63.7.246`              |
| DNS         | Epik (`ns3.epik.com`, `ns4.epik.com`)             |
| Signing     | OpenDKIM on the server, `/etc/postfix/dkim/`      |
| Emacs       | `fff-modules/fff-emacs-email.el`                  |
| Password    | pass entry `mail.mrff.io`                         |

## 1. OpenDKIM, on the server

Done already. For a new server, follow <https://landchad.net/mail/validate/>.

Check that it runs, and that Postfix uses it (`inet:localhost:12301`):

```sh
ssh root@45.63.7.246 'systemctl is-active opendkim; postconf smtpd_milters'
```

Print the public key as one line, for step 2:

```sh
ssh root@45.63.7.246 cat /etc/postfix/dkim/mail.txt | tr -d '\n' | grep -o '"[^"]*"' | tr -d '"\n'
```

Never share `mail.private`, in the same directory.

## 2. DNS records, at Epik

1. Open the DNS host records of `mrff.io`.
2. Click the **TXT RECORDS (TXT)** tab. Not the A records tab, which opens first.
3. Add these, with priority 0 and TTL 300, and no quotes:

| Host              | TXT value                                        |
|-------------------|--------------------------------------------------|
| (blank)           | `v=spf1 mx a:mail.mrff.io ip4:45.63.7.246 -all`  |
| `mail._domainkey` | the line from step 1, starting with `v=DKIM1`    |
| `_dmarc`          | `v=DMARC1; p=none`                               |

4. Click **Save Changes**.

These must exist too:

| Tab | Host    | Value          |
|-----|---------|----------------|
| A   | `mail`  | `45.63.7.246`  |
| MX  | (blank) | `mail.mrff.io` |

- `-all` rejects mail sent as `@mrff.io` from any other server.
- If the server's IP changes, update the SPF record, the `mail` A record and step 3.

## 3. Reverse DNS, at Vultr

1. Open the server, then **Settings**, then **IPv4**.
2. Set Reverse DNS of `45.63.7.246` to `mail.mrff.io`.

## 4. Check

```sh
dig +short TXT mrff.io
dig +short TXT mail._domainkey.mrff.io
dig +short TXT _dmarc.mrff.io
dig +short -x 45.63.7.246          # must print mail.mrff.io.
ssh root@45.63.7.246 opendkim-testkey -d mrff.io -s mail -vvv
```

The last one must say `key OK`. `key not secure` only means no DNSSEC.

## 5. Send a test from Emacs

1. `M-x fff-mail`, then `C` to write an email.
2. `C-c C-c` to send.
3. `M-x fff-mail-fetch`, to see if it bounced.

## If mail does not arrive

| Look at                                   | How                                                                     |
|-------------------------------------------|-------------------------------------------------------------------------|
| Spam folder of the recipient              |                                                                         |
| "Undelivered Mail Returned to Sender"     | `M-x fff-mail-fetch`; it quotes the reason                              |
| What the other server answered            | `ssh root@45.63.7.246 "journalctl -u 'postfix*' --since today \| grep status="` |
| `5.7.26 ... sender is unauthenticated`    | SPF or DKIM is missing: steps 2 and 4                                   |

A bounced message is not sent again: send a new one.
