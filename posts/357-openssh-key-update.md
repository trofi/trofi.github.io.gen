+++
title = "openssh key update"
date = "December 15, 2026"
tags = ["openssh", "ssh-keygen", "github", "gitlab", "forgejo"]
+++

## Tl;DR

I had a 10 years old `openssh` key I used in many places. Don't be like
me and refresh it once in a while.

How do you pick a key type? Fresh `ssh-keygen` should normally have a
reasonable default, but there are always exceptions like today where
[the new default](https://github.com/openssh/openssh-portable/commit/5b63da24d393ec5f08ec4371e09b692fc86587a8)
was not released yet.
I followed [`sourceware.org`](https://sourceware.org/glibc/wiki/SSDLC#Docment_Security_Requirements_.28PO.1.1.29)
suggestion and refreshed the keys with `ssh-keygen -t ecdsa -b 384` for
most hosts.

How do you track all the places you need to change the keys in?
Below I wrote a bit about a few hacks I do to manage `openssh` keys.

## The Story

My first key was an `RSA-1024` key I did in 2005 when I stared using
`linux`. Then I switched to a `DSA-1024` in 2009 when Gentoo project
required me to provide some `openssh` keys.
A bit later I was asked to switch my Gentoo key from `DSA-1024` to
something more secure. I forgot the details, but I vaguely remember
asking `crypto@gentoo.org` to update the documentation on how one gets
the "good" key. I switched to the very slow `RSA-4096` in 2015.
And about 3 weeks ago (Nov 2026) the internet became full of
speculations about `ECDSA` and `RSA` long-term viability.
I thought of refreshing my key from `RSA-4096` and used `ssh-keygen`
defaults. I got `ED25519` key. Having uploaded it everywhere I found out
that `openssh` changed
[the default](https://github.com/openssh/openssh-portable/commit/5b63da24d393ec5f08ec4371e09b692fc86587a8)
to `ECDSA-384`. 2 weeks later I switched to `ECDSA-384`.

For a long while I did not track where I uploaded by public part of
`openssh` key and did not know what should I update once I rotate the
key. [In 2023](https://fosstodon.org/@trofi/110983321704456105) I
started adding per-host identity files.

## My Current `~/.ssh/config`

Now I use the contents of my `~/.ssh/config` as a place to check what
keys I should rotate and how I should do it:

```
# $ cat ~/.ssh/config

# Do not require explicit ssh-add
# Follow glibc suggestions:
#   https://sourceware.org/glibc/wiki/SSDLC#Docment_Security_Requirements_.28PO.1.1.29
AddKeysToAgent 8h

Host *
    PasswordAuthentication yes
    HostbasedAuthentication no

Host lan-host-1
    IdentityFile ~/.ssh/keys/id_mldsa44_ed25519_lan_host_1

# $ fj user key list
# To update:
# $ fj user key upload --force -t 'slyfox@nz ssh-ecdsa 2026' ./id_ecdsa.pub
# $ fj user key list
# $ fj user key delete <numeric-id>
Host codeberg.org
    IdentityFile ~/.ssh/keys/id_ecdsa_codeberg_org

# From https://sourceware.org/sourceware/accountinfo.html :
# $ ssh gcc.gnu.org appendkey < id_ecdsa.pub
# <test>
# $ ssh gcc.gnu.org replacekey < id_ecdsa.pub
Host gcc.gnu.org
    IdentityFile ~/.ssh/keys/id_ecdsa_gcc_gnu_org

# $ gh ssh-key add -t 'slyfox@nz ssh-ecdsa 2026' id_ecdsa.pub
# $ gh ssh-key list
# $ gh ssh-key delete <numeric-id>
Host github.com
    IdentityFile ~/.ssh/keys/id_ecdsa_github_com

# $ GITLAB_HOST=gitlab.com glab ssh-key add -t 'slyfox@nz ssh-ecdsa 2026' id_ecdsa.pub
# $ GITLAB_HOST=gitlab.com glab ssh-key list --show-id
# $ GITLAB_HOST=gitlab.com glab ssh-key delete <numeric-id>
Host gitlab.com
    IdentityFile ~/.ssh/keys/id_ecdsa_gitlab_com

# $ GITLAB_HOST=gitlab.freedesktop.org
Host gitlab.freedesktop.org
    IdentityFile ~/.ssh/keys/id_ecdsa_gitlab_freedeskop_org

# Many more gitlab hosts
# ...

Host *
    # Do not provide all known public keys, only the specified ones.
    IdentitiesOnly yes
    IdentityFile /dev/null
```

The `AddKeysToAgent` makes key loading to happen at the first `ssh` use
time. `8h` makes it expire over time. `yes` would make it permanent.

The `IdentityFile /dev/null` bit pointed out by
[Stuart Longland](https://fosstodon.org/@stuartl@longlandclan.id.au/110983630002520798)
that without it all `IdentityFile` from various hosts will be tried and
will likely start hitting limits of authentication failures with wrong
keys.

And all the infinite comments is hints on how to upload an `openssh` key
to various forges: `fj` for `forgejo`-likes, `gh` for `github` and `glab`
for `gitlab` instances.

Fun fact: `fj` did not like my `ECDSA-384` key:

```
$ fj user key upload <path>
Error: msg-user-key-upload-invalid_key

Location:
    src/user.rs:1181:5
```

This obscure error message was easy to fix with
[`PR#808`](https://codeberg.org/forgejo-contrib/forgejo-cli/pulls/808).
Now it hinted at `--force` as a workaround tfor `fj` validation of the
keys. Ideally the key validation should be fixed somewhere
[here](https://codeberg.org/forgejo-contrib/forgejo-cli/src/commit/579cbaec548f7845884bb6c60ae9e391fdcf47be/src/user.rs#L1182)
as well:

```rust
    ftl_ensure!(
        force || (trimmed.starts_with("ssh-") && !trimmed.contains('\n')),
        "msg-user-key-add-invalid_key",
        path = file.to_string_lossy(),
    );
```

But I did not get to it yet. Do you want to? :) Should be a matter of
adding a few more `openssh` key prefixes. Looks like I collected quite a
few of them over time:

```
$ cat */*.pub | awk '{print $1}' | sort -u
ecdsa-sha2-nistp384
ssh-dss
ssh-ed25519
ssh-mldsa44-ed25519
ssh-rsa
```

Have fun!
