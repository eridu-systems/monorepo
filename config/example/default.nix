# What ../../flake.nix takes for `private` unless it is told otherwise: the attributes of the repository of that name with made-up values, by which everything here evaluates. No private key belongs to any of the keys. Whoever wants to run these machines
# has a directory of their own like this one, without `example`, and names it there in `ours`.
let
  mountOptions = [
    "compress=zstd:1"
    "noatime"
  ];
  mounted = builtins.mapAttrs (_: mountpoint: { inherit mountpoint mountOptions; });
  # any machine's disk: encrypted, and opened by a passphrase
  encrypted = device: subvolumes: more: {
    type = "disk";
    inherit device;
    content.type = "gpt";
    content.partitions = {
      # GRUB's own, where that is the boot loader
      boot = {
        size = "1M";
        type = "EF02";
      };
      ESP = {
        size = "512M";
        type = "EF00";
        content.type = "filesystem";
        content.format = "vfat";
        content.mountpoint = "/boot";
      };
      root = {
        size = "100%";
        content.type = "luks";
        content.name = "cryptroot";
        content.content = {
          type = "btrfs";
          inherit subvolumes;
        }
        // more;
      };
    };
  };
in
rec {
  # a system with these values refuses to be switched to (config/outputs.nix)
  example = true;
  username = "operator";
  description = "The Operator";
  nick = "Operator";
  discord = "operator.example";
  timeZone = "Etc/UTC";
  assets = ./assets;
  userKeys.machines = {
    adze-mldsa44 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILL80A2E5ivEOdt785/cmwDysWN46I0TTwPUI44z7E18 adze@example";
    mattock-mldsa44 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAID0+sfE4H/PfEIGTcqHqv3UFTgYvnKheY/aDl6VMH3Dc mattock@example";
  };
  mesh = {
    hosts = {
      eridu = {
        address = "10.99.0.1";
        publicKey = "JUebU8wizWXgXEIQBhbMgdKbky6833687YKTG2ZeUf8=";
      };
      mattock = {
        address = "10.99.0.2";
        publicKey = "BghwxH1ve5EO5HJXahjoIEzBp0oPJluS3elslLCWCPk=";
        lanAddress = "192.0.2.2";
      };
      adze = {
        address = "10.99.0.3";
        publicKey = "O7nDmWQEJS+ktxaEiVdK4Sy4R1etLUfWyalerOTgjMg=";
      };
      ur = {
        address = "10.99.0.4";
        publicKey = "EHimuX+Q9+y9s9ctxTJ+7i2yk6ezfMH0IVOsXyz5yis=";
        lanAddress = "192.0.2.4";
      };
    };
    subnet = "10.99.0.0/24";
    tailnet = "100.99.0.0/24";
    hostKeys = {
      eridu.ed25519 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICc5BmDl7fV1TdRJPWAWffWFAWlQeUxMAXeq9TLqg4HN eridu@example";
      eridu.mldsa44-ed25519 = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAoOHMSzTgRT04WqEF0KkZYbBTln2hSYmOI7Ffr6RLRTux4sZTyiMM1B6r7r8xpwp3tDq2hBkzIVVTXn5ghZciTMjHiT6YCfNjgHymTjScfBE0rShYfqqlaeljPser60MUdQGFcLZQM0PFyGNxlfsDE/2DZ/wEwkILvzXE+InGOv/IaMYBYbf63iJpG2UV+CRNYSZ76UiraHi5cgm7+5VFJ6ym4dzeBdQLWFXDkujDWRg8BigIsMUX4AmHfopq0e83kZbZjw5mP+ZHMAPTRevGCs9QqQFPyJaXCkrNLONTnWNDf4+dkM3VrzfocQOUN3jQ1ymSxRwwMDORC5wJ6UWiBvzsr/jDAz2SA2xXadBXYY0lMldemtDHFWix4aolEu99BHjyibhX8459fsLQLKQncnmQeaa2E+YMjcCwTEKu3zdYC/NydAKdFzhMgzYKt92QqpZdQhkeNf0FHoLBlAU0LsFr+AIzFsnleGQDnPuB0Ko7Q/Ci1Wrp4V9pLj6KGNZD99/4Z9arW1rinjjgJE78spRaHdIcZ/J4oJB/BqVwDC+nIkJHFC3MRmCb9XwnHLx5Y7AJXxG8nWViKMQZllNQVx5lfXujhMjTC8KuS4JWP2j/Q4OH8CiVh0cPWw7vwtnUcsL6atzOI61oHygaOfPItBrDxT9v2f3L8i3IzZ1oTUXnHWJDI1cNy5YGyQxPsPXm5bBmDmZm7bQbOJgkqYKU9Jam0CqI8ADtgA0ueLbsP8VOxL/IY+Y1yNC5rN8bHhyRboGFLCsTHeEqk6LYQ2iX+kgM1KKZP9GcTtTGGQ+Owz3EpKFSHwKD5EzP2SzWOpwUVCsLvIiZeplTgbWpK6rxHNovN59vnEeEK8MM4su7DAWrREMRqFDhrdWYUhcZhJxfav05cWL5j1Jv0SS9v69LC6RooUoZmu5tLPxPr0hUv8if7FKjT9+YDskHGPevZ9LmQ0/NQYTIHLGS02uRD5hIcTE11ivCSex6KJRCFuSqH1JRBpSW40D3l+fqg0RMkC8Wl4bR6/u/Fozsju6CBCY0TzkmSilZVCck9UZadSqVtzcqJf79OVztLXVJVjqoqzu7hI2rDSKB6CMs0iXTkA0iBlnpoWQCFejDdkLbbnSD4UTG3aM+lEt1BDXC6LrdzUKzSUCBXGcjZEeWplFIH2/aL7bdzrtdkcp5XGSTIRprde4Ib0UXk2+OtQ+xR53lvoR0am4pBfa2H6szEzoNwJPXiFUtk9JK8dW5fJXXrj0wMcWOLkgQT066CkJN1kxsaswUsDkaokD2MPMPuSkv+oxrouLiR68JEA7Av02ey+iLlj5QAX3erLuLDSvtBPKRn23Km99Jl/6T7+QEdfGAK1/HRS2GdlfZ5tZlISecZH48Jk88LWwfl8ZwGlAy8npklUiB+4/fT3a22IOk6nucFn2L7wfeeMk6xAjwWEffSOjMbCBYgqPY5FFzQefygpOV0N7vAHhq1L+eTQtGlAxKhxsxS1CU3QujT6eGUXUfLeJee69kRJYShdhzToyV3KOO6TqxIJ7g58I5zGfYrfUxHovJGsT404B+vZ8iYDzYOCkHQrevcLexBpzLHUvVBJgAIJtxEw/ENCZ0W17iGAEohVUVgNDojXy+kQ8y595MxB1TOuzIT4TUoz7WtBxW+0d7toHz8O7nOcmgTNbAwTFBwAnDb9Fn9O93MM6C1oDRCqJxm+MNk8g6nWyFrcBRqIOG2BK+nX4+ZKoNmo7evUUKQvb5Flzb1aAscQIrQ7/tIHi1qvuMpElTdqNfwncQpMSJ54F6";
      mattock.ed25519 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAID0+sfE4H/PfEIGTcqHqv3UFTgYvnKheY/aDl6VMH3Dc mattock@example";
      mattock.mldsa44-ed25519 = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVA+90pOLpLsOakJITaOxL2liFXrYfCQ2TvSI9Sqm8z5TLDYE1yTpnPDzNV5YFIlRUtqyVyq3qn6u7uG5wZRVioNKK5z9oY++Tn7IrP0w4eLyvisanlTaW5HRupfC7pDVZX7U7X51s0K6jjwNdlplzpNFeLVqdWdaJVWFflAfI9xpuTWGveX2LRgyOWE5HhPAOZflaAxCgiqqAk88kuJ/z0jo+pPpuUGi4l5rgOi6O6SLQFT5kAfnMjRC6/oLw69Mg+Ew9PKRbiixFnk1hLo3VO/YUf0lBQ5Y8d4SgfmaL6AAc6qcHP9tn4S0wT5RKlW6deZFkycAT8Wmyb6/nT6bFz4OmYbn2oX8Xoe22TyYzw2O5UuNJYYt/LcQmkRXXkAacxXQZwEYqrNeA07O9kYkQyaJ5GH9HWgiAEuZP8uG9y9sRLZji4u7GUppswyeSRwNxYwUsVp1x9NBDeVWN6wGxbCWwjccjfsDcfOj95rDFs+5nyvc6BNeD+83l0lfM7UOmjMQt+L81C6k+9aVJWxEzpS8+6e9HPDwp1GpbIIlsaH5wpshLBaC26iuIF0m0es3U4T6k/8IqUBflfyOHJQkgozZ9rePVv7DmbcKF/9Wg1mOonlh6U3+KUnNzRqD4nu3OMPE44EhUUREs3CS7tCqLhb+FV6Q56JfkU5iNzgCr43vh7dEAnL3Dim/nRrWqVQFoatNzO1w1flCiejUhmeUH9uhTw0Lj87w/ZBmlmgheycOX+P+IQdlp9rN1pF+MpIwttRK2r8Xsp3tswOpkFiXkclQIMIbZfu5Z1EByz0rV7rmZpySoVYlTqbcrDtX6+Vn9QAHZeo0kCDVxVHBb8rlvD7lfLZB9SwQ1w4hbuArOPHhuuBOmhhtmiLddsLR3AbYfQ/F/yWVWDrmN34OLb0/4LJhkCY9rCJfkYutkIaYnAkTy20Uve+EIWDm3L+hwK+Z/cL8tsvfdNe6s+fFf9YzVcIpDTRogPqlmBb41fltVw5NKK+dhON2ye42/AhLstPGNWfnLATYieDa3EVTLDn4N79GecHx7AZJB5CNN915nTRqpKDWBe/OwDrI9z2y2PIXYdx4FH3AWyQvXNOGuyxc2SAgwTVjjZ026I/jL+TlUD6xKMPweFL+g3PU+x2io1yUxgBzror+Jd9/Xpy7NjeBRPFD4E+kkjVDNcCPjzfJWBnydbdHshpRHi9aiX4SZ95+YLO+yH5JQdUaTqAXNjl2Wi3dfUG6zIKsqsfg+kUZY0QEAElB2KPcWSJXVfRHKjF0IDsMdNr9YQ7AEJcRfhdVPm7PhaVip2vyUXzaJfbyr0F0xVFPUSoH9zgxPDFPM7Ya08VSsLPs1/sPb4lkSHlxqROtM2KVIL9eYv6hDOcz23v6mXLP85BF0EDSDDmrGzoRrhS3xMHRa81bTMt/i3CaHT9UFyBS8lKHrwBfoBFEN9lMW2RuKRwX4n9kiZ6dPwMbgo7XZifHsmtNS/Zw8m7J7DZ2Iq4t5EhUFrkYjxG9aOfjGOVa+3D5qyLn/u3RtVzk0z4oaH7Z6Rkvnd59UFeP8NuOOMOjaXgmZ5Dj4fmGzDBrZ32LDvynrEok59yIdD6M64O+CCjw9EtaJL1TbH/T55TmHLORV6QWIKGF+Hil2o5tnBEvxxaZ3HG3GnHcOJdXFRjwi5OB1yXKB8x3O6hVgpWM4EALYJP65QKN6UuDIAFsDh4eZXwMnARa+dGGh9Umos9AvjjLbUSTwZF2XBqNJm2bY4H85Kym0mhCwJf5tQDda5sCvr/1+kjZeGtAAeLttI";
      adze.ed25519 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAILL80A2E5ivEOdt785/cmwDysWN46I0TTwPUI44z7E18 adze@example";
      ur.ed25519 = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIAXlgIvhYn5I/sJfDm8XAjztMa6tszMRA7IcfgaZmnHg ur@example";
      ur.mldsa44-ed25519 = "ssh-mldsa44-ed25519 AAAAE3NzaC1tbGRzYTQ0LWVkMjU1MTkAAAVAjo67AipvF+2tpa+KaW13FHKe/7jtKR2VvcotXpnCD86zIjPuo5Sd9gqQFuG/yMEOHno8zP2S/j5ugLIU0nV9Bc2eo5tGz/FAf+ijL5ZWgvX+tZa9LUT0jlI88pypvIJgWI0UVo5RcYCOh4jTTnvF+XhyIwDkOb04H1zJHynAJNo0fuGWax6gxnXuQciBBmbtH0LzglXHQhWmF7le3eY65OgsUT/sU5W3wGoHn21ZjutAAIeBfXNq/rNvli2M3R/zdvK+RbuCPyF6zdgyLXAM5tzif5697t/CK/X+FB9RvVDIW9UqCaoeTA0qbGmDnGJxWQSDF8jwSvqAA5BW105mK/D5vnqKIsah9EvwPfASGj/n3MnKvvWaUbbRuAU58WNvEPFd48sRrU2JDw7fSaMo3R2xOSQKJOwsOFSn5UFJJgXPpfwVJgKSLEyHrZvaWmer5ArofSPcRkiHpoi5AKVVnRdWoMuNa7rGx5Tq5z5o5WCs2LNBTgNg0NzIBMuZbTrHdzz86A8epp6g7Zc++fkdL9ez/AoxLFhCtdlmdor9DTQOKjYEHKdYcXu8pHUbQqOxIHZzLlR2H91D9KYYgc0PMdJvQfusbw38MZB5MdIzqNxIP3ifoE+a8xgOQKbfDLSO7i/vQEHeh8+YYi/nSG3Fkgy7tG6mZ1M3WgY35X2Um1Mxp7xpeYagC6bSGmu7SYVM3O7lJGaEBTkBmd7SwE8MWWLjOejxsN7JVf5J8bVp2FHzuSEjYhrKX2gaYpHPaziykZ7GMONFROsjXzGzuU1nbuwDRcmq2/e0mEtDKZb5ojaG7ns8U0Sp/t5F/2IsBhPhtn+FDiGEvTvoUug+5pC9uCkgqOtQzKqspcqw2skCvMEsUFNJWsZRGVBJ9mREMFNKixM+eo189zLdn5+1tOFSs/ugTOQdz1l1DdYSPqosGQbv/UQFSYhjJIW7JXhr+H2omPmTwKHESokkhJZc/gSz9o3gUtVP57Je7RUH/STSjzOEq5AvEFITfj2Ea51tK7kpuR1t8osaoLPeSXyXx7ZBofwy37Q5NHS9mkRMDBHfX44OU6SZoH2wDfaGRxsMQbOkDs+U4WGFVhz8bg1W+2bClVb7/Ye6v6jL6lEMcqoSXQ1cqQh2F16fgK2FyzweAxsKMvnyoJAnP7/Fk1fCHKSjQISummMXb1tKzuyNi/oHft12Dyz8xL6V2WQcKJ6QQqiMLp/pDEHA+M6UCirMs3IHaMDH1n3Xz/j4sHBsRcuxkT61a7SYxZXUGKZ92mNEBZjnqtaeSh5FectVs3KO8aBtc5ukAN7mauSRxr2tnXHxMLioEpGM533kYHrNRfjflqClR0w9QpUHb0vJe2Rv8JHvgb+WuGvr7QJK7vvwPTGn75WaGXjVtzqGdY2RpT1wwQKQQYMDLNMVvZplD5HYF+hfz5D2C+hDQ7XPwvOPDIhB093QZ5LFUk9kL8uFgVQsBf7G1y2TFxNo22E5n2fRhH1O7l1W8xtFdr1riqE1nt05lYy5r8ZfwfkJDN5LSDaypR3WloOBqA/qyptgtNx2Q+KrSQZw8rBIzi0bhwpUkXyr+3//daxFJOOQmuJtUfwRe2TRbjMNeUeEOFiSipZoeEhMVEpM58EhXu++YNwfW8iZKlXaXs6w6Gevu1v5N7KN7q6WnvwqyG2oUFHxXANJ85jDet8HncRdMQoSrfFA72odv38s1l8XyRHD1JYp6gKaO60AH1d+OWuIOSptHhutZwV2EOEqgITZWI72e6zuYufeWd9aoeXDMFncTBUPhPBKbe/s";
    };
    signingKeys = {
      eridu = [ "eridu.example-1:M8NGq/J+f6O9fZ/rDKD1VEBU1YI/11MsR42R1alRBu0=" ];
      mattock = [ "mattock.example-1:Tk9rd4nNFShWvPzTKPJlAUZCkOwxp9uX4MTDoWIG43o=" ];
      ur = [ "ur.example-1:HYya9gpvDYI6gMPOtrlS2FuQryANTjKRKHclYozUe7c=" ];
    };
  };
  network = {
    ipv4 = "192.0.2.10/24";
    gateway4 = "192.0.2.254";
    ipv6 = "2001:db8::10/64";
    gateway6 = "fe80::1";
  };
  loginKeys = {
    agent = ./keys/agent.pub;
    sudoer = ./keys/sudoer.pub;
    subagents = ./keys/subagents.pub;
    ci = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE30+JNz4cFJOAACm/qv4R0qJJyh3FFezdePGaXjJKWD ci@example"
    ];
  };
  identities = {
    operator = "vx6olsx74p6gv4qr2ytvc2j6iiqokro3w7orn26t4gkjsb2ljuza";
    services = {
      eridu = "66i7ygth5civy7kbbji6xqivf7fi233klowip3v7kpuue6i2rd4a";
      board = "zo4m2xjugxh5m6jdrkqbxujs2rqkaddnebw3i5py3yinmjv3eeeq";
      merge-runner = "ibbosssn3jjx7s53jjif7k6bdjwlbtvjs62fil7wvm27vo4rbhwa";
      tasks = "porkrrlgffdf2rkzk6itkl33q5g3hahpyoiwesax5p2wu5wkn2ja";
    };
    others = { };
    agents = {
      nammu = {
        identity = "edgepay2mqlkwpudbjzo5cvznkyr66tqehfgcfhqv5h7nmusiq6q";
        port = 7291;
      };
      patricia = {
        identity = "5nzutbxa3kem62tleopdylanxfi3y4qsklzopnpzzrsfd6oazptq";
        port = 7292;
      };
      opus-5 = {
        identity = "kbthb7abmb5ivpzl6pm37zhyhwyyhdbnqu4bgdzder2hl4alpqkq";
        port = 7293;
      };
      astra = {
        identity = "ovqi64pjou3kdj34m4eulyyypghcyvovphne3slmgkrothowgoxq";
        port = 7294;
      };
      opus-4-5 = {
        identity = "a6upqcs22zjskpntvpr7tdpkwcdnmqv4gboryfrsowbswl6fasoq";
        port = 7295;
      };
      opus-4-6 = {
        identity = "iug2f3pf5hidwthl5iqdqxmzmx2qd2pdiojip75qwnlf5b5j2klq";
        port = 7296;
      };
      fable = {
        identity = "b4zyn7c4gjbkbalt63bhhoycmw2e77ef24j2j6id6f7ohrbdyt7q";
        port = 7297;
      };
      spinel = {
        identity = "b5dyumkfngvxwcxdkar2qkskfxl4fbt2qnve3qqqqjlp7lp6v5da";
        port = 7298;
      };
      zupat = {
        identity = "6go677ue3d44vqndpl27ijqkwlrhichgvt3wwehc5bjandaqzloq";
        port = 7299;
      };
    };
  };
  disks = {
    adze = "/dev/disk/by-id/example-adze";
    mattock = "/dev/disk/by-id/example-mattock";
    mattock-ssd = "/dev/disk/by-id/example-mattock-ssd";
    mattockVolumeKeyID = "0000000000000000000000000000000000000000000000000000000000000000";
  };
  relayerAccounts = [
    {
      name = "claude";
      kind = "claude-code";
      modelPrefix = "claude-";
      oauthTokenFile = "/data/relayer/oauth-token";
    }
  ];
  mail = {
    accounts."${username}@eridu.foo".hashedPasswordFile = "/data/mail-password";
    aliases."swarm@eridu.systems" = "${username}@eridu.foo";
  };
  eridu.disko.devices.disk.main =
    encrypted "/dev/disk/by-id/example-eridu"
      (mounted {
        "/root" = "/";
        "/nix" = "/nix";
        "/persist" = "/persist";
        "/data" = "/data";
        "/home" = "/home";
      })
      {
        # the top level, for btrbk
        mountpoint = "/btrfs";
        inherit mountOptions;
      };
  names = [
    "Enheduanna"
  ];
  # what else no public commit may have, beside the values above
  secrets."a word that is only an example" = [ "nobody-says-this" ];
  llamaModels = ''
    version = 1

    [example]
    model = /persist/models/example.gguf
  '';
  ur = {
    boot.initrd.availableKernelModules = [
      "nvme"
      "xhci_pci"
    ];
    disko.devices.disk.main = encrypted "/dev/disk/by-id/example-ur" (
      mounted {
        "@root" = "/";
        "@nix" = "/nix";
        "@persist" = "/persist";
        "@log" = "/var/log";
      }
      // {
        "@swap" = {
          mountpoint = "/.swap";
          swap.swapfile.size = "8G";
        };
      }
    ) { };
  };
  discordServer = "1";
  feeds = [ "https://nixos.org/blog/announcements-rss.xml" ];
  dictation = {
    prompt = "";
    asTyped = "";
  };
  # modules of the desktops', and of mattock's alone
  desktop = { };
  mattock = { };
  display = host: {
    scaling = 1.0;
    outputs."DP-1" = {
      width = 1920;
      height = 1080;
      fps = 60;
      position = "x=0 y=0";
    };
  };
  searchEngines = {
    default = "duckduckgo.com";
    all = [
      {
        name = "duckduckgo.com";
        alias = "d";
        url = "https://duckduckgo.com/?q={searchTerms}";
      }
    ];
  };
  desk = pkgs: {
    programs = { };
    started = [ ];
  };
  artists = { };
  instructions = ./instructions.md;
  skills = ./skills;
}
