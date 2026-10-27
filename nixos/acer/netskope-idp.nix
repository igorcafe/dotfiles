{ config, pkgs, lib, ... }:

let
  cleanTrayEnvironment = {
    Environment = [
      "GIO_EXTRA_MODULES=${pkgs.glib-networking}/lib/gio/modules"
      "GSETTINGS_SCHEMA_DIR=${pkgs.gsettings-desktop-schemas}/share/gsettings-schemas/${pkgs.gsettings-desktop-schemas.name}/glib-2.0/schemas"
      "PATH=/run/current-system/sw/bin"
    ];
    UnsetEnvironment = lib.mkForce [
      "GI_TYPELIB_PATH"
      "GDK_PIXBUF_MODULE_FILE"
      "GST_PLUGIN_SYSTEM_PATH_1_0"
      "GTK_PATH"
      "INFOPATH"
      "KDEDIRS"
      "LD_LIBRARY_PATH"
      "LOCALE_ARCHIVE"
      "NIX_PATH"
      "NIX_PROFILES"
      "NIX_SSL_CERT_FILE"
      "QML2_IMPORT_PATH"
      "QT_PLUGIN_PATH"
      "XCURSOR_PATH"
      "XDG_CONFIG_DIRS"
      "XDG_DATA_DIRS"
    ];
  };

  cleanTrayService = {
    path = lib.mkForce [ ];
    serviceConfig = cleanTrayEnvironment;
  };

  caCertDir = pkgs.runCommandLocal "netskope-idp-ca-hashed" { } ''
    mkdir -p $out
    cd $out
    awk '/-----BEGIN CERTIFICATE-----/ { n++; f = sprintf("ca-%04d.pem", n) }
         f { print > f }
         /-----END CERTIFICATE-----/ { f = "" }' ${config.security.pki.caBundle}
    ${pkgs.openssl.bin}/bin/openssl rehash $out
    ln -s ${config.security.pki.caBundle} ca-bundle.crt
    ln -s ${config.security.pki.caBundle} ca-certificates.crt
  '';
in
{
  systemd.services.netskope-idp-enroll = {
    description = "Prepare Netskope IDP enrollment for the light-sse tenant";
    wantedBy = [ "multi-user.target" ];
    requiredBy = [ "stagentd.service" ];
    requires = [ "netskope-setup.service" ];
    wants = [ "network-online.target" ];
    after = [
      "netskope-setup.service"
      "network-online.target"
    ];
    before = [ "stagentd.service" ];

    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      WorkingDirectory = "/opt/netskope/stagent";
      BindReadOnlyPaths = [ "${caCertDir}:/etc/ssl/certs" ];
    };

    script = ''
      set -eu
      appPath=/opt/netskope/stagent

      if [ -e "$appPath/nsbranding.json" ] \
        || [ -e "$appPath/nsbranding.json.enc" ] \
        || [ -e "$appPath/nsidpconfig.json" ]; then
        echo "netskope: enrollment config already present, skipping"
        exit 0
      fi

      report="idp-enroll.$$"
      json="{\"LoginUser\":\"sysmanager\",\"ReportFileName\":\"$report\",\"MyRunFileName\":\"$appPath/NSClient.run\",\"TenantHostname\":\"\",\"Orgkey\":\"\",\"UserEmail\":\"\",\"UserUpn\":\"\",\"IdpMode\":\"yes\",\"TenantName\":\"light-sse\",\"TenantDomain\":\"\",\"EnrollAuthToken\":\"\",\"EnrollEncryptToken\":\"\",\"InstallTags\":\"\"}"

      "$appPath/installerutil" --download_branding_file "$json"

      if [ -f "$appPath/logs/$report" ]; then
        cat "$appPath/logs/$report"
        rm -f "$appPath/logs/$report"
      fi

      if [ ! -e "$appPath/nsbranding.json" ] \
        && [ ! -e "$appPath/nsbranding.json.enc" ] \
        && [ ! -e "$appPath/nsidpconfig.json" ]; then
        echo "netskope: IDP enrollment config failed for tenant light-sse" >&2
        exit 1
      fi
    '';
  };

  systemd.services.stagentd = {
    requires = [ "netskope-idp-enroll.service" ];
    after = [ "netskope-idp-enroll.service" ];
  };

  systemd.user.services.stagentapp = cleanTrayService;
  systemd.user.services.stagentui = cleanTrayService;
}
