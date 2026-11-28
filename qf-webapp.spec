%define debug_package %{nil}
%global __jar_repack %{nil}

Name:           qf-webapp
Version:        2025.1
Release:        1%{?dist}
Summary:        Contest web front end for teacher-web

License:        MIT
URL:            https://github.com/contester/qf-webapp
Source0:        %{name}-%{version}.tar.gz
Source1:        %{name}.sysusers

Requires:       /usr/bin/java
BuildRequires:  sbt
BuildRequires:  systemd-rpm-macros
%{?sysusers_requires_compat}
Requires(pre):  shadow-utils
%{?systemd_requires}

%description
qf is the contest web front end for teacher-web: contestants log in with their
round credentials, submit solutions, run custom tests, watch the live points
scoreboard, read clarifications and ask questions, and inspect per-test results;
admins monitor submits, rejudge, answer questions and manage round settings.

%prep
%setup -q

%build
sbt -batch stage

%install
install -d -m 0755 %{buildroot}%{_prefix}/lib/qf-webapp
cp -a target/universal/stage/bin target/universal/stage/lib target/universal/stage/conf \
    %{buildroot}%{_prefix}/lib/qf-webapp/
rm -f %{buildroot}%{_prefix}/lib/qf-webapp/bin/*.bat
chmod -R u+rwX,go+rX,go-w %{buildroot}%{_prefix}/lib/qf-webapp
chmod 0755 %{buildroot}%{_prefix}/lib/qf-webapp/bin/qf

install -D -m 0644 systemd/qf-webapp.service %{buildroot}%{_unitdir}/qf-webapp.service
install -D -m 0644 systemd/qf-webapp-test.service %{buildroot}%{_unitdir}/qf-webapp-test.service
install -D -m 0644 -T %{SOURCE1} %{buildroot}%{_sysusersdir}/qf-webapp.conf

install -d -m 0755 %{buildroot}%{_sysconfdir}/qf-webapp
install -D -m 0640 systemd/main.conf %{buildroot}%{_sysconfdir}/qf-webapp/main.conf
install -D -m 0640 systemd/test.conf %{buildroot}%{_sysconfdir}/qf-webapp/test.conf
install -D -m 0640 systemd/qf-webapp.sysconfig %{buildroot}%{_sysconfdir}/sysconfig/qf-webapp
install -D -m 0640 systemd/qf-webapp-test.sysconfig %{buildroot}%{_sysconfdir}/sysconfig/qf-webapp-test

install -d -m 0750 %{buildroot}%{_sharedstatedir}/qf-webapp
install -d -m 0750 %{buildroot}%{_sharedstatedir}/qf-webapp-test
install -d -m 0750 %{buildroot}%{_localstatedir}/log/qf-webapp
install -d -m 0750 %{buildroot}%{_localstatedir}/log/qf-webapp-test

%pre
%sysusers_create_compat %{SOURCE1}

%post
%systemd_post qf-webapp.service qf-webapp-test.service

%preun
%systemd_preun qf-webapp.service qf-webapp-test.service

%postun
%systemd_postun_with_restart qf-webapp.service qf-webapp-test.service

%files
%doc README.md
%{_prefix}/lib/qf-webapp
%{_unitdir}/qf-webapp.service
%{_unitdir}/qf-webapp-test.service
%{_sysusersdir}/qf-webapp.conf
%dir %attr(0755,root,root) %{_sysconfdir}/qf-webapp
%config(noreplace) %attr(0640,root,qf-webapp) %{_sysconfdir}/qf-webapp/main.conf
%config(noreplace) %attr(0640,root,qf-webapp) %{_sysconfdir}/qf-webapp/test.conf
%config(noreplace) %attr(0640,root,qf-webapp) %{_sysconfdir}/sysconfig/qf-webapp
%config(noreplace) %attr(0640,root,qf-webapp) %{_sysconfdir}/sysconfig/qf-webapp-test
%dir %attr(0750,qf-webapp,qf-webapp) %{_sharedstatedir}/qf-webapp
%dir %attr(0750,qf-webapp,qf-webapp) %{_sharedstatedir}/qf-webapp-test
%dir %attr(0750,qf-webapp,qf-webapp) %{_localstatedir}/log/qf-webapp
%dir %attr(0750,qf-webapp,qf-webapp) %{_localstatedir}/log/qf-webapp-test

%changelog
* Sat Nov 28 2026 Paul Komkoff <i@stingr.net> - 2025.1-1
- Initial RPM packaging with systemd units and environment banner support
