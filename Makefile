PREFIX    ?= /usr/local
BINDIR    ?= $(PREFIX)/bin
DATADIR   ?= $(PREFIX)/share/edit

INSTALL         ?= install
INSTALL_PROGRAM ?= $(INSTALL) -m 755
INSTALL_DATA    ?= $(INSTALL) -m 644

.PHONY: all install uninstall

all:

install:
	$(INSTALL) -d $(DESTDIR)$(BINDIR)
	$(INSTALL) -d $(DESTDIR)$(DATADIR)
	$(INSTALL_PROGRAM) edit $(DESTDIR)$(DATADIR)/edit
	ln -sf $(DESTDIR)$(DATADIR)/edit $(DESTDIR)$(BINDIR)/edit
	$(INSTALL_DATA) config-emacs.el $(DESTDIR)$(DATADIR)/config-emacs.el
	$(INSTALL_DATA) config-emacs-early.el $(DESTDIR)$(DATADIR)/config-emacs-early.el
	$(INSTALL_DATA) config-nano.conf $(DESTDIR)$(DATADIR)/config-nano.conf

uninstall:
	rm -f  $(DESTDIR)$(BINDIR)/edit
	rm -rf $(DESTDIR)$(DATADIR)

