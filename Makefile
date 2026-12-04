.PHONY: all pebcv1 pebc clean install uninstall

all: pebcv1

pebcv1:
	$(MAKE) -C pebble1

pebc:
	$(MAKE) -C pebble2/compiler

clean:
	$(MAKE) -C pebble1 clean
	$(MAKE) -C pebble2/compiler clean

install uninstall:
	$(MAKE) -C pebble1 $@
