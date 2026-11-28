.PHONY: clean

chariot-engine:
	LOKO_LIBRARY_PATH=$(PWD):$(PWD)/..:$(PWD)/silver loko -std=r7rs -feval --compile chariot-engine.scm

clean:
	rm -f chariot-engine
