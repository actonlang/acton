MK_PATH:=$(abspath $(CURDIR)/..)
ACTON="../dist/bin/acton" --quiet
DDB_SERVER=../dist/bin/actondb

# The distributed-database resume tests bring up a multi-node cluster over
# localhost and are occasionally flaky (cluster membership / TCP timing races),
# failing with "Error unpacking client message" or a timeout. Each run picks
# fresh random ports, so a clean re-run is safe and almost always passes.
# RETRY wraps just the (flaky) binary execution, not compilation: it runs the
# given command up to 3 times, succeeding on the first green attempt. Exit
# status 70 is a report of the write barrier's checker and is not retried.
RETRY=n=1; max=3; while true; do \
	echo "attempt $$n/$$max: $(1)"; \
	if $(1); then break; else status=$$?; fi; \
	if [ $$status -eq 70 ]; then echo "FAILED with a write-barrier checker report: $(1)" >&2; exit 70; fi; \
	if [ $$n -ge $$max ]; then echo "FAILED after $$max attempts: $(1)" >&2; exit 1; fi; \
	echo "attempt $$n failed, retrying: $(1)" >&2; n=$$((n+1)); \
done
TESTS= \
	$(DDB_TESTS)
test:
	$(MAKE) $(TESTS)


ddb-tests:
	$(MAKE) $(DDB_TESTS)

DDB_TESTS=test_db_app test_db_unresolvable_seed test_db_resume_tcp_server test_db_resume_tcp_client test_db_resume_net
.PHONY: $(DDB_TESTS)

.PHONY: tls-test-server
tls-test-server:
	../dist/zig/zig cc -pthread -I../dist/deps/mbedtls/include -I../dist/deps/mbedtls/tests/include -I../dist/deps/mbedtls/library -Istdlib -DMBEDTLS_USER_CONFIG_FILE=\"tls_test_mbedtls_config.h\" -o stdlib/tls_test_server stdlib/tls_test_server.c ../dist/deps/mbedtls/tests/src/certs.c ../dist/deps/mbedtls/library/*.c

# Starts up a database cluster, checks membership is ok before proceeding to run
# a simple app. We do not really verify that the RTS uses the database - we
# assume it does and would fail catastrohpically if it encounters an error.
test_db_app:
	$(ACTON) --db rts_db/ddb_test_app.act
	$(ACTON) --db rts_db/test_db_app.act
	@$(call RETRY,rts_db/test_db_app)

# The app is given an unresolvable seed host before the hosts of the cluster
test_db_unresolvable_seed:
	$(ACTON) --db rts_db/ddb_test_app.act
	$(ACTON) --db rts_db/test_db_app.act
	@$(call RETRY,rts_db/test_db_app --unresolvable-seed)

test_db_resume_tcp_server:
	$(ACTON) --db rts_db/ddb_test_server.act
	$(ACTON) --db rts_db/test_tcp_server.act
	@$(call RETRY,rts_db/test_tcp_server)

test_db_resume_tcp_client:
	$(ACTON) --db rts_db/ddb_test_server.act
	$(ACTON) --db rts_db/ddb_test_client.act
	$(ACTON) --db rts_db/test_tcp_client.act
	@$(call RETRY,rts_db/test_tcp_client)

# Connections of a restored app report "resume"
test_db_resume_net:
	$(ACTON) --db rts_db/ddb_test_net_resume.act
	$(ACTON) --db rts_db/test_net_resume.act
	@$(call RETRY,rts_db/test_net_resume)


# Expect 9 threads given 7 workers + main process + IO
rts/wthreads1:
	$(ACTON) --root main $@.act
	./$@ --rts-wthreads 7 & PID=$$! && ps -o thcount $${PID} | tail -n1 | awk '{ print $$1 }' | grep "^9$$"
