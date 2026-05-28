.PHONY: build install uninstall test clean

PACLET_NAME = MaximilienTirard/OrderRelations

build: clean
	@wolframscript -code 'Needs["PacletTools`"]; r = PacletTools`PacletBuild["."]; If[FailureQ[r], Print["Build failed: ", r]; Exit[1]]; Print["Built ", FileNameTake[Last[r]["PacletArchive"]], " (", Round[QuantityMagnitude[Last[r]["TotalTime"], "Seconds"], 0.1], "s)"]; Exit[0]'

install: build
	@archive=$$(ls build/*.paclet | head -1); \
	echo "Uninstalling any existing $(PACLET_NAME)..."; \
	wolframscript -code 'PacletUninstall["$(PACLET_NAME)"];' > /dev/null; \
	echo "Installing $$(basename $$archive)..."; \
	wolframscript -code 'r = PacletInstall["'$$archive'", ForceVersionInstall -> True]; If[FailureQ[r], Print["Install failed: ", r]; Exit[1]]; Print["Installed ", r["Name"], " ", r["Version"]]; Exit[0]'

uninstall:
	@wolframscript -code 'r = PacletUninstall["$(PACLET_NAME)"]; Print["Uninstalled ", Length[Flatten[{r}]], " paclet(s)"]'

test:
	@wolframscript -code 'PacletDirectoryLoad[Directory[]]; report = TestReport["Tests/Tests-OrderRelations.wlt"]; Print[report["TestsSucceededCount"], " passed, ", report["TestsFailedCount"], " failed"]; If[report["TestsFailedCount"] > 0, Print[Column[Cases[report["TestResults"], _?(#["Outcome"] =!= "Success" &)]]]; Exit[1]]'

clean:
	@rm -rf build
