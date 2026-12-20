const assert = require("node:assert/strict");
const { test } = require("node:test");
const { IDLE, install, runProgram, outputHas, waitOrFail } = require("./helpers");

const PROGRAM = `use context starter2024

fun double(n :: Number) -> Number:
  n + n
end

check:
  double(3) is 6
end
`;

module.exports = function registerFolding(getSession) {
  test("Run keeps a function folded and clears its old highlight", { timeout: 120000 }, async () => {
    const page = getSession().page;
    await install(page, PROGRAM);
    await page.eval("window.PA.clearOutput()");

    // Put the highlight inside the fold so both marks cover the same character.
    await page.eval(`(() => {
      const cm = window.CPO.editor.cm;
      cm.setCursor(cm.lastLine(), 0);
      cm.markText({line: 3, ch: 2}, {line: 3, ch: 7}, {className: "previous-run-highlight"});
      cm.foldCode(2, null, "fold");
    })()`);
    const body = "{line: 3, ch: 3}";
    const folded = `!!window.CPO.editor.cm.isFolded(${body})`;
    const highlighted = `window.CPO.editor.cm.findMarksAt(${body})
      .some(mark => mark.className === "previous-run-highlight")`;
    assert.equal(await page.eval(folded), true, "the function must start folded");
    assert.equal(await page.eval(highlighted), true, "the highlight must exist before Run");

    await page.eval("document.getElementById('runButton').click()");
    await waitOrFail(page, `window.PA.doneRendering() && ${IDLE}`, 60000, "Run did not finish");
    assert.equal((await page.eval("window.PA.shipshapeResult()")).shipshape, true);
    assert.equal(await page.eval(folded), true, "Run unfolded the function");
    assert.equal(await page.eval(highlighted), false, "Run left the old highlight in place");
  });

  test("Run keeps the context and opted-in marks, independent of DOM attributes",
    { timeout: 120000 }, async () => {
      const page = getSession().page;
      await install(page, "use context starter2024\n1 + 1\n");
      await page.eval(`(() => {
        const cm = window.CPO.editor.cm;
        const from = {line: 1, ch: 0};
        const to = {line: 1, ch: 5};
        cm.markText(from, to, {className: "annotation", pyretPreserveOnRun: true});
        cm.markText(from, to, {className: "temporary", attributes: {useline: true}});
      })()`);
      const marks = `window.CPO.editor.cm.getAllMarks().map(mark => mark.className)
        .filter(name => ["annotation", "temporary", "useline"].includes(name)).sort()`;
      assert.deepEqual(await page.eval(marks), ["annotation", "temporary", "useline"]);

      await page.eval("window.PA.clearOutput()");
      await page.eval("window.PA.run()");
      await waitOrFail(page, `window.PA.outputText().trim() === "2" && ${IDLE}`, 60000, "Run did not return 2");
      assert.deepEqual(await page.eval(marks), ["annotation", "useline"]);
    });

  test("Run clears the previous error after a correction outside the marked range",
    { timeout: 180000 }, async () => {
      const page = getSession().page;
      await runProgram(page, "obj = {}\nobj.x\n");
      await waitOrFail(page, `window.PA.compileErrorPresent() && ${outputHas("did not have a field")} && ${IDLE}`,
        60000, "the missing field error did not render");

      // Only edit the definition. Replacing the document would clear the error itself.
      await page.eval('window.CPO.editor.cm.replaceRange("x: 42", {line: 0, ch: 7})');
      await page.eval("window.PA.clearOutput()");
      const diagnostics = "window.CPO.editor.cm.findMarks({line: 1, ch: 0}, {line: 1, ch: 5}).length";
      assert.ok((await page.eval(diagnostics)) > 0, "obj.x must still be marked before Run");
      await page.eval("window.PA.runTypeCheck()");
      await waitOrFail(page, `window.PA.outputText().trim() === "42" && ${IDLE}`, 60000, "the corrected program did not return 42");
      assert.equal(await page.eval(diagnostics), 0, "Run left stale error markers on obj.x");
    });
};
