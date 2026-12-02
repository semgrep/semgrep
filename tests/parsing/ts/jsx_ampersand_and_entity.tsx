function A() {
  return <div>Review & Create &#128203;</div>;
}

function B(ok: boolean) {
  return ok ? (
    <div>
      <span>&#128203;</span>
      <div title="&#128203;">Review &amp; Create & a && b</div>
      <div>&</div>
    </div>
  ) : null;
}
