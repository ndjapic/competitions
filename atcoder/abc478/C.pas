program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 200 * 1000;
var
	n, i, k, l, r, mn, mx: int32;
	a: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for i := 1 to n do read(a[i]);
	readln;

	l := 1;
	r := n;

	while (l < r) and (a[l] <= a[l+1]) do inc(l);
	while (l < r) and (a[r-1] <= a[r]) do dec(r);

	if l = r then
		writeln('Yes')
	else begin

		mn := a[l+1];
		mx := a[r-1];

		for i := l to r do begin
			mn := min(mn, a[i]);
			mx := max(mx, a[i]);
		end;

		while (l > 1) and (a[l-1] > mn) do dec(l);
		while (r < n) and (a[r+1] < mx) do inc(r);

		if r-l+1 <= k then
			writeln('Yes')
		else
			writeln('No');

	end;

end.
