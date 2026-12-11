program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100 * 1000;
var
	n, m, i, j: int32;
	t: int64;
	ans: boolean;
	a, x, y: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, t);

	for i := 1 to n-1 do read(a[i]);
	readln;

	for j := 1 to m do readln(x[j], y[j]);

	i := 1;
	j := 1;
	ans := true;

	while ans and (i < n) do begin
		dec(t, a[i]);
		inc(i);

		if t <= 0 then
			ans := false
		else if (j <= m) and (x[j] = i) then begin
			inc(t, y[j]);
			inc(j);
		end;
	end;

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
