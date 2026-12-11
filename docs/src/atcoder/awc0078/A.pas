program _A;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 200 * 1000;
var
	n, m, i, j, s, ans: int32;
	r: array [1 .. NN] of int32;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m);

	for i := 1 to n do read(r[i]);
	readln;

	ans := 0;
	for j := 1 to m do begin
		readln(i, s);

		if s <= r[i] then begin
			dec(r[i], s);
			inc(ans);
		end;
	end;

	writeln(ans);
end.
