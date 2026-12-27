program _B;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 400 * 1000;
var
	n, k, i: int32;
	d: int64;
	need, have: array [0 .. NN] of int64;
	ans: boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, k);

	for i := 0 to n do have[i] := 0;

	ans := true;
	for i := 1 to n do begin
		read(need[i]);

		if ans then begin
			inc(have[i], have[i-1]);
			d := need[i] - have[i];
			ans := d >= 0;
		end;

		if ans then
			ans := (i+k <= n+1) or (d = 0);

		if ans then begin
			dec(have[i+k], d);
			have[i] := need[i];
		end;
	end;
	readln;

	if ans then
		writeln('Yes')
	else
		writeln('No');
end.
