program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
uses
	math;
const
	NN = 1000 * 1000;
var
	n, i, m, a: int32;
	t, k: int64;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, m, k);

	t := 0;
	for i := 1 to n do begin
		read(a);
		if t <= k then begin
			inc(t, a);
			if t > k then begin
				dec(m);
				t := a;
			end;
		end;
	end;
	readln;

	if (m < 1) or (t > k) then
		writeln('Yes')
	else
		writeln('No');
end.
