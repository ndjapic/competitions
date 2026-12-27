program _C;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 100;
var
	h, w, n, i, j, k, d: int32;
	s: array [1 .. NN] of string;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(h, w, n);

	for i := 1 to h do begin
		setlength(s[i], w);
		for j := 1 to w do s[i][j] := '.';
	end;

	i := 1;
	j := 1;
	d := 0;
	for k := 1 to n do begin
		case s[i][j] of
			'.': begin
				s[i][j] := '#';
				d := (d+1) mod 4;
			end;

			'#': begin
				s[i][j] := '.';
				d := (d+3) mod 4;
			end;
		end;

		case d of
			0: i := (i+h-2) mod h + 1;
			1: j := j mod w + 1;
			2: i := i mod h + 1;
			3: j := (j+w-2) mod w + 1;
		end;
	end;

	for i := 1 to h do writeln(s[i]);
end.
