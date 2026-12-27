program _D;
{$MODE DELPHI}{$OPTIMIZATION LEVEL3,ON}
const
	NN = 300 * 1000;
var
	n, q, tp, i, j: int32;
	c: char;
	s: string;
	tile: array [1 .. NN] of boolean;
	InputBuf, OutputBuf: array [1 .. 65536] of Char;

begin
	SetTextBuf(Input, InputBuf);
	SetTextBuf(Output, OutputBuf);

	readln(n, q);
	setlength(s, n);

	for i := 1 to n do begin
		s[i] := 'a';
		tile[i] := false;
	end;

	for j := 1 to q do begin
		read(tp);
		case tp of

			1: begin
				readln(i);
				tile[i] := not tile[i];
			end;

			2: begin
				readln(c, c);
				for i := 1 to n do
					if not tile[i] then s[i] := c;
			end;

		end;
	end;

	writeln(s);
end.
